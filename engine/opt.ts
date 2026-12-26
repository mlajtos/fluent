// simplify (value-preserving EXACT laws, on the engine) + the SCHEDULE (cost-driven fusion).
// After optimize a graph is leaves + FUSED loop nests, nothing else — one kernel form.
//
// Fusion is ONE mechanism: inline = substitute, materialize = LOAD, the cost model picks.
// That single splice rule IS the algebra's fusion laws — map∘map (L1), reduce-absorbs-map
// (L2), view-folds-into-the-read (L4), broadcast-back reduce inlining (rmsNorm/softmax as
// one kernel) and matmul epilogues (bias/activation/residual into the ACC's consumer) all
// fall out of "a single-use kernel folds into its reader, guarded by recompute cost".

import type { UOp, Op, Fold } from "./ir.ts";
import {
  node, konst, buffer, numel, strides, sameShape, permute, reshape, broadcastTo, slice, toposort, viewMap, bcIndex,
  range, iconst, iadd, imul, idiv, imod, load, acc, iidx, ival, fused, kInputs, rebuild, at, siteLabel, pad, math, reduceAxis, add, mul, cmplt, where as pick,
} from "./ir.ts";
import { graphRewriteMany, type Rule } from "./rewrite.ts";

// ---- simplify: the generators' law table (EXACT only — bit-preserving) --------
const scalarOf = (u: UOp): number | null =>
  u.op === "CONSTANT" && u.shape.length === 0 ? (u.arg as Float32Array)[0]! : u.op === "BROADCAST" ? scalarOf(u.src[0]!) : null;
const is = (u: UOp, v: number): boolean => Object.is(scalarOf(u), v);
const UNROLL = 4;
const plusZero = (u: UOp): boolean => u.op === "ADD" && (is(u.src[0]!, 0) || is(u.src[1]!, 0));
const SIMPLIFY: Rule[] = [
  // a reduction over nothing is where its loop starts – 0 for a sum, 1 for a product, -∞
  // for a maximum, 0 for its winner – and a value with no elements needs no kernel: a
  // kernel over a zero-length axis would divide by that length
  (u) => {
    if (u.op !== "REDUCE") return null;
    const g = u.arg as { axis: number; op: Fold };
    return u.src[0]!.shape[g.axis] === 0 ? broadcastTo(konst(g.op === "MAX" ? -Infinity : g.op === "MUL" ? 1 : 0), u.shape) : null;
  },
  (u) => (numel(u.shape) === 0 && u.op !== "BROADCAST" && u.op !== "CONSTANT" && u.op !== "BUFFER" ? broadcastTo(konst(0), u.shape) : null),
  (u) => (u.op === "DETACH" ? u.src[0]! : null),                              // ∇ captured this already; identity forward
  (u) => (u.op === "MULTIPLY" && is(u.src[0]!, 1) ? u.src[1]! : null),
  (u) => (u.op === "MULTIPLY" && is(u.src[1]!, 1) ? u.src[0]! : null),
  // x + −0 is x for every x; x + 0 is not where x is −0
  (u) => (u.op === "ADD" && is(u.src[0]!, -0) ? u.src[1]! : null),
  (u) => (u.op === "ADD" && is(u.src[1]!, -0) ? u.src[0]! : null),
  // x + 0 is x where x is no −0: 0 itself, and a sum with 0 in it
  (u) => (u.op === "ADD" && is(u.src[0]!, 0) && (is(u.src[1]!, 0) || plusZero(u.src[1]!)) ? u.src[1]! : null),
  (u) => (u.op === "ADD" && is(u.src[1]!, 0) && plusZero(u.src[0]!) ? u.src[0]! : null),
  (u) => ((u.op === "ADD" || u.op === "MULTIPLY") && u.src[0]!.op === "CONSTANT" && u.src[1]!.op === "CONSTANT" && !u.shape.length
    ? konst(u.op === "ADD" ? (u.src[0]!.arg as Float32Array)[0]! + (u.src[1]!.arg as Float32Array)[0]! : (u.src[0]!.arg as Float32Array)[0]! * (u.src[1]!.arg as Float32Array)[0]!) : null),
  (u) => (u.op === "LESS_THAN" && !u.shape.length && scalarOf(u.src[0]!) !== null && scalarOf(u.src[1]!) !== null ? konst(scalarOf(u.src[0]!)! < scalarOf(u.src[1]!)! ? 1 : 0) : null),
  (u) => { const c = u.op === "WHERE" ? scalarOf(u.src[0]!) : null; return c === null ? null : c !== 0 ? u.src[1]! : u.src[2]!; },   // NaN selects the first, as both backends do
  (u) => (u.op === "IVAL" && u.src[0]!.op === "ICONST" ? konst(u.src[0]!.arg as number) : null),
  // the view laws — pure indexing, so they may run in the default (bit-exact) pipeline
  (u) => (u.op === "RESHAPE" && sameShape(u.src[0]!.shape, u.shape) ? u.src[0]! : null),
  (u) => (u.op === "BROADCAST" && sameShape(u.src[0]!.shape, u.shape) ? u.src[0]! : null),
  (u) => (u.op === "PERMUTE" && (u.arg as number[]).every((p, i) => p === i) ? u.src[0]! : null),
  (u) => (u.op === "PERMUTE" && u.src[0]!.op === "PERMUTE" ? permute(u.src[0]!.src[0]!, (u.arg as number[]).map((i) => (u.src[0]!.arg as number[])[i]!)) : null),
  // a gather of one row named when the graph is built is a view of that row
  (u) => {
    if (u.op !== "GATHER" || u.shape[0] !== 1 || u.src[1]!.shape.length !== 1) return null;
    const i = u.src[1]!, c = i.op === "RESHAPE" ? i.src[0]! : i, v = c.op === "CONSTANT" && numel(c.shape) === 1 ? (c.arg as Float32Array)[0]! : NaN;
    return Number.isInteger(v) && v >= 0 && v < u.src[0]!.shape[0]! ? slice(u.src[0]!, 0, v, 1) : null;
  },
  // a sum or product of UNROLL terms at most – a point's coordinates, a color's channels – is
  // its terms, in the loop's order: straight-line code, which the schedule prices as the map
  // it is. A maximum and its winner keep their loops
  (u) => {
    const g = u.arg as { axis: number; keepdims: boolean; op: Fold }, x = u.src[0]!;
    if (u.op !== "REDUCE" || (g.op !== "ADD" && g.op !== "MUL") || x.shape[g.axis]! > UNROLL) return null;
    let t = broadcastTo(konst(g.op === "ADD" ? 0 : 1), x.shape.map((d, i) => (i === g.axis ? 1 : d)));
    for (let k = 0; k < x.shape[g.axis]!; k++) t = node(g.op === "ADD" ? "ADD" : "MULTIPLY", [t, slice(x, g.axis, k, 1)], null, t.shape);
    return g.keepdims ? t : reshape(t, u.shape);
  },
  // the maximum of one number is that number: the loop's one step is maxf(−∞, x)
  (u) => {
    const g = u.arg as { axis: number; keepdims: boolean; op: Fold }, x = u.src[0]!;
    return u.op === "REDUCE" && g.op === "MAX" && x.shape[g.axis] === 1 ? (g.keepdims ? x : reshape(x, u.shape)) : null;
  },
  // a part of a join that lies between its pieces' edges is read from the pieces
  (u) => {
    if (u.op !== "SLICE") return null;
    const g = u.arg as { axis: number; start: number; len: number }, x = u.src[0]!, e = edgesOf(x, g.axis);
    return e.length && !e.some((c) => c > g.start && c < g.start + g.len) ? between(x, g.axis, g.start, g.len, new Map()) : null;
  },
  // a reduction over a join reduces its pieces and joins what they gave, in the loop's order.
  // As one loop each step would compute every piece, all but one of them a zero of its pad:
  // n pieces, n² values. A maximum is the same in any grouping; a sum or a product keeps its
  // loop's order only while every piece after the first is one term
  // A maximum's winner is the first piece that beats the pieces before it, as its loop takes
  // a number: one that is greater, or the first NaN – and within a long piece that piece's
  // own winner, counted from where the piece starts
  (u) => {
    if (u.op !== "REDUCE") return null;
    const g = u.arg as { axis: number; keepdims: boolean; op: Fold }, x = u.src[0]!, n = x.shape[g.axis]!;
    const at = [0, ...edgesOf(x, g.axis).filter((c) => c > 0 && c < n), n], winner = g.op === "ARGMAX", fold = winner ? "MAX" : g.op;
    if (at.length < 3 || (fold !== "MAX" && at.some((c, i) => i > 1 && c - at[i - 1]! > 1))) return null;
    const memo = new Map<string, UOp>(), long = (i: number) => at[i + 1]! - at[i]! > 1, part = (i: number): UOp => between(x, g.axis, at[i]!, at[i + 1]! - at[i]!, memo);
    const piece = (i: number): UOp => (i > 0 && !long(i) ? part(i) : reduceAxis(part(i), g.axis, true, fold));
    const own = (i: number): UOp => reduceAxis(part(i), g.axis, true, "ARGMAX"), place = (i: number): UOp => (!long(i) ? konst(at[i]!) : i ? add(own(i), konst(at[i]!)) : own(i));
    let t = piece(0), w = broadcastTo(place(0), t.shape);
    for (let i = 1; i < at.length - 1; i++) {
      const p = piece(i);
      if (winner) { const nan = (v: UOp) => math("isnan", v), beats = pick(cmplt(t, p), konst(1), mul(nan(p), add(konst(1), mul(nan(t), konst(-1))))); w = pick(beats, place(i), w); }
      t = fold === "MAX" ? math("max", t, p) : node(fold === "ADD" ? "ADD" : "MULTIPLY", [t, p], null, t.shape);
    }
    const out = winner ? w : t;
    return g.keepdims ? out : reshape(out, u.shape);
  },
];

// ---- a join, read piece by piece --------------------------------------------------
// A join is a sum of pads, each piece with zeros around it (tensor.ts::join). Along the
// joined axis, a value made of joins by maps and views changes its formula only where a
// pad's piece starts or ends: `edgesOf` lists those places. Between two of them every pad is
// all piece or all zeros, so `between` is the same maps over the pieces themselves – a
// constant 0 where a pad has its zeros – and no pad along that axis is left in it.
type Along = { u: UOp; axis: number };
// the sources that carry u's axis, each with the axis it is there: a map's and a pad's
// sources, and the source of a view that keeps the axis whole – a broadcast that does not
// stretch it, a permute, a slice along another axis, a reshape that only adds or drops axes
// of length 1
const down = (u: UOp, axis: number): Along[] => {
  if (u.op === "PAD" || (ELEM.has(u.op) && u.src.every((s) => sameShape(s.shape, u.shape)))) return u.src.map((s) => ({ u: s, axis }));
  const s = u.src[0]!, keeps = (a: number): Along[] => (a >= 0 && s.shape[a] === u.shape[axis] && s.shape[a] !== 1 ? [{ u: s, axis: a }] : []);
  if (u.op === "BROADCAST") return keeps(axis - (u.shape.length - s.shape.length));
  if (u.op === "PERMUTE") return keeps((u.arg as number[])[axis]!);
  if (u.op === "SLICE") return (u.arg as { axis: number }).axis === axis ? [] : keeps(axis);
  if (u.op !== "RESHAPE") return [];
  const long = (sh: readonly number[]) => sh.flatMap((d, i) => (d === 1 ? [] : [i])), a = long(u.shape), b = long(s.shape);
  return a.length === b.length && a.every((i, k) => u.shape[i] === s.shape[b[k]!]) ? keeps(b[a.indexOf(axis)] ?? -1) : [];
};
// sources first, on a stack of its own: a chain of joins runs thousands of nodes deep
function sourcesFirst<K>(root: K, done: (k: K) => boolean, needs: (k: K) => K[], make: (k: K) => void): void {
  const todo = [root];
  while (todo.length) {
    const k = todo[todo.length - 1]!;
    if (done(k)) { todo.pop(); continue; }
    const first = needs(k).filter((n) => !done(n));
    if (first.length) todo.push(...first); else { make(k); todo.pop(); }
  }
}
const EDGES = new WeakMap<UOp, (readonly number[])[]>();                       // a node's edges, by axis
const NO_EDGES: readonly number[] = [];
const edgesOf = (u: UOp, axis: number): readonly number[] => {
  const got = (k: Along) => EDGES.get(k.u)?.[k.axis];
  sourcesFirst<Along>({ u, axis }, (k) => got(k) !== undefined, (k) => down(k.u, k.axis), (k) => {
    const below = down(k.u, k.axis).map((d) => got(d)!), g = k.u.arg as { axis: number; before: number };
    const all = k.u.op === "PAD" && g.axis === k.axis ? [g.before, g.before + k.u.src[0]!.shape[k.axis]!, ...below[0]!.map((e) => e + g.before)] : below.flat();
    const byAxis = EDGES.get(k.u) ?? [];
    byAxis[k.axis] = all.length ? [...new Set(all)].sort((a, b) => a - b) : NO_EDGES;
    EDGES.set(k.u, byAxis);
  });
  return got({ u, axis })!;
};
// u from `start` for `len` along `axis`, where no edge of u lies inside that stretch
const between = (u: UOp, axis: number, start: number, len: number, memo: Map<string, UOp>): UOp => {
  type Part = Along & { start: number; len: number };
  const key = (k: Part) => `${k.u.id} ${k.axis} ${k.start} ${k.len}`, got = (k: Part) => memo.get(key(k));
  const whole = (k: Part) => (k.start === 0 && k.len === k.u.shape[k.axis]) || !edgesOf(k.u, k.axis).length;
  // a pad along the axis: where in its piece the stretch lies, or null in its zeros
  const piece = (k: Part): Part | null => {
    const g = k.u.arg as { axis: number; before: number }, s = k.u.src[0]!, at = k.start - g.before;
    return at >= 0 && at + k.len <= s.shape[k.axis]! ? { u: s, axis: k.axis, start: at, len: k.len } : null;
  };
  const own = (k: Part) => k.u.op === "PAD" && (k.u.arg as { axis: number }).axis === k.axis;
  const needs = (k: Part): Part[] => (whole(k) ? [] : own(k) ? [piece(k)].filter((p) => p !== null) : down(k.u, k.axis).map((d) => ({ ...d, start: k.start, len: k.len })));
  sourcesFirst<Part>({ u, axis, start, len }, (k) => got(k) !== undefined, needs, (k) => {
    const v = k.u, g = v.arg as { axis: number; before: number; after: number }, shape = v.shape.map((d, i) => (i === k.axis ? k.len : d)), from = needs(k).map((p) => got(p)!);
    memo.set(key(k),
      whole(k) ? (k.len === v.shape[k.axis] ? v : slice(v, k.axis, k.start, k.len))
      : own(k) ? from[0] ?? broadcastTo(konst(0), shape)
      : v.op === "PAD" ? pad(from[0]!, g.axis, g.before, g.after)
      : v.op === "BROADCAST" ? broadcastTo(from[0]!, shape)
      : v.op === "RESHAPE" ? reshape(from[0]!, shape)
      : v.op === "PERMUTE" ? permute(from[0]!, v.arg as number[])
      : v.op === "SLICE" ? slice(from[0]!, g.axis, (v.arg as { start: number }).start, (v.arg as { len: number }).len)
      : node(v.op, from, v.arg, shape));
  });
  return got({ u, axis, start, len })!;
};
export const simplifyMany = (roots: UOp[]): UOp[] => graphRewriteMany(roots, SIMPLIFY);

// The memory a plan computes into, all of it, is refused past a budget: a broadcast one
// axis too big must be an Error, not exhaust the machine's memory (on Apple silicon the GPU
// shares it with everything else). `materialized` names the nodes the backend allocates.
export const MEMORY_BUDGET = 2 ** 31;
export const checkMemory = (roots: readonly UOp[], materialized: Op): void => {
  const pieces = toposort(roots).filter((u) => u.op === materialized), bytes = pieces.reduce((n, u) => n + numel(u.shape) * 4, 0);
  if (bytes <= MEMORY_BUDGET) return;
  const big = pieces.reduce((a, u) => (numel(u.shape) > numel(a.shape) ? u : a)), gb = (b: number) => `${(b / 2 ** 30).toFixed(1)} GB`;
  const where = big.site ? ` from ${siteLabel(big.site)}` : "";
  throw Object.assign(new Error(`this needs ${gb(bytes)} of memory at once – more than the ${MEMORY_BUDGET / 2 ** 30} GB Fluent allows; the largest piece, [${big.shape.join(" ")}]${where}, takes ${gb(numel(big.shape) * 4)}: compute it in smaller pieces`), { site: big.site });
};

// Σ-linearity at the SCHEDULE level (reordering float summation is a schedule license —
// the tile and coop tree-reduces already take it). ∇'s fork-summed cotangents (several
// reduce chains added per weight) become ONE chain whose sum-of-products body the split-K
// tile printer catches: ADD(W a, W b) → W(ADD(a, b)) for one linear wrapper W – a Σ, or a
// reshape or permute in the way of one. A body joins only while one kernel can read it: a
// weight a loop reads every round has a cotangent a round, and their products joined past
// MAX_INPUTS split into partial sums the size of the product – [M, k, n] for a matrix's.
// The schedule rewrites by the exact laws and this one in one pass.
const SCHED_REWRITES: Rule[] = [...SIMPLIFY, (u) => {
  const [x, y] = u.src as [UOp, UOp];
  if (u.op !== "ADD" || x.op !== y.op || !(x.op === "RESHAPE" || x.op === "PERMUTE" || (x.op === "REDUCE" && (x.arg as { op: string }).op === "ADD"))) return null;
  const a = x.src[0]!, b = y.src[0]!;
  if (JSON.stringify(x.arg) !== JSON.stringify(y.arg) || !sameShape(a.shape, b.shape) || loadsOf(b, loadsOf(a)).size > MAX_INPUTS) return null;
  return node(x.op, [node("ADD", [a, b], null, a.shape)], x.arg, u.shape);
}];
// what a body fused into one kernel loads: the values it reaches through elementwise ops and
// views, a small constant aside
function loadsOf(u: UOp, out = new Set<number>(), seen = new Set<number>()): Set<number> {
  if (seen.has(u.id)) return out;
  seen.add(u.id);
  if (ELEM.has(u.op) || VIEW.has(u.op)) for (const s of u.src) loadsOf(s, out, seen);
  else if (!small(u)) out.add(u.id);
  return out;
}

// ---- the schedule ----------------------------------------------------------------
// Measured platform constants: inlining a kernel that carries a loop trades a dispatch for
// `indexSpace·loopExtent` recomputed flops — pays under ~2e7. A contraction shorter than
// tileMinK runs as a plain nest, not a tile: tests/bench-tile.ts re-derives that one. The
// workgroups that fill the machine (fill), the fewest steps a thread of a split loop runs
// (groupSteps) and the outputs, side by side in memory, from which a thread each beats a
// workgroup each (coopFew) pick a reduction's form on the GPU: tests/bench-reduce.ts
// re-derives them. A node read more often than it has elements is recomputed while that
// costs fewer ops an element than its store and read (recompute), and a chain of loops
// folded into one thread stops at perThread steps: tests/bench-fuse.ts re-derives both.
export const COST = { reduceBudget: 2e7, perElem: 4096, tile: 16, tileMinM: 2, tileMinK: 8, fill: 96, groupSteps: 4, coopFew: 256, recompute: 300, perThread: 64 };
const ELEM = new Set<Op>(["ADD", "MULTIPLY", "RECIPROCAL", "EXP", "LOG", "SQRT", "LESS_THAN", "WHERE", "MATH"]);
const VIEW = new Set<Op>(["BROADCAST", "PERMUTE", "RESHAPE", "SLICE", "WINDOW"]);
const INDEX = new Set<Op>(["IADD", "IMUL", "IDIV", "IMOD"]);
const MAX_INPUTS = 6;                                                          // soft cap on kernel growth (computing in place stops here; mandatory reads may still add)
const HARD_INPUTS = 8;                                                         // past this a kernel is rebuilt materialize-everything. THE TARGET IS THE BROWSER: Chrome/Dawn caps storage buffers at 10/stage (Deno's Metal wgpu falsely reports 31), so inputs+output ≤ 9+1 = 10
export const REGION = 1024;                                                           // the most ops a kernel computes in place
// An input this small – a point, a color, a table of corners – shares a binding: a kernel
// with more inputs than the device binds reads its small ones from blocks of HARD_INPUTS
// (packMany), so they cost one binding a block
const SMALL_INPUT = 256;
const small = (x: UOp): boolean => (x.op === "BUFFER" || x.op === "CONSTANT") && numel(x.shape) <= SMALL_INPUT;
const bindings = (xs: readonly UOp[]): number => { const s = xs.filter(small).length; return xs.length - s + Math.ceil(s / HARD_INPUTS); };

// How many ops read each node, a view's reads counted at the node it views, and through how
// many ways: as it is laid out (itself, or a view that only relabels it), through each other
// view, as each gather's table, by each pad. Reads one way are reads at one index; another
// way reads it at other indices. A way names the elements it takes: as many as its view has,
// where no element repeats in it (no broadcast, no window), else all of them, endlessly.
function readers(roots: UOp[]): { reads: Map<number, number>; ways: Map<number, Map<string, number>> } {
  const reads = new Map<number, number>(), ways = new Map<number, Map<string, number>>();
  for (const u of toposort(roots)) {
    if (VIEW.has(u.op)) continue;
    u.src.forEach((s0, i) => {
      let s = s0, plain = true;
      while (VIEW.has(s.op)) { plain &&= s.op !== "WINDOW"; s = s.src[0]!; }
      const vm = viewMap(s0), w = ways.get(s.id) ?? new Map<string, number>(), other = u.op === "PAD" || (u.op === "GATHER" && i === 0) || vm.base !== s;
      reads.set(s.id, (reads.get(s.id) ?? 0) + 1);
      ways.set(s.id, w);
      w.set(other ? `#${u.id}:${i}` : vm.offset === 0 && sameShape(vm.strides, strides(s0.shape)) ? "=" : `${vm.offset}:${vm.strides}:${s0.shape}`,
        !other && plain && vm.strides.every((st, d) => st || s0.shape[d] === 1) ? numel(s0.shape) : Infinity);
    });
  }
  return { reads, ways };
}

// the loop work one element of a kernel costs: a loop is its extent times its body's, a
// nest multiplies down, side-by-side loops count once – the costliest of them. Kept on the
// node, so the walk over a DAG stays linear
export const accCost = (v: UOp): number => {
  if (v.loopCost !== undefined) return v.loopCost;
  let c = 1;
  for (const s of v.src) c = Math.max(c, accCost(s));
  if (v.op === "ACC") c *= (v.src[0]!.arg as { extent: number }).extent;
  v.loopCost = c;
  return c;
};

// the loop variables an index reads
export const rangesIn = (u: UOp): ReadonlySet<UOp> => {
  if (u.ranges) return u.ranges;
  const out = new Set<UOp>(u.op === "RANGE" ? [u] : []);
  for (const s of u.src) for (const r of rangesIn(s)) out.add(r);
  u.ranges = out;
  return out;
};

// the loop steps a value at index ix runs for each of its kernel's threads: the loops its
// index reads, the thread's own index aside
const steps = (ix: UOp, gid: UOp): number => { let n = 1; for (const r of rangesIn(ix)) if (r !== gid) n *= (r.arg as { extent: number }).extent; return n; };
// the ops one element of a map costs computed in place, down to what is not a map, counted
// until they pass `most`; and the same with the loops it computes in place, each its
// source's ops a step, and those loops
const mapOps = (u: UOp, most: number): number => {
  let n = 0;
  const seen = new Set<number>(), go = (v: UOp): void => { if (seen.has(v.id) || n > most || (!ELEM.has(v.op) && !VIEW.has(v.op) && v.op !== "PAD")) return; seen.add(v.id); if (!VIEW.has(v.op)) n++; v.src.forEach(go); };
  go(u);
  return n;
};
const INLINE = new Set<Op>([...ELEM, ...VIEW, "PAD", "GATHER", "REDUCE"]);
const loopOps = (u: UOp, store: Set<number>): { ops: number; loops: UOp[] } => {
  let ops = 0;
  const seen = new Set<number>(), loops: UOp[] = [], go = (v: UOp, k: number): void => {
    if (seen.has(v.id) || ops > REGION || (v !== u && store.has(v.id)) || !INLINE.has(v.op)) return;
    seen.add(v.id);
    if (!VIEW.has(v.op)) ops += k;
    if (v.op === "REDUCE" && v !== u) loops.push(v);
    for (const s of v.src) go(s, v.op === "REDUCE" ? k * v.src[0]!.shape[(v.arg as { axis: number }).axis]! : k);
  };
  go(u, 1);
  return { ops, loops };
};
// What a plan stores, decided once, before a kernel is built. Readers first: how often each
// node would be computed in place, in each kernel that computes it – an element of a stored
// node once, a reduction's source once each step of its loop, a node read one way once in a
// kernel however many of its ops read it. Then, as each node is reached:
// - a reduction more than one op reads, past UNROLL steps, is stored, as is one computed again
//   in each of several kernels, or computed in one kernel again and again where that costs
//   more than storing it;
// - a map more than one op reads, computed in place more often than it has elements, is stored
//   where that costs more than storing it – unless what costs is a loop it computes in place:
//   then the loop is stored, and the map is computed where it is read.
// And one whose expression down to what is stored is larger than REGION ops, where it is no
// larger than its sources – never a product broadcast to be summed: its size is at most its
// sources' sizes added up, and at most the stretch of the topological order its nodes lie in;
// past REGION by both, its nodes are counted one by one.
function stores(roots: UOp[], reads: Map<number, number>, ways: Map<number, Map<string, number>>): Set<number> {
  const order = toposort(roots), store = new Set(roots.map((r) => r.id)), at = new Map<number, Map<number, number>>();
  const base = (x: UOp): UOp => { while (VIEW.has(x.op)) x = x.src[0]!; return x; };
  // the two sides of a product a sum of COST.tile steps or more runs over: stored, it runs as a tile
  const factors = new Set<number>();
  for (const u of order) {
    const p = u.op === "REDUCE" && (u.arg as { op: Fold }).op === "ADD" && u.src[0]!.shape[(u.arg as { axis: number }).axis]! >= COST.tile ? base(u.src[0]!) : null;
    if (p?.op === "MULTIPLY") for (const x of p.src) factors.add(base(x).id);
  }
  for (let i = order.length - 1; i >= 0; i--) {
    const u = order[i]!;
    if (VIEW.has(u.op)) continue;
    const n = Math.max(numel(u.shape), 1), m = at.get(u.id) ?? new Map([[u.id, n]]), r = reads.get(u.id) ?? 1;
    let e = 0, crowded = false;
    for (const c of m.values()) { e += c; crowded ||= c > n; }
    const a = e / n, steps = u.op === "REDUCE" ? u.src[0]!.shape[(u.arg as { axis: number }).axis]! : 1;
    if (!store.has(u.id)) {
      if (u.op === "REDUCE") { if ((r > 1 && steps > UNROLL) || (a > 1 && (!crowded || stored(loopOps(u, store).ops, a)))) store.add(u.id); }
      else if (ELEM.has(u.op) && (r > 1 || factors.has(u.id)) && a > 1) {
        if ((factors.has(u.id) && a >= COST.tile) || stored(mapOps(u, Math.min(REGION, (COST.recompute + a) / (a - 1))), a)) store.add(u.id);
        else { const l = loopOps(u, store); if (stored(l.ops, a)) for (const x of l.loops) store.add(x.id); }
      }
    }
    const mine = store.has(u.id) ? new Map([[u.id, n]]) : m;
    for (const s of new Set(u.src.map(base))) {
      const t = at.get(s.id) ?? new Map<number, number>(), one = (ways.get(s.id)?.size ?? 1) === 1;
      for (const [k, c] of mine) t.set(k, one ? Math.max(t.get(k) ?? 0, c * steps) : (t.get(k) ?? 0) + c * steps);
      at.set(s.id, t);
    }
  }
  for (const r of roots) store.delete(r.id);
  const index = new Map(order.map((u, i) => [u.id, i])), srcs = order.map((u) => u.src.map((x) => index.get(base(x).id)!)), size = new Int32Array(order.length), first = new Int32Array(order.length), seen = new Int32Array(order.length);
  for (let i = 0; i < order.length; i++) {
    let n = 1, from = i;
    for (const j of srcs[i]!) if (!store.has(order[j]!.id)) { n += size[j]!; from = Math.min(from, first[j]!); }
    first[i] = from;
    if (n > REGION && i - from + 1 > REGION) {
      const stack = [i];
      n = 0;
      while (stack.length && n <= REGION) { const x = stack.pop()!; if (seen[x] === i + 1) continue; seen[x] = i + 1; n++; for (const y of srcs[x]!) if (!store.has(order[y]!.id)) stack.push(y); }
      if (n > REGION && ELEM.has(order[i]!.op) && numel(order[i]!.shape) <= Math.max(...srcs[i]!.map((j) => numel(order[j]!.shape)))) { store.add(order[i]!.id); n = 0; first[i] = i; }
    }
    size[i] = Math.min(n, i - from + 1);
  }
  return store;
}
// Whether a node of `work` ops an element, computed `a` times an element, costs more than
// storing it and reading it back: an element's store and first read cost COST.recompute
// ops, and each read after it, from the cache, one op.
const stored = (work: number, a: number): boolean => work * (a - 1) > COST.recompute + a;

// Fusion builds each kernel from the graph, once. A node read at an index is computed there,
// once for each (node, index) in a kernel – a fork read twice at one index is one value,
// x·x·x·x is 2 multiplies – unless the plan stores it: then every reader loads it. `store`
// names the nodes the plan stores; it grows as the kernels are built, by what their bodies
// show.
// `planNotes` counts the copies the plans have noted – their work, the same on any machine
// `fusions` counts the plans fused so far
let notes = 0, fusions = 0;
export const planNotes = (): number => notes;
function fuseWith(roots: UOp[], reads: Map<number, number>, store: Set<number>): UOp[] {
  // a node's kernel
  const built = new Map<number, UOp>();
  // an index by its structure – the same index built twice is one number – and a value in it,
  // a gather's row, by identity. A key names its sources by their numbers, so it is as short
  // for an index nested many views deep as for a flat one. The numbers are this plan's: a
  // node keeps its number with the plan that gave it
  const pass = ++fusions, byKey = new Map<string, number>();
  // The plan's rule for storing a node, as its kernels grow: each node's copies computed in
  // place so far, in any kernel – the computations they make, the most work one does – and a
  // node whose next copy would take them past what storing it costs is stored now, and that
  // copy, and every later one, loads it. Deciding it as copies are made keeps a chain of forks
  // read at two indices each, butterflies, from building 2^depth copies first. Each note keeps
  // the count it replaces, so an undone copy, or a body built again, takes its notes back.
  const tally = new Map<number, [number, number]>();
  // a literal is one node for its value in the plan
  const literals = new Map<string, UOp>();
  const literal = (v: number): UOp => {
    const k = Object.is(v, -0) ? "-0" : String(v);
    let u = literals.get(k);
    if (!u) literals.set(k, (u = konst(v)));
    return u;
  };
  const iNum = (u: UOp): number => {
    if (u.inumPass === pass) return u.inum!;
    const k = u.op === "ICONST" ? `${u.arg}` : INDEX.has(u.op) ? `${u.op}(${u.src.map(iNum).join(",")})` : `#${u.id}`;
    let n = byKey.get(k);
    if (n === undefined) byKey.set(k, (n = byKey.size));
    u.inum = n; u.inumPass = pass;
    return n;
  };

  // one kernel's body: `outN` threads, `gid` a thread's index, `cap` its bindings. Computing
  // in place stops at the cap – a map larger than the kernel and than all it reads there, at
  // the device's slots when `grow` – but mandatory reads may still push past them: the caller retries an
  // over-wide kernel without `grow`, then with cap 0 (load everything not mandatory).
  const body = (outN: number, gid: UOp, cap: number, grow: boolean) => {
    const inputs: UOp[] = [], slot = new Map<number, number>(), memo = new Map<number, Map<number, UOp>>(), keys: [number, number][] = [], here: [UOp, UOp, number][] = [];
    const over = new Set<number>();                                           // the maps whose reads took the kernel past its cap
    const loops = new Map<number, number>(), loop = (u: UOp) => loops.get(u.id) ?? 1;   // the steps a value's loops run, for each of its own
    const input = (b: UOp): number => { let i = slot.get(b.id); if (i === undefined) { i = inputs.length; inputs.push(b); slot.set(b.id, i); if (small(b)) smalls++; } return i; };
    let smalls = 0;
    const wide = () => inputs.length - smalls + Math.ceil(smalls / HARD_INPUTS) > cap;           // the bindings, as `bindings` counts them, past the cap
    const noted: [number, [number, number] | undefined][] = [];
    const note = ([x, i, w]: [UOp, UOp, number]) => { notes++; const t = tally.get(x.id); noted.push([x.id, t]); tally.set(x.id, [(t?.[0] ?? 0) + outN * steps(i, gid), Math.max(t?.[1] ?? 0, w)]); };
    const costlier = (v: UOp, ix: UOp): boolean => {
      const t = tally.get(v.id);
      if (!t || v.op === "GATHER" || (reads.get(v.id) ?? 1) < 2) return false;
      const n = Math.max(numel(v.shape), 1), e = t[0] + outN * steps(ix, gid);
      if (e <= n || !stored(t[1], e / n)) return false;
      store.add(v.id);
      return true;
    };
    // whether v, read at ix, is computed here or loaded from its own kernel. A map is computed
    // where it is read – a loop it reads decides for itself – and so is a gather, a read of
    // its table
    const inPlace = (v: UOp, ix: UOp, whole: boolean): boolean => {
      if (store.has(v.id) || over.has(v.id) || v.op === "SCATTER_ADD") return false;
      if (v.op !== "REDUCE") return true;
      const b = kernelOf(v), c = accCost(b.src[1]!);
      if (bindings([...inputs, ...kInputs(b).filter((x) => !slot.has(x.id))]) > cap) return false;
      // a loop nest more than one op reads, or one the plan stores, is computed once
      if ((reads.get(v.id) ?? 1) > 1 && c > UNROLL) return false;
      // two budgets: TOTAL recompute (dispatch-vs-flops) and PER-THREAD work – a loop that
      // squares per-thread loops at low thread counts starves the GPU (2048 threads × 8192
      // sequential ops is a 100 ms kernel however you dispatch it)
      const evals = outN * steps(ix, gid), perElem = (evals / outN) * c, amp = evals / Math.max(numel(v.shape), 1);
      // At amplification ≈ 1 (each element taken once) a reduction that is the reader's
      // whole body does the two-stage work minus the round trip – traffic elimination, so it
      // is exempt from the recompute budget: a chain of sums over a body with no loop of its
      // own is what the split-K tile and the split reduction print. Over a body with a loop,
      // nothing splits it, so it folds only within COST.perThread steps a thread. A scalar
      // output (a loss) never folds: the graph would run as one serial thread.
      const chain = (x: UOp): boolean => (x.op === "ACC" ? chain(x.src[1]!) : accCost(x) === 1);
      const traffic = whole && amp <= 1.01 && outN >= 2 && (chain(b.src[1]!) || perElem <= COST.perThread);
      // a loop computed inside another runs once per step of the outer loop, on one thread –
      // stored it runs on its own, in parallel; only a short one pays
      const nested = evals > outN && c > 16;
      // TOTAL recompute: what the reader evaluates beyond computing v once. A loop as long as
      // a tile is priced whole: stored, a contraction runs as a tile
      const extra = (c >= COST.tile ? evals : evals - Math.max(numel(v.shape), 1)) * c;
      return traffic || (!nested && perElem <= COST.perElem && extra <= COST.reduceBudget);
    };
    // v at flat index ix, `whole` while v is all the kernel computes
    const value = (v: UOp, ix: UOp, whole = false): UOp => {
      const s = scalarOf(v);
      if (s !== null) return literal(s);                                       // a scalar constant is a literal — no buffer, no slot
      const at = iNum(ix);
      let o = memo.get(at)?.get(v.id);
      if (o) return o;
      if (VIEW.has(v.op)) {                                                    // a view folds into the index; an unfoldable reshape reads its source's
        const vm = viewMap(v), e = bcIndex(vm.strides, v.shape, ix);
        o = vm.base === v ? value(v.src[0]!, ix, whole) : value(vm.base, vm.offset ? iadd(e, iconst(vm.offset)) : e, whole);
      } else if (v.op === "CONSTANT" || v.op === "BUFFER") o = load(input(v), ix);
      else if (v.op === "IOTA") o = ival(ix);
      else if (v.op === "RANDOM") o = node("RAND", [ix, load(input(v.src[0]!), iconst(0))], null, []);
      else if (v.op === "PAD") {                                               // the source where the index lands inside it, 0 around it
        const { axis, before } = v.arg as { axis: number; before: number }, src = v.src[0]!;
        const pst = strides(v.shape), sst = strides(src.shape), len = src.shape[axis]!;
        let srcIdx: UOp = iconst(0);
        for (let d = 0; d < v.shape.length; d++) srcIdx = iadd(srcIdx, imul(imod(idiv(ix, iconst(pst[d]!)), iconst(v.shape[d]!)), iconst(sst[d]!)));
        const c = ival(imod(idiv(ix, iconst(pst[axis]!)), iconst(v.shape[axis]!)));
        const below = node("LESS_THAN", [c, konst(before + len)], null, []);
        const inside = before ? node("MULTIPLY", [below, node("ADD", [konst(1), node("MULTIPLY", [node("LESS_THAN", [c, konst(before)], null, []), konst(-1)], null, [])], null, [])], null, []) : below;
        o = node("WHERE", [inside, value(src, iadd(srcIdx, iconst(-before * sst[axis]!))), konst(0)], null, []);   // wraps below 0 only where `inside` is 0
      } else if (inPlace(v, ix, whole) && !costlier(v, ix)) {
        // a map whose reads take the kernel past its cap is undone, and loaded – but not one
        // larger than the kernel and than all it reads here, while the device binds them:
        // storing it, read many elements to a thread, would write more than the kernel and
        // than computing it here reads – a gather's rows, the pixels of a picture's text
        const mark = [inputs.length, keys.length, here.length, noted.length] as const, entry: [UOp, UOp, number] = [v, ix, 0];
        here.push(entry);
        o = own(v, ix, whole);
        entry[2] = (here.length - mark[2]) * loop(o);                     // its work: the values it computes here, each as often as its loops run
        const larger = () => numel(v.shape) > Math.max(outN, inputs.slice(mark[0]).reduce((n, x) => n + Math.max(numel(x.shape), 1), 0));
        if (v.op !== "REDUCE" && wide() && !(grow && bindings(inputs) <= HARD_INPUTS && larger())) {
          for (const x of inputs.splice(mark[0])) { slot.delete(x.id); if (small(x)) smalls--; }
          for (const [i, id] of keys.splice(mark[1])) memo.get(i)!.delete(id);
          here.length = mark[2];
          for (const [id, t] of noted.splice(mark[3]).reverse()) t ? tally.set(id, t) : tally.delete(id);
          over.add(v.id);
          o = load(input(kernelOf(v)), ix);
        } else note(entry);
      } else {
        // a loop one reader loads is stored: every later reader loads it too
        if (v.op === "REDUCE") store.add(v.id);
        o = load(input(kernelOf(v)), ix);
      }
      let row = memo.get(at);
      if (!row) memo.set(at, (row = new Map()));
      row.set(v.id, o); keys.push([at, v.id]);
      return o;
    };
    // v's own op at ix
    const own = (v: UOp, ix: UOp, whole: boolean): UOp => {
      if (ELEM.has(v.op)) { const s = v.src.map((x) => value(x, ix)), o = node(v.op, s, v.arg, []); loops.set(o.id, Math.max(...s.map(loop))); return o; }
      if (v.op === "REDUCE") {                                                 // an ACC over the reduced axis, its source computed in the body
        const a = v.arg as { axis: number; keepdims: boolean; op: Fold }, inSh = v.src[0]!.shape, inSt = strides(inSh), k = range(inSh[a.axis]!);
        const mapped = v.shape.map((_, d) => inSt[a.keepdims ? d : d < a.axis ? d : d + 1]!);
        const b = value(v.src[0]!, iadd(bcIndex(mapped, v.shape, ix), imul(k, iconst(inSt[a.axis]!))), whole), o = acc(a.op, k, b);
        loops.set(o.id, inSh[a.axis]! * loop(b));
        return o;
      }
      // out[i] = table[idx[i]]: the index computed where it is read, the table read at the row
      // it names, through its views. A gather that takes each element of the table's base
      // about once computes a computed table where it takes it – a gather of a gather is one
      // read; one that takes them many times reads them stored
      const [t, i] = v.src as [UOp, UOp], b = i.shape.length - 1, R = Math.max(numel(t.shape.slice(b + 1)), 1), vm = viewMap(t);
      const j = idiv(ix, iconst(R)), at = iadd(imul(iidx(value(i, j)), iconst(R)), imod(ix, iconst(R)));
      // a batch's rows lie after the rows of the batches before it
      const row = b ? iadd(at, imul(idiv(j, iconst(i.shape[b]!)), iconst(t.shape[b]! * R))) : at;
      if (numel(v.shape) <= 2 * Math.max(numel(vm.base.shape), 1)) return value(t, row);
      const e = bcIndex(vm.strides, t.shape, row);
      return load(input(kernelOf(vm.base)), vm.offset ? iadd(e, iconst(vm.offset)) : e);
    };
    const undo = () => { for (const [id, t] of noted.splice(0).reverse()) t ? tally.set(id, t) : tally.delete(id); };
    return { inputs, value, own, undo };
  };

  const kernelOf = (u: UOp): UOp => {
    const m = built.get(u.id); if (m) return m;
    const outer = at.site;
    at.site = u.site;                                                          // a kernel comes from the node it computes
    let out: UOp;
    if (u.op === "CONSTANT" || u.op === "BUFFER") out = u;
    else if (u.op === "SCATTER_ADD") {                                         // out[v,c] = Σ_i (idx[i]==v ? values[i,c] : 0) — GATHER's transpose, as one nest
      const idx = u.src[0]!, B = idx.shape.length - 1, k = idx.shape[B]!, size = (u.arg as { size: number }).size, R = Math.max(numel(u.shape.slice(B + 1)), 1);
      const gid = range(Math.max(numel(u.shape), 1)), i = range(k), q = idiv(gid, iconst(R));
      // a batch's rows take the batch's own k indices, never every batch's
      const [v, at] = B ? [imod(q, iconst(size)), iadd(imul(idiv(q, iconst(size)), iconst(k)), i)] : [q, i];
      // an index names the row of its whole part, the row GATHER reads; NaN names none
      const hit = node("MATH", [node("MATH", [load(0, at)], { fn: "trunc" }, []), ival(v)], { fn: "eq" }, []);
      // selected, not multiplied: an ∞ in another row's values is not 0·∞ here
      const b = node("WHERE", [hit, load(1, iadd(imul(at, iconst(R)), imod(gid, iconst(R)))), konst(0)], null, []);
      out = fused(gid, acc("ADD", i, b), [kernelOf(u.src[0]!), kernelOf(u.src[1]!)], u.shape);
    } else {
      // the kernel computes its own node at each element; a view that reaches here is a root,
      // a strided copy, and an unfoldable reshape copies its source's region
      const top = VIEW.has(u.op) && viewMap(u).base === u ? u.src[0]! : u;
      let undo = () => {};
      const mk = (cap: number, grow = false): UOp => {
        undo();
        const n = Math.max(numel(u.shape), 1), gid = range(n), b = body(n, gid, cap, grow);
        undo = b.undo;
        return fused(gid, ELEM.has(top.op) || top.op === "REDUCE" || top.op === "GATHER" ? b.own(top, gid, true) : b.value(top, gid, true), b.inputs, u.shape);
      };
      // mandatory reads that overflow the device's binding slots leave the larger maps to be
      // loaded, and then everything; a body built again first takes its notes back
      out = mk(MAX_INPUTS, true);
      if (bindings(kInputs(out)) > HARD_INPUTS) out = mk(MAX_INPUTS);
      if (bindings(kInputs(out)) > HARD_INPUTS) out = mk(0);
    }
    built.set(u.id, out);
    at.site = outer;
    return out;
  };
  // Pre-build every loop nest and every node the plan stores, in topological order, so
  // kernelOf() seldom recurses deeper than one kernel — real graphs are thousands of nodes deep.
  for (const u of toposort(roots)) if (u.op === "REDUCE" || u.op === "SCATTER_ADD" || store.has(u.id)) kernelOf(u);
  const plan = roots.map(kernelOf);
  return plan;
}

// ---- small inputs share a binding -----------------------------------------------------
// A kernel with more inputs than the device binds reads its small ones from blocks: a block
// is a kernel laying up to HARD_INPUTS of them one after another, and a read of one becomes
// a read of its block at its offset.
const block = (xs: readonly UOp[]): { k: UOp; at: number[] } => {
  const at: number[] = [];
  let total = 0;
  for (const x of xs) { at.push(total); total += numel(x.shape); }
  const g = range(Math.max(total, 1)), c = ival(g);
  let v: UOp = konst(0);
  xs.forEach((x, j) => {
    const below = (n: number) => node("LESS_THAN", [c, konst(n)], null, []);
    const inside = node("MULTIPLY", [below(at[j]! + numel(x.shape)), node("ADD", [konst(1), node("MULTIPLY", [below(at[j]!), konst(-1)], null, [])], null, [])], null, []);
    v = node("WHERE", [inside, load(j, iadd(g, iconst(-at[j]!))), v], null, []);   // wraps below the offset only where `inside` is 0
  });
  return { k: fused(g, v, [...xs], [total]), at };
};
const packMany = (plan: UOp[]): UOp[] => {
  const memo = new Map<number, UOp>();
  for (const k of toposort(plan, (u) => (u.op === "FUSED" ? kInputs(u) : []))) {
    if (k.op !== "FUSED") continue;
    const ins = kInputs(k).map((x) => memo.get(x.id) ?? x);
    let out = ins.every((x, i) => x === kInputs(k)[i]) ? k : node("FUSED", [k.src[0]!, k.src[1]!, ...ins], null, k.shape, k.site);
    const smalls = ins.map((x, i) => (small(x) ? i : -1)).filter((i) => i >= 0);
    if (ins.length > HARD_INPUTS && smalls.length > 1) {
      const rest = ins.map((_, i) => i).filter((i) => !small(ins[i]!)), slot = new Map<number, [number, number]>(rest.map((i, j) => [i, [j, 0]]));
      const blocks: UOp[] = [];
      for (let b = 0; b < smalls.length; b += HARD_INPUTS) {
        const part = smalls.slice(b, b + HARD_INPUTS), { k: bk, at } = block(part.map((i) => ins[i]!));
        part.forEach((i, j) => slot.set(i, [rest.length + blocks.length, at[j]!]));
        blocks.push(bk);
      }
      const seen = new Map<number, UOp>();
      const move = (v: UOp): UOp => {
        let w = seen.get(v.id);
        if (w) return w;
        const src = v.src.map(move);
        if (v.op === "LOAD") { const [s, off] = slot.get((v.arg as { slot: number }).slot)!; w = load(s, off ? iadd(src[0]!, iconst(off)) : src[0]!); }
        else w = src.every((x, i) => x === v.src[i]) ? v : rebuild(v.op, src, v.arg, v.shape);
        seen.set(v.id, w);
        return w;
      };
      out = node("FUSED", [k.src[0]!, move(k.src[1]!), ...rest.map((i) => ins[i]!), ...blocks], null, k.shape, k.site);
    }
    memo.set(k.id, out);
  }
  return plan.map((r) => memo.get(r.id) ?? r);
};

// ---- optimize: simplify → schedule → fuse → pack; result = leaves + FUSED only ---------
export function optimizeMany(roots: UOp[]): UOp[] {
  const s = graphRewriteMany(roots, SCHED_REWRITES), { reads, ways } = readers(s);
  const g = packMany(fuseWith(s, reads, stores(s, reads, ways)));
  for (const u of toposort(g, (u) => (u.op === "FUSED" ? kInputs(u) : [])))   // legality: only leaves and kernels may reach the executor
    if (u.op !== "FUSED" && u.op !== "CONSTANT" && u.op !== "BUFFER" && u.shape.length) throw new Error(`optimize: ${u.op} survived to the kernel boundary`);
  return g;
}
export const optimize = (root: UOp): UOp => optimizeMany([root])[0]!;

// ---- plans: a graph's compiled form, found again by structure -----------------------
// A plan's identity is its structure: ops, args and shapes in a canonical order, leaves
// numbered by position — a device buffer or a tensor constant is rebound on every run, so
// a training step built afresh each tick finds the plan it compiled on the first. A scalar
// constant is part of the structure: the plan's kernels read it from their parameters,
// so a plan for another value shares their shaders.
export function canonical(roots: UOp[]): { key: string; leaves: UOp[] } {
  const index = new Map<number, number>(), leaves: UOp[] = [];
  const parts = toposort(roots).map((u, i) => {
    index.set(u.id, i);
    if (u.op === "BUFFER" || (u.op === "CONSTANT" && u.shape.length)) return `L${leaves.push(u) - 1}[${u.shape}]`;
    if (u.op === "CONSTANT") { const v = (u.arg as Float32Array)[0]!; return `C${Object.is(v, -0) ? "-0" : v}`; }
    return `${u.op}${u.arg === null || u.arg === undefined ? "" : JSON.stringify(u.arg)}[${u.shape}](${u.src.map((x) => index.get(x.id))})`;
  });
  return { key: `${parts.join(";")}|${roots.map((r) => index.get(r.id))}`, leaves };
}

// A plan is built over placeholder leaves, never a run's own: a cached plan holds no data,
// and every run binds its leaves by position.
export const placeholders = (roots: UOp[], leaves: UOp[]): { roots: UOp[]; slots: UOp[] } => {
  const slots = leaves.map((l, i) => buffer(`%slot${i}`, l.shape)), memo = new Map<number, UOp>(leaves.map((l, i) => [l.id, slots[i]!]));
  for (const u of toposort(roots)) {
    if (memo.has(u.id)) continue;
    const src = u.src.map((s) => memo.get(s.id)!);
    memo.set(u.id, src.every((s, i) => s === u.src[i]) ? u : node(u.op, src, u.arg, u.shape, u.site));
  }
  return { roots: roots.map((r) => memo.get(r.id)!), slots };
};
// A backend's plans: for a graph, its plan and the run's leaves bound to the plan's slots.
// A plan stays while the last run to finish, or a run since, uses it: a program keeps its
// plans however many it has, and the plans an edit left behind go. A run stopped for a newer
// text finishes nothing, so what it did not reach stays. Past MAX_PLANS the plan used
// longest ago goes. A plan let go is handed to `drop`. `plansBuilt` counts the plans
// built: a structure found again builds none.
const MAX_PLANS = 8192;
let built = 0, finished = 0;
export const plansBuilt = (): number => built;
export const runFinished = (): void => { finished++; };
// `way` says how the graph is to run, from its leaves – a loop's turns name the leaves that
// are its state – and is part of the plan's identity; `build` gets it with the slots.
export function planner<P>(build: (roots: UOp[], slots: UOp[], way: string) => P, drop: (plan: P) => void = () => {}): (roots: UOp[], way?: (leaves: UOp[]) => string) => { plan: P; bind: Map<number, UOp> } {
  const plans = new Map<string, { plan: P; slots: UOp[]; run: number }>();
  let swept = finished;
  return (roots, way) => {
    if (swept !== finished) {
      swept = finished;
      for (const [k, p] of plans) if (p.run < finished - 1) { plans.delete(k); drop(p.plan); }
    }
    const { key: structure, leaves } = canonical(roots), how = way?.(leaves) ?? "", key = how ? `${structure}|${how}` : structure;
    let hit = plans.get(key);
    if (hit) plans.delete(key);                                                // most recently used last
    else {
      const p = placeholders(roots, leaves);
      hit = { plan: build(p.roots, p.slots, how), slots: p.slots, run: finished };
      built++;
      if (plans.size >= MAX_PLANS) { const [k, old] = plans.entries().next().value!; plans.delete(k); drop(old.plan); }
    }
    hit.run = finished;
    plans.set(key, hit);
    return { plan: hit.plan, bind: new Map(hit.slots.map((s, i) => [s.id, leaves[i]!])) };
  };
}

