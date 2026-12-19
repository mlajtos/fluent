// Print loop nests as WGSL and run them on WebGPU. Codegen is a rewrite (FUSED → KERNEL);
// the executor never mentions an op. Index math, view folding and reduce loops are all
// decided in the IR — cpu.ts walks the same nodes. Every value is f32.

import type { UOp, Syntax, Site } from "./ir.ts";
import { siteLabel, node, numel, sameShape, kInputs, bufName, toposort, MATHS, WGSL_HASH_UNIFORM, range, iconst, iadd, imul, idiv, imod, load, rebuild, nest, planUses, render, bind, infix, INDEX_SYNTAX } from "./ir.ts";
import { optimizeMany, COST, REGION, planner, checkMemory, rangesIn, accCost, MEMORY_BUDGET } from "./opt.ts";

// Dispatches per queue.submit. Submitting each kernel alone costs ~15× in dispatch
// overhead; one submit per step wedges some drivers and starves the compositor. 16–32 is
// where measured runtimes sit (TVM's sweep peaks at 32).
const SUBMIT_CHUNK = 32;
// Chrome on Mac allows 10 storage buffers per stage: 9 inputs and the output; and 65,535
// workgroups per dispatch axis. Past either it drops the command buffer, without an error.
const MAX_BINDINGS = 10, MAX_GROUPS = 65535;

// The shader compiler may regroup float sums – Metal's fast math does, in Chrome – which
// undoes a sum written to cancel exactly, as softmax's gradient is. Each sum passes through
// an integer OR with a zero the compiler can't prove is zero, so it is added as written, as
// the CPU adds it. It also drops a 0 it can see from a sum, and −0 + 0 is 0, not −0: the 0 a
// sum is written with – x + 0, where a sum's loop starts – is zerof(), which it can't see.
const WGSL_ORDERED = `fn ordered(x: f32) -> f32 { return bitcast<f32>(bitcast<u32>(x) | select(0u, 1u, arrayLength(&o) == 0u)); }
fn zerof() -> f32 { return f32(select(0u, 1u, arrayLength(&o) == 0u)); }`;
// WGSL rejects NaN and ±∞ from constant expressions, and the shader compiler may fold a
// −0.0 literal to 0.0; these build them at runtime. WGSL's max may drop a NaN, and its max
// of 0 and −0 is either: maxf keeps the NaN and takes 0 over −0, as Math.max does on the
// CPU, so a maximum is the same in any order.
const WGSL_SPECIALS = `fn nanf() -> f32 { var b = 0x7fc00000u; return bitcast<f32>(b); }
fn inff() -> f32 { var b = 0x7f800000u; return bitcast<f32>(b); }
fn negzf() -> f32 { var b = 0x80000000u; return bitcast<f32>(b); }
fn maxf(a: f32, b: f32) -> f32 { return select(select(max(a, b), bitcast<f32>(bitcast<u32>(a) & bitcast<u32>(b)), a == b), nanf(), (bitcast<u32>(a) & 0x7fffffffu) > 0x7f800000u || (bitcast<u32>(b) & 0x7fffffffu) > 0x7f800000u); }`;
const wgslF32 = (v: number): string => {
  if (!Number.isFinite(v)) return v > 0 ? "inff()" : v < 0 ? "(-inff())" : "nanf()";
  if (Object.is(v, -0)) return "negzf()";
  const s = v.toString().replace("e+", "e");
  return /[.e]/.test(s) ? s : s + ".0";
};

// Index ops print u32 expressions, value ops f32. A shared subexpression is inlined unless
// it is big: the Metal compiler CSEs better than the printer does, and every `let` pins a
// value into a register — so only a shared subtree large enough that re-inlining would
// bloat the shader becomes a `let`.
const fn1 = (f: string) => (r: (i: number) => string) => `${f}(${r(0)})`;
// a reduction's start and its step, per op
const REDUCE: Record<string, { start: string; step: (a: string, b: string) => string }> = {
  ADD: { start: "zerof()", step: (a, b) => `ordered(${a} + ${b})` }, MUL: { start: "1.0", step: (a, b) => `${a} * ${b}` }, MAX: { start: "-inff()", step: (a, b) => `maxf(${a}, ${b})` },
};
// A kernel's numbers are not its text: a value constant but 0 and 1, the constant term of
// an index – where a row read at its step starts – and how many threads compute are read
// from the kernel's parameters, a uniform bound after its output. Kernels that differ only
// in their numbers – a loop's steps, a map's length – share one shader. Strides and
// divisors stay in the text, where the compiler divides by them cheaply. `params` gathers
// a kernel's words as it is printed, a word for each number it reads: two equal numbers
// are two words, so the text never depends on which numbers happen to be equal.
let params: number[] | null = null;
const slotOf = (w: number): string => { const j = params!.push(w) - 1; return `P[${j >> 2}][${j & 3}]`; };
const word = new Uint32Array(1), wordF32 = new Float32Array(word.buffer);
const param = (v: number): string => {
  if (!params || Object.is(v, 0) || v === 1) return wgslF32(v);
  wordF32[0] = v;
  return `bitcast<f32>(${slotOf(word[0]!)})`;
};
// a u32 number: a word while a kernel is printed, else its text; 0 is always text
const u32 = (w: number): string => (params && w !== 0 ? slotOf(w) : `${w}u`);
// a negative offset wraps, as u32 arithmetic does
const u32Of = (u: UOp): number => { const v = u.arg as number; return v < 0 ? 4294967296 + v : v; };
const offset = (u: UOp, r: () => string): string => (u.op !== "ICONST" ? r() : u32(u32Of(u)));
const WGSL: Syntax = {
  op: {
    ...INDEX_SYNTAX,
    ICONST: (_, u) => `${u32Of(u)}u`,
    IADD: (r, u) => `(${offset(u.src[0]!, () => r(0))} + ${offset(u.src[1]!, () => r(1))})`,
    LOAD: (r, u) => `a${(u.arg as { slot: number }).slot}[${offset(u.src[0]!, () => r(0))}]`,
    CONSTANT: (_, u) => param((u.arg as Float32Array)[0]!),
    IDIV: infix("/"), IIDX: fn1("u32"),
    IVAL: (r, u) => (u.src[0]!.op === "ICONST" ? param(u32Of(u.src[0]!)) : `f32(${r(0)})`),
    ADD: (r, u) => { const t = (i: number) => (u.src[i]!.op === "CONSTANT" && Object.is((u.src[i]!.arg as Float32Array)[0], 0) ? "zerof()" : r(i)); return `ordered(${t(0)} + ${t(1)})`; }, MULTIPLY: infix("*"), RECIPROCAL: (r) => `(1.0 / ${r(0)})`, EXP: fn1("exp"), LOG: fn1("log"), SQRT: fn1("sqrt"),
    LESS_THAN: (r) => `select(0.0, 1.0, ${r(0)} < ${r(1)})`,
    WHERE: (r) => `select(${r(2)}, ${r(1)}, ${r(0)} != 0.0)`,
    // a template may spell an operand more than once – pow's does five times – so an
    // operand that isn't a name or a number is computed once, as a `let`
    MATH: (r, u, c) => MATHS[(u.arg as { fn: string }).fn]!.wgsl(...u.src.map((s, i) => { const a = r(i); return /^-?[\w.]+$/.test(a) ? a : bind(s, a, c); })),
    RAND: (r) => `hashUniform(u32(${r(1)}), ${r(0)})`,
  },
  acc: (a, op, r, n, body, v) => op === "ARGMAX"
    ? `  var ${a}: f32 = 0.0; var ${a}m: f32 = -inff();\n  for (var ${r}: u32 = 0u; ${r} < ${n}u; ${r} = ${r} + 1u) {\n${body.join("\n")}\n    let ${a}v = ${v};\n    if (${a}v > ${a}m || ((bitcast<u32>(${a}v) & 0x7fffffffu) > 0x7f800000u && (bitcast<u32>(${a}m) & 0x7fffffffu) <= 0x7f800000u)) { ${a}m = ${a}v; ${a} = f32(${r}); }\n  }`
    : `  var ${a}: f32 = ${REDUCE[op]!.start};\n  for (var ${r}: u32 = 0u; ${r} < ${n}u; ${r} = ${r} + 1u) {\n${body.join("\n")}\n    ${a} = ${REDUCE[op]!.step(a, v)};\n  }`,
  let: (name, e) => `  let ${name} = ${e};`,
  named: (uses, size) => uses > 1 && size > 12,
};

// n inputs a0…, and the output o after them
const binds = (n: number): string =>
  [...Array.from({ length: n }, (_, i) => `@group(0) @binding(${i}) var<storage, read> a${i}: array<f32>;`), `@group(0) @binding(${n}) var<storage, read_write> o: array<f32>;`].join("\n");
// a CHAIN of ACCs of one op (a folded weight gradient: sum over w of sum over t; a
// picture's maximum: max over rows of max over columns) is one flat K; each range is its
// mixed-radix digit of flat k
const accChain = (v: UOp): { chain: UOp[]; inner: UOp; op: string } => {
  const chain: UOp[] = [], op = v.op === "ACC" ? (v.arg as { op: string }).op : "";
  while (v.op === "ACC" && (v.arg as { op: string }).op === op) { chain.push(v.src[0]!); v = v.src[1]!; }
  return { chain, inner: v, op };
};
const extent = (r: UOp): number => (r.arg as { extent: number }).extent;

// One thread per output element. Workgroups of 256 for anything that fills them; a grid
// beyond 65,535 workgroups on one axis folds into two (the browser drops the whole command
// buffer otherwise).
export function printFused(u: UOp, nIn: number): Printed {
  const n = Math.max(numel(u.shape), 1);
  const WG = n >= 256 ? 256 : 64;
  const groups = Math.ceil(n / WG), GX = Math.min(groups, 32768), ny = Math.ceil(groups / GX);
  const c = nest(WGSL, new Map([[u.src[0]!.id, "i"]]));
  planUses(u.src[1]!, c);
  const body = render(u.src[1]!, c);
  return {
    wgsl: `${binds(nIn)}
@compute @workgroup_size(${WG})
fn main(@builtin(global_invocation_id) g: vec3<u32>) {
  let i = ${ny > 1 ? `g.y * ${GX * WG}u + g.x` : "g.x"}; if (i >= ${u32(n)}) { return; }
${c.scopes[0]!.join("\n")}
  o[i] = ${body};
}`, dispatch: ny > 1 ? [GX, ny] : [groups],
  };
}

// A loop's step that makes each cell of its state from that cell alone takes its turns in
// the thread: the thread reads its cell once, steps it `turns` times and writes it once. A
// cell is one number, or the `K` numbers along the state's last axis. A step that gives
// back the bits it was given would give them every turn after, so the thread stops there: a
// ray that has landed walks no more. `turnWord` is where among the kernel's parameters the
// count of turns stands.
function printTurns(u: UOp, nIn: number, slot: number, turns: number, K: number): Printed {
  const { q, steps, reads } = cellSteps(u, slot, K)!, n = Math.max(numel(u.shape), 1) / K;
  const WG = n >= 256 ? 256 : 64;
  const groups = Math.ceil(n / WG), GX = Math.min(groups, 32768), ny = Math.ceil(groups / GX);
  const c = nest(WGSL, new Map([[q.id, "i"]]));
  for (const [id, k] of reads) c.bound.set(id, `was${k}`);
  for (const step of steps) planUses(step, c);
  const now = steps.map((step) => render(step, c)), bound = `let i = ${ny > 1 ? `g.y * ${GX * WG}u + g.x` : "g.x"}; if (i >= ${u32(n)}) { return; }`, turnWord = params!.length;
  const at = (k: number): string => (K === 1 ? "i" : `i * ${K}u + ${k}u`), each = (line: (k: number) => string, glue = "\n"): string => now.map((_, k) => line(k)).join(glue);
  return {
    wgsl: `${binds(nIn)}
@compute @workgroup_size(${WG})
fn main(@builtin(global_invocation_id) g: vec3<u32>) {
  ${bound}
${each((k) => `  var was${k} = a${slot}[${at(k)}];`)}
  for (var turn = 0u; turn < ${slotOf(turns)}; turn = turn + 1u) {
${c.scopes[0]!.join("\n")}
${each((k) => `    let now${k} = ${now[k]};`)}
    if (${each((k) => `bitcast<u32>(now${k}) == bitcast<u32>(was${k})`, " && ")}) { break; }
${each((k) => `    was${k} = now${k};`)}
  }
${each((k) => `  o[${at(k)}] = was${k};`)}
}`, dispatch: ny > 1 ? [GX, ny] : [groups], turnWord,
  };
}
// The step of each number of a cell, for a step's kernel `u` whose state stands in `slot`
// in cells of `K` numbers: over the cell's index `q`, with which of the cell's numbers each
// read of the state takes – or null, when a read may leave its cell, or the K steps are
// more than a kernel computes in place. PROVED as a tile's reads are: the index of number c
// of cell q is rewritten as q·K + c, and a read of the state must then simplify to q·K + c'.
// What two of a cell's numbers share is one node, computed once.
function cellSteps(u: UOp, slot: number, K: number): { q: UOp; steps: UOp[]; reads: Map<number, number> } | null {
  const n = Math.max(numel(u.shape), 1);
  if (K < 1 || K > REGION || n % K) return null;
  const q = range(n / K), base = imul(q, iconst(K)), one = new Map<string, UOp>(), steps: UOp[] = [], reads = new Map<number, number>();
  for (let c = 0; c < K; c++) {
    const sub = new Map<number, UOp>([[u.src[0]!.id, iadd(base, iconst(c))]]);
    const subst = (v: UOp): UOp => {
      let o = sub.get(v.id);
      if (o) return o;
      o = v.src.length ? rebuild(v.op, v.src.map(subst), v.arg, v.shape) : v;
      if (o.src.length) { const key = `${o.op} ${JSON.stringify(o.arg)} ${o.src.map((x) => x.id)}`; o = one.get(key) ?? (one.set(key, o), o); }
      sub.set(v.id, o);
      return o;
    };
    steps.push(subst(u.src[1]!));
    if (K > 1 && one.size > REGION) return null;
  }
  for (const v of toposort(steps)) {
    if (v.op !== "LOAD" || (v.arg as { slot: number }).slot !== slot) continue;
    const c = imod(v.src[0]!, iconst(K));
    if (idiv(v.src[0]!, iconst(K)) !== q || c.op !== "ICONST") return null;
    reads.set(v.id, c.arg as number);
  }
  return { q, steps, reads };
}

// ── tiling as a schedule rule: match the LOOP NEST, never a name. A tiled matmul is a
// schedule for `for i,j: out[i,j] = Σₖ f(a[…], b[…])`, visible in the IR as an ADD-ACC whose
// body is a sum of terms, each an elementwise function of two reads: a product, or ∇'s
// product in which 0 is strong (mul0). Cooperative staging requires a[…] independent
// of col and b[…] of row — PROVED by rewriting each index over fresh row, col and k
// variables: the index simplifier drops a variable the index does not read, and a read
// that still names both is declined (a wrong assumption here is a silent miscompile).
const VALUE = new Set<UOp["op"]>(["CONSTANT", "ADD", "MULTIPLY", "RECIPROCAL", "EXP", "LOG", "SQRT", "LESS_THAN", "WHERE", "MATH"]);
const idxKey = (v: UOp): string => `${v.op}${v.op === "RANGE" ? v.id : v.op === "ICONST" ? v.arg : ""}(${v.src.map(idxKey)})`;
// a kernel's text and grid; a split one adds the partials' shape and the kernel combining them
interface Printed { wgsl: string; dispatch: number[]; pShape?: number[]; wgsl2?: string; dispatch2?: number[]; turnWord?: number }
// K-groups fill an idle machine: `units` workgroups (tiles, or outputs) too few for it each
// split their K-loop of `steps` steps into G groups, until G·units reaches COST.fill or a
// group would run fewer than COST.groupSteps steps. Each group writes its partial, and a
// second kernel combines them.
const kGroups = (units: number, steps: number): number =>
  units * 2 >= COST.fill ? 1 : Math.max(1, Math.min(Math.ceil(COST.fill / units), Math.floor(steps / COST.groupSteps)));
// the second kernel: o[i] = ⊕ over z of the partial a0[z·n + i]
const combine = (op: string, G: number, n: number): Pick<Printed, "wgsl2" | "dispatch2"> => ({
  wgsl2: `${binds(1)}
@compute @workgroup_size(64)
fn main(@builtin(global_invocation_id) g: vec3<u32>) {
  let i = g.x; if (i >= ${n}u) { return; }
  var acc = ${REDUCE[op]!.start};
  for (var z = 0u; z < ${G}u; z = z + 1u) { acc = ${REDUCE[op]!.step("acc", `a0[z * ${n}u + i]`)}; }
  o[i] = acc;
}`,
  dispatch2: [Math.ceil(n / 64)],
});
function tileNest(u: UOp, nIn: number): Printed | null {
  const { chain, inner, op } = accChain(u.src[1]!);
  if (!chain.length || op !== "ADD") return null;
  // the body may be a SUM of terms (Σ-linearity merges ∇'s fork terms), each staged
  // through its own slab pair
  const terms: UOp[] = [];
  const flat = (v: UOp): void => { if (terms.length > 4) return; if (v.op === "ADD") { flat(v.src[0]!); flat(v.src[1]!); } else terms.push(v); };
  flat(inner);
  if (terms.length > 4) return null;
  // unit axes don't count: a keepdims matmul ends in [...,1], and its N is the last
  // non-unit axis
  const shT = u.shape.filter((d) => d !== 1), sh = shT.length >= 2 ? shT : u.shape;
  const N = sh.at(-1) ?? 1, M = Math.floor(Math.max(numel(u.shape), 1) / Math.max(N, 1)), K = chain.reduce((p, r) => p * extent(r), 1);
  if (M < Math.max(2, COST.tileMinM) || N < 2 || K < 2) return null;   // M = 1 keeps the streaming nest — a tile would idle 15/16 threads
  if (K < COST.tileMinK && chain.length === 1) return null;            // a short K cannot amortize tile staging
  // Occupancy: a tile grid smaller than the machine (weight-grad shapes like [32,96] with
  // K = 5344 give 12 workgroups) leaves the GPU idle on long serial tile loops. A K-GROUP
  // axis fixes it: workgroup z owns a K-slice, runs the same coalesced tile loop over it,
  // and writes a [G,M,N] partial that a second kernel sums. G is the smallest split that
  // fills the machine.
  const T = COST.tile, NT = Math.ceil(N / T), tiles = NT * Math.ceil(M / T), G = kGroups(tiles, Math.ceil(K / T));
  if (G < 2 && tiles * 2 < COST.fill) return null;                     // K too short to split — the plain nest is fine
  const row = range(M), col = range(N), k = range(K), sub = new Map<number, UOp>([[u.src[0]!.id, iadd(imul(row, iconst(N)), col)]]);
  let stride = K;
  for (const r of chain) { stride /= extent(r); sub.set(r.id, imod(idiv(k, iconst(stride)), iconst(extent(r)))); }
  const subst = (v: UOp): UOp => { let o = sub.get(v.id); if (!o) { o = v.src.length ? rebuild(v.op, v.src.map(subst), v.arg, v.shape) : v; sub.set(v.id, o); } return o; };
  // per term: two reads, one of (row, k) only, the other of (col, k) only
  type Read = { at: UOp; ids: number[] };
  const pairs: { term: UOp; a: Read; b: Read }[] = [];
  for (const term of terms) {
    // a term is a graph: a value it reads twice is walked once
    const reads = new Map<string, Read>(), walked = new Map<number, boolean>();
    const walk = (v: UOp): boolean => {
      let ok = walked.get(v.id);
      if (ok !== undefined) return ok;
      if (v.op !== "LOAD") { ok = VALUE.has(v.op) && v.src.every(walk); walked.set(v.id, ok); return ok; }
      walked.set(v.id, true);
      const slot = (v.arg as { slot: number }).slot, at = load(slot, subst(v.src[0]!)), key = `${slot}:${idxKey(at)}`, seen = reads.get(key);
      if (seen) seen.ids.push(v.id); else reads.set(key, { at, ids: [v.id] });
      return true;
    };
    if (!walk(term) || reads.size !== 2) return null;
    const [x, y] = [...reads.values()] as [Read, Read], of = (r: Read, not: UOp) => !rangesIn(r.at).has(not);
    if (of(x, col) && of(y, row)) pairs.push({ term, a: x, b: y });
    else if (of(y, col) && of(x, row)) pairs.push({ term, a: y, b: x });
    else return null;
  }
  const steps = Math.ceil(K / T), SP = Math.ceil(steps / G), MN = M * N;
  // register-blocked micro-tiles: each thread owns an RT×RT block of outputs — RT² FMAs
  // per pair of shared reads, RT² accumulators of instruction-level parallelism
  const RT = 2, L = T / RT;                                                    // L lanes per axis
  const slabDecls = pairs.map((_, j) => `var<workgroup> As${j}: array<f32, ${T * T}>;\nvar<workgroup> Bs${j}: array<f32, ${T * T}>;`).join("\n");
  const stageCells: string[] = [], accDecls: string[] = [], accUpd: string[] = [], ctr = { n: 0 };
  // one number of a slab: a read, or 0 past its end; an index that reads a table itself takes lets of its own
  const staged = (cell: string, at: UOp, inside: string, ...names: [UOp, string][]): string => {
    const c = nest(WGSL, new Map(names.map(([r, s]) => [r.id, s])), ctr);
    planUses(at, c);
    const e = `${cell} = select(0.0, ${render(at, c)}, ${inside});`, lets = c.scopes[0]!;
    return lets.length ? `    {\n${lets.join("\n")}\n    ${e}\n    }` : `    ${e}`;
  };
  for (let i = 0; i < RT; i++) for (let jj = 0; jj < RT; jj++) {
    const r = `(l.y * ${RT}u + ${i}u)`, cc = `(l.x * ${RT}u + ${jj}u)`;
    pairs.forEach(({ a, b }, j) => {
      stageCells.push(staged(`As${j}[${r} * ${T}u + ${cc}]`, a.at, `(rowB + ${r}) < ${M}u && (t * ${T}u + ${cc}) < ${K}u`, [row, `(rowB + ${r})`], [k, `(t * ${T}u + ${cc})`]));
      stageCells.push(staged(`Bs${j}[${r} * ${T}u + ${cc}]`, b.at, `(t * ${T}u + ${r}) < ${K}u && (colB + ${cc}) < ${N}u`, [col, `(colB + ${cc})`], [k, `(t * ${T}u + ${r})`]));
    });
    // each output adds every term, its reads bound to the slabs
    const c = nest(WGSL, new Map(), ctr);
    pairs.forEach(({ term, a, b }, j) => {
      for (const id of a.ids) c.bound.set(id, `As${j}[${r} * ${T}u + kk]`);
      for (const id of b.ids) c.bound.set(id, `Bs${j}[kk * ${T}u + ${cc}]`);
      planUses(term, c);
    });
    const e = pairs.map(({ term }) => render(term, c)).join(" + ");
    accDecls.push(`var acc${i}${jj} = 0.0;`);
    accUpd.push(...c.scopes[0]!, `      acc${i}${jj} = acc${i}${jj} + ${e};`);
  }
  // a term need not vanish on the zeros staged past K, so the last step stops at K; a grid
  // past 65,535 workgroups on one axis folds into two, as printFused's does
  const kEnd = K % T ? `min(${T}u, ${K}u - t * ${T}u)` : `${T}u`, GX = Math.min(tiles, 32768), GY = Math.ceil(tiles / GX);
  const program = (t0: string, t1: string, outIdx: (r: string, c: string, acc: string) => string) => {
    const writes: string[] = [];
    for (let i = 0; i < RT; i++) for (let jj = 0; jj < RT; jj++)
      writes.push(`  if ((rowB + l.y * ${RT}u + ${i}u) < ${M}u && (colB + l.x * ${RT}u + ${jj}u) < ${N}u) { ${outIdx(`(rowB + l.y * ${RT}u + ${i}u)`, `(colB + l.x * ${RT}u + ${jj}u)`, `acc${i}${jj}`)} }`);
    return `${binds(nIn)}
${slabDecls}
@compute @workgroup_size(${L}, ${L})
fn main(@builtin(local_invocation_id) l: vec3<u32>, @builtin(workgroup_id) w: vec3<u32>) {
  let tile = w.y * ${GX}u + w.x;${GX * GY > tiles ? ` if (tile >= ${tiles}u) { return; }` : ""}
  let rowB = (tile / ${NT}u) * ${T}u; let colB = (tile % ${NT}u) * ${T}u;
  ${accDecls.join(" ")}
  for (var t = ${t0}; t < ${t1}; t = t + 1u) {
${stageCells.join("\n")}
    workgroupBarrier();
    for (var kk = 0u; kk < ${kEnd}; kk = kk + 1u) {
${accUpd.join("\n")}
    }
    workgroupBarrier();
  }
${writes.join("\n")}
}`;
  };
  if (G === 1) return { wgsl: program("0u", `${steps}u`, (r, c, a) => `o[${r} * ${N}u + ${c}] = ${a};`), dispatch: [GX, GY] };
  return {
    wgsl: program(`w.z * ${SP}u`, `min(${steps}u, (w.z + 1u) * ${SP}u)`, (r, c, a) => `o[w.z * ${MN}u + ${r} * ${N}u + ${c}] = ${a};`),
    dispatch: [GX, GY, G],
    pShape: [G, M, N],
    ...combine("ADD", G, MN),
  };
}

// ── a reduction across a workgroup: the value is ONE reduction, `for gid in [N]: o[gid] =
// ⊕_k body(gid,k)`. On one thread per output it is a long SERIAL dependent accumulation:
// latency-bound, with only N threads to hide memory latency behind (10× off bandwidth). A
// whole WORKGROUP per output instead: its threads split the K-loop and tree-reduce in shared
// memory. Where N workgroups leave the machine idle, G per output split K between them, as
// a split-K tile does. It matches the NEST, not a name — matvec, rmsNorm's variance, a
// picture's range, a loss's sum all take it.
const COOP_WG = 128;
function coopReduce(u: UOp, nIn: number): Printed | null {
  const { chain, inner, op } = accChain(u.src[1]!);                           // one reduce IS the whole value (no epilogue)
  const K = chain.reduce((p, r) => p * extent(r), 1), N = Math.max(numel(u.shape), 1), WG = COOP_WG;
  if (!chain.length || K < WG * COST.groupSteps || op === "ARGMAX") return null;   // too little K to split — the plain nest is fine; a winner runs in one thread
  const body = toposort(inner);
  if (body.some((v) => v.op === "ACC")) return null; // reduces below non-ACC ops: the plain printer's job
  // A loop variable's distance: how far one step of it moves the reads of the largest input,
  // the reads that move the most memory – the index with it at 1 less the index with it at
  // 0, every other variable at 0; the least over those reads.
  const loads = body.filter((v) => v.op === "LOAD"), size = (v: UOp) => numel(kInputs(u)[(v.arg as { slot: number }).slot]!.shape);
  const vars = [u.src[0]!, ...chain], most = Math.max(0, ...loads.map(size)), reads = loads.filter((v) => size(v) === most).map((v) => v.src[0]!);
  const at = (one: UOp | null, ix: UOp): number | null => {
    const memo = new Map(vars.map((r): [number, UOp] => [r.id, iconst(r === one ? 1 : 0)]));
    const go = (v: UOp): UOp => { let o = memo.get(v.id); if (!o) { o = v.src.length ? rebuild(v.op, v.src.map(go), v.arg, v.shape) : v; memo.set(v.id, o); } return o; };
    const e = go(ix); return e.op === "ICONST" ? (e.arg as number) : null;
  };
  const distance = new Map(vars.map((r) => [r, Math.min(...reads.map((ix) => { const a = at(r, ix), b = at(null, ix); return a === null || b === null || a === b ? Infinity : Math.abs(a - b); }))]));
  // k's fastest digit is the variable that moves the reads least, so the workgroup's threads
  // read side by side. Where the outputs are side by side instead, and many, the plain nest's
  // threads read side by side: it is theirs.
  const digits = [...chain].sort((p, q) => distance.get(q)! - distance.get(p)! || 0);
  if (N >= COST.coopFew && distance.get(u.src[0]!)! < distance.get(digits.at(-1)!)!) return null;
  const names = new Map<number, string>([[u.src[0]!.id, "gid"]]);
  let stride = K;
  for (const r of digits) { stride /= extent(r); names.set(r.id, chain.length === 1 ? "k" : `(((k) / ${stride}u) % ${extent(r)}u)`); }
  // CSE lets are load-bearing here: a flattened nested reduce reads through mixed-radix
  // index expressions that would otherwise duplicate combinatorially
  const c = nest(WGSL, names);
  planUses(inner, c);
  const expr = render(inner, c), pre = c.scopes[0]!.join("\n      "), { start, step } = REDUCE[op]!;
  const G = kGroups(N, Math.ceil(K / WG)), GX = Math.min(N, 32768);           // 2-D workgroup grid fold width; workgroup z takes every G-th stretch of K
  const wgsl = `${binds(nIn)}
var<workgroup> part: array<f32, ${WG}>;
@compute @workgroup_size(${WG})
fn main(@builtin(workgroup_id) wid: vec3<u32>, @builtin(local_invocation_id) lid: vec3<u32>) {
  let gid = wid.y * ${GX}u + wid.x; var acc = ${start};
  if (gid < ${N}u) {
    for (var k = ${G > 1 ? `wid.z * ${WG}u + lid.x` : "lid.x"}; k < ${K}u; k = k + ${G * WG}u) {
      ${pre}
      acc = ${step("acc", expr)};
    }
  }
  part[lid.x] = acc;
  workgroupBarrier();
  for (var s = ${WG >> 1}u; s > 0u; s = s >> 1u) { if (lid.x < s) { part[lid.x] = ${step("part[lid.x]", "part[lid.x + s]")}; } workgroupBarrier(); }
  if (lid.x == 0u && gid < ${N}u) { o[${G > 1 ? `wid.z * ${N}u + gid` : "gid"}] = part[0]; }
}`, dispatch = [GX, Math.ceil(N / GX)];
  return G > 1 ? { wgsl, dispatch: [...dispatch, G], pShape: [G, N], ...combine(op, G, N) } : { wgsl, dispatch };
}

const withHelpers = (wgsl: string): string =>
  `${wgsl.includes("ordered(") ? WGSL_ORDERED + "\n" : ""}${wgsl.includes("hashUniform(") ? WGSL_HASH_UNIFORM + "\n" : ""}${/\b(nanf|inff|negzf|maxf)\(/.test(wgsl) ? WGSL_SPECIALS + "\n" : ""}${wgsl}`;

// codegen: each FUSED becomes a KERNEL (src = its inputs' kernels; wgsl + dispatch in arg), inputs first
export function lowerMany(roots: UOp[]): UOp[] {
  const plan = optimizeMany(roots), done = new Map<number, UOp>();
  for (const u of toposort(plan, (u) => (u.op === "FUSED" ? kInputs(u) : []))) done.set(u.id, u.op === "FUSED" ? lower(u, kInputs(u).map((x) => done.get(x.id)!)) : u);
  return plan.map((r) => done.get(r.id)!);
}
// A loop's step, each root the next value of the leaf state[j], lowered to take `turns`
// turns in one run – or null, when some root is not one kernel over leaves that reads, of
// the state, only its own cell where it writes: then a turn is a run. The cell is one
// number where that will do, else the numbers along the state's last axis.
export function lowerTurns(roots: UOp[], state: readonly UOp[], turns: number): UOp[] | null {
  const plan = optimizeMany(roots), names = state.map(bufName), cells: { slot: number; K: number }[] = [];
  const own = plan.every((r, j) => {
    if (r.op !== "FUSED" || plan.indexOf(r) !== j || !sameShape(r.shape, state[j]!.shape)) return false;
    const ins = kInputs(r), read = ins.flatMap((x, i) => (x.op === "BUFFER" && names.includes(bufName(x)) ? [i] : []));
    if (ins.some((x) => x.op !== "BUFFER" && x.op !== "CONSTANT") || read.length !== 1 || bufName(ins[read[0]!]!) !== names[j]) return false;
    const K = [1, r.shape.at(-1) ?? 1].find((K) => cellSteps(r, read[0]!, K));
    if (K) cells.push({ slot: read[0]!, K });
    return !!K;
  });
  return own ? plan.map((r, j) => lower(r, [...kInputs(r)], { ...cells[j]!, turns })) : null;
}
function lower(u: UOp, ins: UOp[], turning?: { slot: number; K: number; turns: number }): UOp {
  if (ins.length + 1 > MAX_BINDINGS) throw new Error(`gpu: kernel needs ${ins.length + 1} bindings — over the ${MAX_BINDINGS} storage buffers per stage (shape [${u.shape}])`);
  // `work` counts the loop steps a kernel runs, for the profile's FLOP rate; `words` are
  // its parameters, declared after its output
  const kernel = (src: readonly UOp[], wgsl: string, dispatch: number[], shape: readonly number[], work: number, words: number[] = []): UOp => {
    if (dispatch.some((d) => d > MAX_GROUPS)) throw new Error(`gpu: dispatch [${dispatch}] is over ${MAX_GROUPS} workgroups on an axis (shape [${u.shape}])`);
    const declared = words.length ? `@group(0) @binding(${src.length + 1}) var<uniform> P: array<vec4<u32>, ${Math.ceil(words.length / 4)}>;\n` : "";
    return node("KERNEL", src, { wgsl: withHelpers(declared + wgsl), dispatch, work, params: words.length ? Uint32Array.from(words) : undefined, turnWord: k.turnWord }, shape, u.site);
  };
  // each schedule prints with its own parameters: one that declines keeps none
  let words: number[] = [];
  const printed = (print: () => Printed | null): Printed | null => {
    params = [];
    try { const k = print(); words = params; return k; } finally { params = null; }
  };
  const k = turning ? printed(() => printTurns(u, ins.length, turning.slot, turning.turns, turning.K))!
    : printed(() => tileNest(u, ins.length)) ?? printed(() => coopReduce(u, ins.length)) ?? printed(() => printFused(u, ins.length))!, work = numel(u.shape) * accCost(u.src[1]!);
  // a split: the partials' kernel, then the kernel combining them
  return k.wgsl2 ? kernel([kernel(ins, k.wgsl, k.dispatch, k.pShape!, work, words)], k.wgsl2, k.dispatch2!, u.shape, numel(k.pShape!)) : kernel(ins, k.wgsl, k.dispatch, u.shape, work, words);
}

// ── the synchronous read: WebGPU has none, so a buffer is copied into the texture of a
// WebGPU canvas, whose frame is taken, drawn onto a 2-D canvas and read with getImageData
// (TF.js's trick, which jax-js uses too) — once as opaque RGB, once premultiplied for alpha.
// The frame is taken, not drawn from the canvas: Safari draws a canvas as it was at the
// first draw of a task, so a later read of that task would get the first one's numbers.
// Slow: it holds the thread it runs on, which is the worker's, never the page's. Each canvas
// is SIDE × SIDE pixels.
const SIDE = 256;
function syncReader(dev: GPUDevice): (buffer: GPUBuffer, bytes: number) => Uint8Array {
  let canvases: { canvas: OffscreenCanvas; context: GPUCanvasContext; alpha: "opaque" | "premultiplied" }[] | null = null, host: OffscreenCanvasRenderingContext2D;
  return (buffer, bytes) => {
    canvases ??= (["opaque", "premultiplied"] as const).map((alpha) => {
      const canvas = new OffscreenCanvas(SIDE, SIDE), context = canvas.getContext("webgpu") as GPUCanvasContext;
      context.configure({ device: dev, format: "bgra8unorm", usage: GPUTextureUsage.COPY_DST, alphaMode: alpha });
      return { canvas, context, alpha };
    });
    host ??= new OffscreenCanvas(SIDE, SIDE).getContext("2d", { willReadFrequently: true })!;
    const pixels = Math.ceil(bytes / 4), out = new Uint8Array(pixels * 4);
    // whole canvases, then whole rows, then the last partial row: a copy reads full rows only
    const pieces: [number, number, number][] = [];                               // [first pixel, width, rows]
    let at = 0;
    for (; pixels - at >= SIDE * SIDE; at += SIDE * SIDE) pieces.push([at, SIDE, SIDE]);
    const rows = Math.floor((pixels - at) / SIDE);
    if (rows) { pieces.push([at, SIDE, rows]); at += rows * SIDE; }
    if (pixels > at) pieces.push([at, pixels - at, 1]);
    for (const { canvas, context, alpha } of canvases) {
      for (const [first, width, rows] of pieces) {
        const enc = dev.createCommandEncoder();
        enc.copyBufferToTexture({ buffer, offset: first * 4, bytesPerRow: SIDE * 4 }, { texture: context.getCurrentTexture() }, { width, height: rows });
        dev.queue.submit([enc.finish()]);
        host.clearRect(0, 0, width, rows);
        const frame = canvas.transferToImageBitmap();
        host.drawImage(frame, 0, 0);
        frame.close();
        const px = host.getImageData(0, 0, width, rows).data;
        for (let k = 0; k < width * rows * 4; k += 4) {
          const o = first * 4 + k;
          if (alpha === "premultiplied") out[o + 3] = px[k + 3]!;
          else { out[o] = px[k + 2]!; out[o + 1] = px[k + 1]!; out[o + 2] = px[k]!; }
        }
      }
    }
    return out.subarray(0, bytes);
  };
}

// ── the executor: plans, buffers, bind groups, dispatches in chunked submits ──────────
export interface Profiled { label: string; ms: number; start: number; wgsl: string; bytes: number; work: number; site?: Site }
const USAGE = () => GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_SRC | GPUBufferUsage.COPY_DST;
export class GPU {
  readonly name = "gpu";
  #dev: GPUDevice;
  #timestamps: boolean;                                                        // the device can time passes (profiling)
  constructor(dev: GPUDevice, timestamps: boolean) { this.#dev = dev; this.#timestamps = timestamps; }
  static async create(): Promise<GPU | null> {
    const adapter = await (globalThis.navigator as { gpu?: { requestAdapter(): Promise<GPUAdapter | null> } })?.gpu?.requestAdapter();
    if (!adapter) return null;
    const ts = adapter.features.has("timestamp-query");
    // the defaults fail silently (a buffer over the limit reads back as zeros) — ask for the adapter's maxima
    const limits = ["maxBufferSize", "maxStorageBufferBindingSize", "maxStorageBuffersPerShaderStage", "maxComputeInvocationsPerWorkgroup",
      "maxComputeWorkgroupSizeX", "maxComputeWorkgroupSizeY", "maxComputeWorkgroupStorageSize"] as const;
    const dev = await adapter.requestDevice({ requiredFeatures: (ts ? ["timestamp-query"] : []) as GPUFeatureName[], requiredLimits: Object.fromEntries(limits.map((k) => [k, adapter.limits[k]])) });
    return new GPU(dev, ts);
  }
  get device(): GPUDevice { return this.#dev; }
  #bytes = (u: UOp): number => Math.max(numel(u.shape), 1) * 4;

  // A kernel is bound with every buffer it declares – its inputs, its output, its parameters
  // – read or not, and its layout says so. A layout WebGPU derives from the shader leaves out
  // an input the kernel never reads, as a gather's index is where every row of the table is
  // one row: the bind group that names it fails, and its submit with it.
  #layout = (k: UOp): GPUPipelineLayout => {
    const n = k.src.length, entry = (binding: number, type: GPUBufferBindingType): GPUBindGroupLayoutEntry => ({ binding, visibility: GPUShaderStage.COMPUTE, buffer: { type } });
    const entries = [...k.src.map((_, i) => entry(i, "read-only-storage")), entry(n, "storage"), ...((k.arg as { params?: Uint32Array }).params ? [entry(n + 1, "uniform")] : [])];
    return this.#dev.createPipelineLayout({ bindGroupLayouts: [this.#dev.createBindGroupLayout({ entries })] });
  };
  // A plan is its kernels in waves (a wave reads only earlier waves, so it runs as one pass)
  // and its leaves. A pipeline lives while some plan runs its text.
  #pipes = new Map<string, { pipe: GPUComputePipeline; plans: number }>();
  #plan = planner((roots, slots, way) => {
    // a loop's turns, `way` their count and the slots of its state: a step that takes its
    // turns in the thread runs COST.perThread of them a run, and what is left in the last
    const [n = 0, ...at] = way ? way.split(" ").map(Number) : [], per = Math.min(n, COST.perThread);
    const inThread = n > 1 && at.every((i) => i >= 0) ? lowerTurns(roots, at.map((i) => slots[i]!), per) : null;
    const runs = inThread ? Math.ceil(n / per) : 0, last = n - per * (runs - 1), lastSlots = new Map<number, { offset: number; size: number }>();
    const lowered = inThread ?? lowerMany(roots), waves: UOp[][] = [], wave = new Map<number, number>(), leaves: UOp[] = [];
    checkMemory(lowered, "KERNEL");
    for (const u of toposort(lowered)) {
      if (u.op === "BUFFER" || u.op === "CONSTANT") { leaves.push(u); continue; }
      if (u.op !== "KERNEL") throw new Error(`gpu: ${u.op} at the kernel boundary`);
      const w = Math.max(0, ...u.src.map((x) => (wave.get(x.id) ?? -1) + 1));
      wave.set(u.id, w);
      (waves[w] ??= []).push(u);
    }
    const byCode = new Map(waves.flat().map((k) => [(k.arg as { wgsl: string }).wgsl, k] as const)), codes = [...byCode.keys()];
    for (const [code, k] of byCode) {
      const p = this.#pipes.get(code);
      if (p) p.plans++;
      else this.#pipes.set(code, { pipe: this.#dev.createComputePipeline({ layout: this.#layout(k), compute: { module: this.#dev.createShaderModule({ code }), entryPoint: "main" } }), plans: 1 });
    }
    // the kernels' parameters, each in a slot of one uniform buffer, written once: a plan's
    // numbers are part of its structure. A slot starts on 256 bytes, the alignment every
    // device allows
    const kslots = new Map<number, { offset: number; size: number }>(), align = 256;
    let end = 0;
    const room = (words: Uint32Array) => { const slot = { offset: end, size: Math.ceil(words.length / 4) * 16 }; end += Math.ceil(words.length * 4 / align) * align; return slot; };
    for (const k of waves.flat()) {
      const a = k.arg as { params?: Uint32Array; turnWord?: number };
      if (a.params) kslots.set(k.id, room(a.params));
      if (a.params && a.turnWord !== undefined && last !== per) lastSlots.set(k.id, room(a.params));
    }
    let uniform: GPUBuffer | null = null;
    if (end) {
      const all = new Uint32Array(end / 4);
      for (const k of waves.flat()) {
        const a = k.arg as { params: Uint32Array; turnWord?: number }, s = kslots.get(k.id), l = lastSlots.get(k.id);
        if (s) all.set(a.params, s.offset / 4);
        if (l) { all.set(a.params, l.offset / 4); all[l.offset / 4 + a.turnWord!] = last; }
      }
      uniform = this.#dev.createBuffer({ size: end, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST });
      this.#dev.queue.writeBuffer(uniform, 0, all);
    }
    // the wave after which a kernel's result is read no more: its buffer is free then, for a
    // kernel of a later wave – a later pass – to write. A root's buffer is the caller's.
    const lastRead = new Map<number, number>(), returned = new Set(lowered.map((r) => r.id));
    waves.forEach((ks, w) => { for (const k of ks) for (const s of k.src) if (s.op === "KERNEL") lastRead.set(s.id, w); });
    const frees: number[][] = waves.map(() => []);
    for (const [id, w] of lastRead) if (!returned.has(id)) frees[w]!.push(id);
    return { lowered, waves, leaves, codes, uniform, slots: kslots, frees, runs, lastSlots };
  }, (plan) => { for (const code of plan.codes) if (--this.#pipes.get(code)!.plans === 0) this.#pipes.delete(code); plan.uniform?.destroy(); });

  // Buffers are recycled by size: a fresh buffer is zero-cleared by the browser before its
  // first use – a pass over memory every step for nothing – and queue order makes reusing
  // a buffer in a later submission safe. The pool holds one plan's worth at most: past
  // MEMORY_BUDGET it destroys the sizes released longest ago.
  #spare = new Map<number, GPUBuffer[]>();
  #pooled = 0;
  #take(bytes: number): GPUBuffer {
    const b = this.#spare.get(bytes)?.pop();
    if (b) this.#pooled -= bytes;
    return b ?? this.#dev.createBuffer({ size: bytes, usage: USAGE() });
  }
  release(b: GPUBuffer): void {
    const list = this.#spare.get(b.size) ?? [];
    this.#spare.delete(b.size);
    this.#spare.set(b.size, list);
    list.push(b);
    this.#pooled += b.size;
    for (const [size, l] of this.#spare) {
      while (this.#pooled > MEMORY_BUDGET && l.length) { l.pop()!.destroy(); this.#pooled -= size; }
      if (!l.length) this.#spare.delete(size);
      if (this.#pooled <= MEMORY_BUDGET) break;
    }
  }

  #reader: ((buffer: GPUBuffer, bytes: number) => Uint8Array) | null = null;
  readSync(b: GPUBuffer, n: number): Float32Array {
    const failed = this.#failed.get(b);
    if (failed) throw failed;
    this.#reader ??= syncReader(this.#dev);
    const bytes = this.#reader(b, Math.max(n, 1) * 4);
    return new Float32Array(bytes.buffer, bytes.byteOffset, Math.max(n, 1)).slice(0, n);
  }
  async readAsync(b: GPUBuffer, n: number): Promise<Float32Array> {
    const failed = await this.#validated.get(b);
    if (failed) throw failed;
    const size = Math.max(n, 1) * 4, staging = this.#dev.createBuffer({ size, usage: GPUBufferUsage.COPY_DST | GPUBufferUsage.MAP_READ }), enc = this.#dev.createCommandEncoder();
    enc.copyBufferToBuffer(b, 0, staging, 0, size);
    this.#dev.queue.submit([enc.finish()]);
    await staging.mapAsync(GPUMapMode.READ);
    const out = new Float32Array(staging.getMappedRange()).slice(0, n);
    staging.unmap(); staging.destroy();
    return out;
  }
  // Profiling: while `profile` collects, each kernel runs in a pass of its own between two
  // timestamps, labelled by its source line, shape and form – measured attribution of a
  // step's GPU time, with the bytes of the buffers each kernel binds and the loop steps it runs.
  // `start` is when a kernel began, in ms after its call's first did: kernels that read none
  // of each other's results run side by side. A plan's kernels carry the sites of the graph
  // that compiled it.
  profile: Profiled[] | null = null;
  #pending: Promise<void>[] = [];
  async profiled(): Promise<Profiled[]> { await Promise.all(this.#pending); this.#pending = []; const p = this.profile ?? []; this.profile = null; return p; }
  // Work in flight, one promise per computeSync until it is done. A display frame waits
  // behind whatever is queued ahead of it, so a loop that keeps submitting starves the
  // screen: it should wait for `drained(depth)` before its next step.
  #inflight = new Set<Promise<void>>();
  async drained(depth: number): Promise<void> { while (this.#inflight.size > depth) await Promise.race(this.#inflight); }
  #uploaded = new WeakMap<UOp, GPUBuffer>();
  #freeOnCollect = new FinalizationRegistry<GPUBuffer>((b) => b.destroy());
  // A validation error arrives after its call returns. It belongs to that call's results:
  // a read of one raises it, and a later plan that computes from one fails the same way.
  #validated = new WeakMap<GPUBuffer, Promise<Error | null>>();
  #failed = new WeakMap<GPUBuffer, Error>();

  // ── the live path: synchronous, results stay on the device ────────────────────────
  // computeSync runs the graph and returns one fresh buffer per root, which the caller owns
  // (free it with release). A BUFFER leaf binds the buffer `resolve` names; a CONSTANT is
  // uploaded once and kept as long as its node lives. With `turns` the graph is a loop's
  // step and runs n times in the one call: root j is the next value of the leaf names[j],
  // which each run after the first reads from the run before it. Two sets of results take
  // turns, and the call returns the last.
  computeSync(roots: UOp[], resolve: (name: string) => GPUBuffer | undefined, turns: { names: readonly string[]; n: number } = { names: [], n: 1 }): GPUBuffer[] {
    const { plan, bind } = this.#plan(roots, turns.names.length ? (leaves) => `${turns.n} ${turns.names.map((name) => leaves.findIndex((l) => l.op === "BUFFER" && bufName(l) === name)).join(" ")}` : undefined), dev = this.#dev;
    const runs = plan.runs || turns.n;
    dev.pushErrorScope("validation");
    // a result read no more waits in `free` for a later kernel of its size; the pool gets the
    // call's buffers back once its work is submitted
    const transient = new Set<GPUBuffer>(), free = new Map<number, GPUBuffer[]>(), sets: GPUBuffer[][] = [];
    let store = new Map<number, GPUBuffer>(), before: GPUBuffer[] | null = null;
    const bufOf = (u0: UOp): GPUBuffer => {
      const u = bind.get(u0.id) ?? u0;
      if (u.op === "BUFFER") return before?.[turns.names.indexOf(bufName(u))] ?? resolve(bufName(u)) ?? ((): never => { throw new Error(`gpu: unbound leaf '${bufName(u)}'`); })();
      if (u.op === "CONSTANT") {
        let b = this.#uploaded.get(u);
        if (!b) {
          b = dev.createBuffer({ size: this.#bytes(u), usage: USAGE() });
          dev.queue.writeBuffer(b, 0, u.arg as unknown as GPUAllowSharedBufferSource);
          this.#uploaded.set(u, b); this.#freeOnCollect.register(u, b);
        }
        return b;
      }
      let b = store.get(u.id);
      if (!b) { const bytes = this.#bytes(u); b = free.get(bytes)?.pop() ?? this.#take(bytes); store.set(u.id, b); transient.add(b); }
      return b;
    };
    for (const u of plan.leaves) bufOf(u);
    const kernels = plan.waves.flat();
    // an encoder is made when there is something to encode: Safari holds one left unfinished,
    // and loses the device at about a thousand of them in one task
    let enc: GPUCommandEncoder | null = null, dispatched = 0;
    const encoding = () => (enc ??= dev.createCommandEncoder());
    const flush = () => { if (enc) dev.queue.submit([enc.finish()]); enc = null; dispatched = 0; };
    // a query set times 2,048 passes at most: the first of a long loop's
    const timed = this.profile && this.#timestamps && kernels.length ? { qs: dev.createQuerySet({ type: "timestamp", count: Math.min(4096, 2 * kernels.length * runs) }), labels: [] as string[], kernels: [] as UOp[] } : null;
    let result: GPUBuffer[] = [];
    for (let run = 0; run < runs; run++) {
      // the roots' buffers outlive the call: every root has one of its own, and a root that is
      // a leaf (the graph simplified to its input), or a second root equal to the first, is
      // copied into it
      result = sets[run & 1] ??= plan.lowered.map((r) => this.#take(this.#bytes(r)));
      store = new Map();
      plan.lowered.forEach((r, j) => { if (r.op === "KERNEL" && !store.has(r.id)) store.set(r.id, result[j]!); });
      for (const [wave, ks] of plan.waves.entries()) {
        const tw = (j: number) => (timed && timed.labels.length + j < timed.qs.count / 2 ? { timestampWrites: { querySet: timed.qs, beginningOfPassWriteIndex: 2 * (timed.labels.length + j), endOfPassWriteIndex: 2 * (timed.labels.length + j) + 1 } } : undefined);
        let p = encoding().beginComputePass(tw(0));
        ks.forEach((u, j) => {
          if (timed && j) { p.end(); p = encoding().beginComputePass(tw(j)); }
          const a = u.arg as { wgsl: string; dispatch: number[] }, pipe = this.#pipes.get(a.wgsl)!.pipe;
          const entries: GPUBindGroupEntry[] = [...u.src, u].map((x, i) => ({ binding: i, resource: { buffer: bufOf(x) } }));
          const slot = (run === runs - 1 ? plan.lastSlots.get(u.id) : undefined) ?? plan.slots.get(u.id);
          if (slot) entries.push({ binding: u.src.length + 1, resource: { buffer: plan.uniform!, offset: slot.offset, size: slot.size } });
          p.setPipeline(pipe); p.setBindGroup(0, dev.createBindGroup({ layout: pipe.getBindGroupLayout(0), entries }));
          p.dispatchWorkgroups(a.dispatch[0]!, a.dispatch[1] ?? 1, a.dispatch[2] ?? 1); dispatched++;
        });
        p.end();
        for (const id of plan.frees[wave]!) { const b = store.get(id)!; store.delete(id); (free.get(b.size) ?? free.set(b.size, []).get(b.size)!).push(b); }
        if (timed) for (const u of ks) { if (timed.labels.length >= timed.qs.count / 2) break; const w = (u.arg as { wgsl: string }).wgsl; timed.kernels.push(u); timed.labels.push(`${u.site ? siteLabel(u.site) + " " : ""}[${u.shape}] ${w.includes("var<workgroup> As") ? "tile" : w.includes("var<workgroup> part") ? "coop" : "map"}/${u.src.length}in`); }
        if (dispatched >= SUBMIT_CHUNK) flush();
      }
      plan.lowered.forEach((r, j) => { if (store.get(r.id) !== result[j]) encoding().copyBufferToBuffer(bufOf(r), 0, result[j]!, 0, this.#bytes(r)); });
      before = turns.names.length ? result : null;
    }
    for (const set of sets) if (set !== result) for (const b of set) transient.add(b);
    if (timed) {
      const n = timed.labels.length, resolve = dev.createBuffer({ size: 16 * n, usage: GPUBufferUsage.QUERY_RESOLVE | GPUBufferUsage.COPY_SRC });
      const read = dev.createBuffer({ size: 16 * n, usage: GPUBufferUsage.COPY_DST | GPUBufferUsage.MAP_READ });
      encoding().resolveQuerySet(timed.qs, 0, 2 * n, resolve, 0); encoding().copyBufferToBuffer(resolve, 0, read, 0, 16 * n);
      const profile = this.profile!;
      this.#pending.push((async () => {
        await dev.queue.onSubmittedWorkDone(); await read.mapAsync(GPUMapMode.READ);
        const t = new BigUint64Array(read.getMappedRange().slice(0)); read.unmap();
        timed.labels.forEach((label, j) => {
          const u = timed.kernels[j]!, a = u.arg as { wgsl: string; work: number };
          profile.push({ label, ms: Number(t[2 * j + 1]! - t[2 * j]!) / 1e6, start: Number(t[2 * j]! - t[0]!) / 1e6, wgsl: a.wgsl, bytes: [...u.src, u].reduce((n, x) => n + this.#bytes(x), 0), work: a.work, site: u.site });
        });
        read.destroy(); resolve.destroy(); timed.qs.destroy();
      })());
    }
    flush();
    const done: Promise<void> = dev.queue.onSubmittedWorkDone().then(() => { this.#inflight.delete(done); });
    this.#inflight.add(done);
    // a pop rejects only when its device is gone (a reload, a GPU reset): nothing is left to
    // validate. An input that failed fails what is computed from it.
    const site = roots.find((r) => r.site)?.site;
    const own = dev.popErrorScope().then((e) => (e ? Object.assign(new Error(`gpu validation: ${e.message}${site ? ` (${siteLabel(site)})` : ""}`), { site }) : null), () => null);
    const inputs = plan.leaves.map((u) => this.#validated.get(bufOf(u))).filter((p) => p !== undefined);
    const validated = inputs.length ? Promise.all([own, ...inputs]).then((es) => es.find((e) => e) ?? null) : own;
    for (const b of result) { this.#validated.set(b, validated); this.#failed.delete(b); }
    // a buffer released and reused since belongs to its new call
    validated.then((e) => { if (e) for (const b of result) if (this.#validated.get(b) === validated) this.#failed.set(b, e); });
    for (const b of transient) this.release(b);
    return result;
  }
}
