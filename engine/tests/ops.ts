// Gates for the ops beyond the 18 generators: the MATHS table, RANDOM, PAD, the product
// reduce, the sorting network and the batching pass — CPU == GPU, values == reference,
// ∇ == finite differences.
//   bun engine/tests/run.ts engine/tests/ops.ts

import { buffer, konst, add, mul, recip, math, MATHS, random, pad, slice, reshape, permute, reduceAxis, gather, scatterAdd, sum, windows, broadcastTo, toposort, type UOp, type Fold } from "../ir.ts";
import { optimize } from "../opt.ts";
import { batch } from "../batch.ts";
import { grad } from "../grad.ts";
import { CPU, type HostData } from "../cpu.ts";
import { realize } from "./realize.ts";
import { GPU } from "../gpu.ts";
import { bitonic, order } from "../tensor.ts";

export default async function (): Promise<{ fails: number }> {
  let fails = 0;
  const check = (name: string, ok: boolean, detail = "") => { if (!ok) fails++; console.log(`  ${ok ? "✓" : "✗"} ${name}${detail ? "  " + detail : ""}`); };
  const cpu = new CPU(), gpu = await GPU.create();
  console.log(`engine op gates (cpu${gpu ? " + gpu" : ""})`);
  const T = (d: Float32Array, sh: readonly number[]): HostData => ({ data: d, shape: sh });
  const maxDiff = (a: ArrayLike<number>, b: ArrayLike<number>) => { let m = 0; for (let i = 0; i < a.length; i++) { const x = a[i]!, y = b[i]!; if (x === y || (Number.isNaN(x) && Number.isNaN(y))) continue; if (Number.isNaN(x) || Number.isNaN(y) || !Number.isFinite(x) || !Number.isFinite(y)) return Infinity; m = Math.max(m, Math.abs(x - y) / (1 + Math.abs(y))); } return m; };
  const both = async (g: UOp, inputs: Map<string, HostData>) => {
    const a = (await realize(cpu, g, inputs)).data;
    const b = gpu ? (await realize(gpu, g, inputs)).data : a;
    return { a, b };
  };

  // ── 1. every MATHS row: CPU == Math.*, GPU == CPU ────────────────────────────────
  const domain: Record<string, [number, number]> = { acosh: [1.1, 4], asin: [-0.9, 0.9], acos: [-0.9, 0.9], atanh: [-0.9, 0.9], log1p: [-0.5, 3] };
  const n = 64, xs = buffer("x", [n]), ys = buffer("y", [n]);
  for (const [fn, m] of Object.entries(MATHS)) {
    const [lo, hi] = domain[fn] ?? [-3, 3];
    const xd = Float32Array.from({ length: n }, (_, i) => lo + ((hi - lo) * i) / (n - 1));
    const yd = Float32Array.from({ length: n }, (_, i) => [0, 1, 2, 3, 0.5, -1, -2, 2.5][i % 8]!);
    if (fn === "pow") for (let i = 0; i < n; i++) xd[i] = [-2, -1.5, 0, 0.5, 2, 3][i % 6]!;
    if (fn === "round") for (let i = 0; i < n; i++) xd[i] = [-2.5, -1.5, -0.5, 0.5, 1.5, 2.5, 0.4, -0.6][i % 8]!;
    // 0 × ∞ and ∞ × 0 are 0; a NaN cotangent stays NaN
    if (fn === "mul0") for (let i = 0; i < n; i += 4) { xd[i] = 0; yd[i] = [Infinity, -Infinity, NaN, 2][(i / 4) % 4]!; xd[i + 2] = [Infinity, -Infinity, NaN, -3][(i / 4) % 4]!; yd[i + 2] = 0; }
    const g = m.arity === 1 ? math(fn, xs) : math(fn, xs, ys);
    const { a, b } = await both(g, new Map([["x", T(xd, [n])], ["y", T(yd, [n])]]));
    const ref = Float32Array.from({ length: n }, (_, i) => (m.arity === 1 ? m.js(xd[i]!) : m.js(xd[i]!, yd[i]!)));
    const tol = fn === "expm1" || fn === "log1p" || fn === "cbrt" || fn === "pow" ? 2e-5 : 2e-6;
    check(`${fn}: cpu == Math, gpu == cpu`, maxDiff(a, ref) < 1e-6 && maxDiff(b, a) < tol, `cpu ${maxDiff(a, ref).toExponential(1)} gpu ${maxDiff(b, a).toExponential(1)}`);
  }

  // the far ends, where a GPU's own formula can overflow: a function of every real number
  // gives there what the CPU gives
  {
    const far = [44.5, 50, 88.8, 100, 1000, Infinity], fd = Float32Array.from([...far, ...far.map((x) => -x), 0, 1, 2, NaN]), k = fd.length, fx = buffer("x", [k]);
    for (const fn of ["sin", "cos", "tanh", "atan", "asinh", "floor", "ceil", "trunc", "abs", "round", "sign", "expm1", "cbrt"]) {
      const { a, b } = await both(math(fn, fx), new Map([["x", T(fd, [k])]]));
      const tol = fn === "sin" || fn === "cos" ? 1e-3 : 2e-5;
      check(`${fn} far from 0: gpu == cpu`, maxDiff(b, a) < tol, `gpu ${maxDiff(b, a).toExponential(1)}`);
    }
  }

  // ── 2. derivatives of the MATHS rows == finite differences ─────────────────────────
  {
    let worst = 0, worstName = "";
    for (const fn of ["sin", "cos", "tanh", "asin", "acos", "atan", "asinh", "acosh", "atanh", "abs", "expm1", "log1p", "cbrt", "pow"]) {
      const s = buffer("s", []);
      const at = fn === "acosh" ? 1.7 : fn === "pow" ? 1.3 : 0.37;
      const g = fn === "pow" ? math("pow", s, konst(2.5)) : math(fn, s);
      const d = (await realize(cpu, grad(g, s), new Map([["s", T(new Float32Array([at]), [])]]))).data[0]!;
      const h = 1e-3, m = MATHS[fn]!;
      const f = (x: number) => (fn === "pow" ? m.js(x, 2.5) : m.js(x));
      const fd = (f(at + h) - f(at - h)) / (2 * h), e = Math.abs(d - fd) / (1 + Math.abs(fd));
      if (e > worst) { worst = e; worstName = fn; }
    }
    check("∇ of every smooth MATHS row == finite-diff", worst < 1e-3, `worst ${worst.toExponential(1)} (${worstName})`);
  }

  // ── 3. RANDOM: CPU and GPU draw the same bits; uniform in [0, 1) ───────────────────
  {
    const r = random([4096], 1234);
    const { a, b } = await both(r, new Map());
    let mean = 0, lo = 1, hi = 0; for (const v of a) { mean += v / a.length; lo = Math.min(lo, v); hi = Math.max(hi, v); }
    check("random: cpu == gpu bit for bit", maxDiff(a, b) === 0);
    check("random: in [0, 1), mean ≈ ½", lo >= 0 && hi < 1 && Math.abs(mean - 0.5) < 0.02, `mean ${mean.toFixed(4)}`);
    const other = (await realize(cpu, random([4096], 1235), new Map())).data;
    check("random: another seed, another draw", maxDiff(a, other) > 0.1);
    const fusedMean = (await realize(cpu, mul(sum(random([4096], 1234)), konst(1 / 4096)), new Map())).data[0]!;
    check("random fuses into its reader (same draw)", Math.abs(fusedMean - mean) < 1e-5);
  }

  // ── 4. PAD: values, concat as pad + pad, slice ∘ pad = id, ∇ both ways ────────────
  {
    const x = buffer("x", [3, 4]), xd = Float32Array.from({ length: 12 }, (_, i) => i + 1);
    const inp = new Map([["x", T(xd, [3, 4])]]);
    const p = pad(x, 1, 2, 1);
    const { a, b } = await both(p, inp);
    const ref = new Float32Array(3 * 7);
    for (let i = 0; i < 3; i++) for (let j = 0; j < 4; j++) ref[i * 7 + j + 2] = xd[i * 4 + j]!;
    check("pad: values (cpu, gpu)", maxDiff(a, ref) === 0 && maxDiff(b, ref) === 0);
    const cat = add(pad(x, 0, 0, 2), pad(slice(x, 0, 1, 2), 0, 3, 0));   // concat(x, x[1:3]) along axis 0
    const c = await both(cat, inp);
    const cref = Float32Array.from([...xd, ...xd.slice(4, 12)]);
    check("concat = pad + pad, one kernel's worth (cpu, gpu)", maxDiff(c.a, cref) === 0 && maxDiff(c.b, cref) === 0);
    const back = await both(slice(pad(x, 1, 2, 1), 1, 2, 4), inp);
    check("slice ∘ pad = id", maxDiff(back.a, xd) === 0 && maxDiff(back.b, xd) === 0);
    const w = buffer("w", [3, 7]), wd = Float32Array.from({ length: 21 }, (_, i) => Math.sin(i));
    const gs = await both(grad(sum(mul(slice(x, 1, 1, 2), slice(w, 1, 3, 2))), x), new Map([["x", T(xd, [3, 4])], ["w", T(wd, [3, 7])]]));
    const gref = new Float32Array(12); for (let i = 0; i < 3; i++) for (let j = 0; j < 2; j++) gref[i * 4 + 1 + j] = wd[i * 7 + 3 + j]!;
    check("∇ slice = pad (no scatter)", maxDiff(gs.a, gref) < 1e-6 && maxDiff(gs.b, gref) < 1e-6);
    const gp = await both(grad(sum(mul(pad(x, 1, 2, 1), w)), x), new Map([["x", T(xd, [3, 4])], ["w", T(wd, [3, 7])]]));
    const pref = new Float32Array(12); for (let i = 0; i < 3; i++) for (let j = 0; j < 4; j++) pref[i * 4 + j] = wd[i * 7 + 2 + j]!;
    check("∇ pad = slice", maxDiff(gp.a, pref) < 1e-6 && maxDiff(gp.b, pref) < 1e-6);
  }

  // ── 5. product reduce and its ∇ ───────────────────────────────────────────────────
  {
    const x = buffer("x", [2, 3]), xd = Float32Array.from([1, 2, 3, -1, 0.5, 4]);
    const inp = new Map([["x", T(xd, [2, 3])]]);
    const pr = await both(reduceAxis(x, 1, false, "MUL"), inp);
    check("Π over an axis (cpu, gpu)", maxDiff(pr.a, [6, -2]) === 0 && maxDiff(pr.b, [6, -2]) === 0);
    const g = (await realize(cpu, grad(sum(reduceAxis(x, 1, false, "MUL")), x), inp)).data;
    check("∇Π = Π ÷ x", maxDiff(g, [6, 3, 2, 2, -4, -0.5]) < 1e-6);
    // a max starts below every number, and a NaN anywhere in a row wins
    const r = buffer("r", [4, 3]), rd = Float32Array.from([-Infinity, -Infinity, -Infinity, NaN, 1, 2, 1, NaN, 2, 1, 2, NaN]);
    const mx = await both(reduceAxis(r, 1, false, "MAX"), new Map([["r", T(rd, [4, 3])]])), want = [-Infinity, NaN, NaN, NaN];
    check("max over a row of −∞ is −∞, over a row with a NaN is NaN (cpu, gpu)", maxDiff(mx.a, want) === 0 && maxDiff(mx.b, want) === 0);
  }

  // ── 6. sorting on the device: the bitonic network == the host's stable, NaN-last order ─
  {
    const row = [3, -1, 4, 1, -5, 9, 1, NaN, 2, Infinity, -Infinity, 0, 1], xd = Float32Array.from([...row, ...row.map((v) => -v)]);
    const x = buffer("x", [2, 13]), inp = new Map([["x", T(xd, [2, 13])]]);
    for (const desc of [false, true]) {
      const s = await both(bitonic(x, 2, 13, desc), inp), ref = order(xd, 2, 13, desc);
      check(`bitonic argsort${desc ? ", descending" : ""} == host order (cpu, gpu)`, maxDiff(s.a, ref) === 0 && maxDiff(s.b, ref) === 0);
    }
    const v = buffer("v", [6]), vd = Float32Array.from([3, -1, 4, 1, -5, 9]), w = Float32Array.from([1, 2, 3, 4, 5, 6]);
    const sorted = reshape(gather(reshape(v, [6, 1]), reshape(bitonic(reshape(v, [1, 6]), 1, 6, false), [6])), [6]);
    const gw = await both(grad(sum(mul(sorted, buffer("w", [6]))), v), new Map([["v", T(vd, [6])], ["w", T(w, [6])]]));
    check("∇ through sort routes back to the original positions", maxDiff(gw.a, [4, 2, 5, 3, 1, 6]) === 0 && maxDiff(gw.b, [4, 2, 5, 3, 1, 6]) === 0);
  }

  // ── 7. WINDOW: conv as one reduction over a window view; ∇ to field and kernel ────
  {
    const X = buffer("X", [5, 6]), K = buffer("K", [3, 3]), Wt = buffer("Wt", [3, 4]);
    const conv = (x: UOp, k: UOp) => { const w = windows(x, [3, 3]); return reduceAxis(reduceAxis(mul(w, broadcastTo(reshape(k, [1, 1, 3, 3]), w.shape)), 3, false), 2, false); };
    const loss = (x: UOp, k: UOp) => sum(mul(conv(x, k), Wt));
    const xd = Float32Array.from({ length: 30 }, (_, i) => Math.sin(i * 0.7)), kd = Float32Array.from({ length: 9 }, (_, i) => Math.cos(i * 1.3)), wd = Float32Array.from({ length: 12 }, (_, i) => (i % 5) - 2);
    const at = (x: Float32Array, k: Float32Array) => new Map([["X", T(x, [5, 6])], ["K", T(k, [3, 3])], ["Wt", T(wd, [3, 4])]]);
    const direct = new Float32Array(12);
    for (let i = 0; i < 3; i++) for (let j = 0; j < 4; j++) { let a = 0; for (let p = 0; p < 3; p++) for (let q = 0; q < 3; q++) a += xd[(i + p) * 6 + j + q]! * kd[p * 3 + q]!; direct[i * 4 + j] = a; }
    const v = await both(conv(X, K), at(xd, kd));
    check("conv through WINDOW == direct sum (cpu, gpu)", maxDiff(v.a, direct) < 1e-5 && maxDiff(v.b, direct) < 1e-5);
    const fd = async (which: "x" | "k", n: number) => {
      const out = new Float32Array(n), h = 1e-3;
      for (let j = 0; j < n; j++) {
        const up = (which === "x" ? xd : kd).slice(), dn = up.slice(); up[j]! += h; dn[j]! -= h;
        const f = async (d: Float32Array) => (await realize(cpu, loss(X, K), which === "x" ? at(d, kd) : at(xd, d))).data[0]!;
        out[j] = ((await f(up)) - (await f(dn))) / (2 * h);
      }
      return out;
    };
    const gx = await both(grad(loss(X, K), X), at(xd, kd)), gk = await both(grad(loss(X, K), K), at(xd, kd));
    check("∇ conv w.r.t. the field == finite-diff (cpu, gpu)", maxDiff(gx.a, await fd("x", 30)) < 1e-2 && maxDiff(gx.b, gx.a) < 1e-5);
    check("∇ conv w.r.t. the kernel == finite-diff (cpu, gpu)", maxDiff(gk.a, await fd("k", 9)) < 1e-2 && maxDiff(gk.b, gk.a) < 1e-5);
  }

  // ── 8. batch: a cell's graph over a frame == the graph on each cell (cpu, gpu) ─────
  {
    const R = 5, n = 6, X = buffer("X", [R, n]), xd = Float32Array.from({ length: R * n }, (_, i) => Math.sin(i * 1.7) * 3);
    const inp = new Map([["X", T(xd, [R, n])]]), table = buffer("X", [R, n]);
    const cells: [string, (p: UOp) => UOp][] = [
      ["elementwise, reduce", (p) => mul(math("tanh", p), recip(add(reduceAxis(p, 0, true, "MAX"), konst(9))))],
      ["permute, reshape, broadcast", (p) => reshape(permute(broadcastTo(reshape(p, [2, 3, 1]), [2, 3, 2]), [2, 0, 1]), [12])],
      ["slice, pad, window", (p) => reduceAxis(windows(pad(slice(p, 0, 1, 4), 0, 2, 1), [3]), 1, false)],
      ["gather, the cell's own table", (p) => gather(reshape(p, [n, 1]), reshape(add(math("floor", mul(math("abs", p), konst(1.9))), konst(0)), [n]))],
      ["gather, a shared table", (p) => gather(reshape(slice(table, 1, 0, 1), [R]), math("floor", mul(add(p, konst(3)), konst(0.6))))],
      ["scatterAdd", (p) => scatterAdd(math("floor", mul(add(p, konst(3)), konst(0.5))), p, 4)],
      ["the bitonic network", (p) => bitonic(reshape(p, [1, n]), 1, n, false)],
    ];
    for (const [name, g] of cells) {
      const p = buffer("%cell", [n]), batched = batch([g(p)], new Map([[p, X]]), [R]).roots[0]!;
      const rows = await Promise.all(Array.from({ length: R }, async (_, r) => (await realize(cpu, g(reshape(slice(X, 0, r, 1), [n])), inp)).data));
      const ref = Float32Array.from(rows.flatMap((d) => [...d]));
      const { a, b } = await both(batched, inp);
      check(`batch: ${name} (cpu, gpu)`, maxDiff(a, ref) === 0 && maxDiff(b, ref) < 1e-6, `cpu ${maxDiff(a, ref).toExponential(1)} gpu ${maxDiff(b, ref).toExponential(1)}`);
    }
  }

  // ── a reduction over a join: its pieces reduced, bit for bit what the loop gives ──────
  {
    // tensor.ts::join – a sum of pads, in groups of eight
    const join = (xs: UOp[], ax: number): UOp => {
      if (xs.length > 8) return join(Array.from({ length: Math.ceil(xs.length / 8) }, (_, i) => join(xs.slice(8 * i, 8 * i + 8), ax)), ax);
      const total = xs.reduce((t, x) => t + x.shape[ax]!, 0);
      let off = 0;
      return xs.map((x) => { const q = pad(x, ax, off, total - off - x.shape[ax]!); off += x.shape[ax]!; return q; }).reduce(add);
    };
    const same = (a: ArrayLike<number>, b: ArrayLike<number>) => a.length === b.length && Array.from(a).every((x, i) => Object.is(x, b[i]));
    const f = Math.fround;
    // −0 + 0 is 0 on both backends: a join holds each piece's number + 0, and a sum starts at 0
    {
      const x = buffer("x", [4]), m = buffer("m", [2, 6]);
      const zeros = new Map([["x", T(Float32Array.from([-0, 0, 1, -2]), [4])], ["m", T(Float32Array.from([-0, -0, -0, -0, -0, -0, 1, 2, 3, 4, 5, 6]), [2, 6])]]);
      const l = await both(add(x, konst(0)), zeros), r = await both(add(konst(0), x), zeros), s = await both(reduceAxis(m, 1, false, "ADD"), zeros);
      check("−0 + 0 = 0 + −0 = 0 (cpu, gpu)", [l.a, l.b, r.a, r.b].every((d) => same(d, [0, 0, 1, -2])));
      check("a sum of −0s is 0 (cpu, gpu)", same(s.a, [0, 21]) && same(s.b, [0, 21]));
    }
    // the loop both backends run, over what a join holds: each piece's number + 0
    const loop = (op: Fold, xs: number[]) => xs.map((x) => f(x + 0)).reduce((t, x) => (op === "MAX" ? Math.max(t, x) : op === "MUL" ? f(t * x) : f(t + x)), op === "MAX" ? -Infinity : op === "MUL" ? 1 : 0);
    const loops = (g: UOp) => toposort([optimize(g)]).filter((u) => u.op === "ACC").length;
    const N = 11, R = 8;
    // a row of the table is one place in every piece: plain numbers, −0 alone, both zeros, a
    // NaN, −∞ alone, both infinities, a 0 among negatives, a sum whose order tells
    const table = (k: number): number[] => [
      Math.sin(k * 1.7) * 3, -0, k % 3 ? -0 : 0, k === 4 ? NaN : k - 5, -Infinity, k === 2 ? Infinity : k === 7 ? -Infinity : k,
      k === 6 ? 0 : -1 - k, [1e8, 1, -1e8, 1][k % 4]!,
    ];
    const inp = new Map(Array.from({ length: N }, (_, k) => [`p${k}`, T(Float32Array.from(table(k)), [R])] as const));
    const rowOf = (r: number) => Array.from({ length: N }, (_, k) => f(table(k)[r]!));
    for (const [axis, name] of [[1, "last axis"], [0, "first axis"]] as const) {
      const pieces = Array.from({ length: N }, (_, k) => reshape(buffer(`p${k}`, [R]), axis ? [R, 1] : [1, R])), J = join(pieces, axis);
      for (const op of ["MAX", "ADD", "MUL"] as const) {
        const g = reduceAxis(J, axis, false, op), { a, b } = await both(g, inp);
        const ref = Array.from({ length: R }, (_, r) => loop(op, rowOf(r)));
        check(`${op} over a stack of ${N}, ${name}: the loop's bits (cpu, gpu), no loop`, same(a, ref) && same(b, ref) && loops(g) === 0, `loops ${loops(g)}`);
      }
      // the winner: the first greatest, or the first NaN
      {
        const winner = (xs: number[]) => { let a = 0, m = -Infinity; xs.forEach((v, r) => { if (v > m || (v !== v && m === m)) { m = v; a = r; } }); return a; };
        const g = reduceAxis(J, axis, false, "ARGMAX"), { a, b } = await both(g, inp), ref = Array.from({ length: R }, (_, r) => winner(rowOf(r)));
        check(`ARGMAX over a stack of ${N}, ${name}: the loop's winner (cpu, gpu), no loop`, same(a, ref) && same(b, ref) && loops(g) === 0, `loops ${loops(g)}`);
      }
      // a minimum, as tensor.ts writes it
      const neg = (x: UOp) => mul(x, konst(-1)), g = neg(reduceAxis(neg(J), axis, false, "MAX")), { a, b } = await both(g, inp);
      const ref = Array.from({ length: R }, (_, r) => f(-rowOf(r).map((x) => f(-f(x + 0))).reduce((t, x) => Math.max(t, x), -Infinity)));
      check(`min over a stack of ${N}, ${name}: the loop's bits (cpu, gpu), no loop`, same(a, ref) && same(b, ref) && loops(g) === 0, `loops ${loops(g)}`);
    }
    const pieces = Array.from({ length: N }, (_, k) => reshape(buffer(`p${k}`, [R]), [R, 1])), J = join(pieces, 1);
    // one place of a join is its piece + 0; a stretch over several pieces is still read from the join
    {
      const one = await Promise.all(Array.from({ length: N }, async (_, k) => { const r = await both(slice(J, 1, k, 1), inp), ref = table(k).map((x) => f(f(x) + 0)); return same(r.a, ref) && same(r.b, ref); }));
      check("slice of a join = its piece + 0 (cpu, gpu)", one.every(Boolean));
      const { a, b } = await both(slice(J, 1, 2, 5), inp), ref = Array.from({ length: R }, (_, r) => rowOf(r).slice(2, 7).map((x) => f(x + 0))).flat();
      check("slice across pieces of a join (cpu, gpu)", same(a, ref) && same(b, ref));
    }
    // maps and broadcasts between the reduction and the join, and a pad along another axis
    {
      const w = buffer("w", [N]), col = buffer("col", [R, 1]), wd = Float32Array.from({ length: N }, (_, k) => [2, -1, 0.5, -3][k % 4]!), cd = Float32Array.from({ length: R }, (_, r) => r - 3);
      const more = new Map<string, HostData>([...inp, ["w", T(wd, [N])], ["col", T(cd, [R, 1])]]);
      const g = reduceAxis(add(mul(J, w), col), 1, false, "MAX"), { a, b } = await both(g, more);
      const ref = Array.from({ length: R }, (_, r) => rowOf(r).map((x, k) => f(f(f(x + 0) * wd[k]!) + cd[r]!)).reduce((t, x) => Math.max(t, x), -Infinity));
      check("MAX over a map of a join and two broadcasts: the loop's bits (cpu, gpu), no loop", same(a, ref) && same(b, ref) && loops(g) === 0, `loops ${loops(g)}`);
      // views that keep the joined axis whole: a reshape with one more axis, a permute, a slice of rows
      const rows = Array.from({ length: R }, (_, r) => loop("MAX", rowOf(r)));
      const views: [string, UOp, number[]][] = [
        ["reshaped", reduceAxis(reshape(J, [R, 1, N]), 2, false, "MAX"), rows],
        ["permuted", reduceAxis(permute(J, [1, 0]), 0, false, "MAX"), rows],
        ["of some rows", reduceAxis(slice(J, 0, 2, 4), 1, false, "MAX"), rows.slice(2, 6)],
      ];
      for (const [name, gv, vref] of views) {
        const v = await both(gv, inp);
        check(`MAX over a join ${name}: the loop's bits (cpu, gpu), no loop`, same(v.a, vref) && same(v.b, vref) && loops(gv) === 0, `loops ${loops(gv)}`);
      }
      const gp = reduceAxis(pad(J, 0, 1, 2), 1, false, "MAX"), p = await both(gp, inp);
      const pref = [0, ...Array.from({ length: R }, (_, r) => loop("MAX", rowOf(r))), 0, 0];
      check("MAX over a join padded along another axis (cpu, gpu), no loop", same(p.a, pref) && same(p.b, pref) && loops(gp) === 0, `loops ${loops(gp)}`);
    }
    // pieces longer than one: a maximum takes each piece's and joins them; a sum keeps its one
    // loop unless every piece after the first is one term
    {
      const x = buffer("x", [2, 3]), y = buffer("y", [2, 1]), z = buffer("z", [2, 4]), y2 = buffer("y2", [2, 1]);
      const xd = [1, NaN, -0, -Infinity, -3, -7], yd = [-0, -2], zd = [0.5, 2, -1, 0, -9, -Infinity, -8, -2.5], y2d = [1e8, -1e8];
      const data = new Map([["x", T(Float32Array.from(xd), [2, 3])], ["y", T(Float32Array.from(yd), [2, 1])], ["z", T(Float32Array.from(zd), [2, 4])], ["y2", T(Float32Array.from(y2d), [2, 1])]]);
      const rows = [[...xd.slice(0, 3), yd[0]!, ...zd.slice(0, 4)], [...xd.slice(3), yd[1]!, ...zd.slice(4)]];
      const wide = join([x, y, z], 1);
      const m = reduceAxis(wide, 1, false, "MAX"), mv = await both(m, data), mref = rows.map((r) => loop("MAX", r));
      check("MAX over pieces of 3, 1 and 4: the loop's bits (cpu, gpu), a loop a long piece", same(mv.a, mref) && same(mv.b, mref) && loops(m) === 2, `loops ${loops(m)}`);
      const winner = (xs: number[]) => { let a = 0, m = -Infinity; xs.forEach((v, r) => { if (v > m || (v !== v && m === m)) { m = v; a = r; } }); return a; };
      for (const [name, pieces, places] of [["3, 1 and 4", [x, y, z], rows], ["1, 4 and 3", [y, z, x], [[yd[0]!, ...zd.slice(0, 4), ...xd.slice(0, 3)], [yd[1]!, ...zd.slice(4), ...xd.slice(3)]]]] as const) {
        const w = reduceAxis(join([...pieces], 1), 1, false, "ARGMAX"), wv = await both(w, data), wref = places.map((r) => winner([...r]));
        check(`ARGMAX over pieces of ${name}: the loop's winner (cpu, gpu), a maximum and a winner a long piece`, same(wv.a, wref) && same(wv.b, wref) && loops(w) === 4, `loops ${loops(w)}, ${Array.from(wv.a)} for ${wref}`);
      }
      const s = reduceAxis(wide, 1, false, "ADD"), sv = await both(s, data), sref = rows.map((r) => loop("ADD", r));
      check("ADD over pieces of 3, 1 and 4 keeps its loop (cpu, gpu)", same(sv.a, sref) && same(sv.b, sref) && loops(s) === 1, `loops ${loops(s)}`);
      const v = buffer("v", [2, 5]), vd = [0.5, 2, -1, 0, 1e8, -Infinity, -8, -2.5, 3, -0];
      const tail = join([v, y, y2], 1), t = reduceAxis(tail, 1, false, "ADD"), tv = await both(t, new Map([...data, ["v", T(Float32Array.from(vd), [2, 5])]]));
      const tref = [[...vd.slice(0, 5), yd[0]!, y2d[0]!], [...vd.slice(5), yd[1]!, y2d[1]!]].map((r) => loop("ADD", r));
      check("ADD over pieces of 5, 1 and 1: the loop's bits (cpu, gpu), one loop of 5", same(tv.a, tref) && same(tv.b, tref) && loops(t) === 1, `loops ${loops(t)}`);
    }
  }

  return { fails };
}
