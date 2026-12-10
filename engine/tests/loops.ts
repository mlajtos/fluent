// Loop gates: a loop runs its step's plan on leaves it owns and gives back each state once
// the next is computed, so on the device it holds about two states however many steps it
// runs – an inner loop too, inside each step of an outer one. Runs in headless Chrome:
//   bun engine/tests/run.ts engine/tests/loops.ts

import { init, engineGpu, loop, overFrame, tensor, scalar, add, subtract, multiply, maximum, minimum, less, min, max, where, take, reshape, arange, full, deviceBytes, type Tensor } from "../tensor.ts";
import { made } from "../ir.ts";

export default async function (): Promise<{ fails: number }> {
  let fails = 0;
  const check = (name: string, ok: boolean, detail = "") => { if (!ok) fails++; console.log(`  ${ok ? "✓" : "✗"} ${name}${detail ? "  " + detail : ""}`); };
  await init();
  console.log(`engine loop gates (${engineGpu() ? "gpu" : "cpu"})`);
  // a state of 0.5 MB: past what the host computes, so every step runs on the device
  const n = 1 << 17, state = n * 4, mb = (b: number) => `${(b / 2 ** 20).toFixed(1)} MB`;
  const held = (run: () => Float32Array | Promise<Float32Array>) => async () => { const live = deviceBytes().live, v = await run(); return { v, held: deviceBytes().peak - live }; };

  // 2000 steps: longer than a count loop unrolls
  const count = await held(() => loop([full([n], 0)], 2000, false, ([x]) => [add(x!, 1)])![0]!.read())();
  check("2000 steps hold two states", count.held <= 2.5 * state, `${mb(count.held)} for a ${mb(state)} state`);
  check("a count loop runs every step", count.v[n - 1] === 2000);

  // a count loop's steps after the first go to the device in one call, each on the states the
  // one before gave: two states that swap – the step's plan is a copy of each – and a third
  // that adds the first start, which the step closes over too; an odd count and an even one
  for (const steps of [1101, 1102]) {
    const a0 = full([n], 1), b0 = full([n], 2), queue = engineGpu()?.device.queue, submit = queue?.submit;
    let submits = 0;
    if (queue) queue.submit = function (...xs: Parameters<GPUQueue["submit"]>) { submits++; return submit!.apply(this, xs); };
    const [a, b, c] = loop([a0, b0, a0], steps, false, ([a, b, c]) => [multiply(b!, 1), multiply(a!, 1), add(c!, a0)])!;
    if (queue) queue.submit = submit!;
    const got = [(await a!.read())[n - 1], (await b!.read())[n - 1], (await c!.read())[n - 1]];
    check(`${steps} steps swap two states ${steps} times and add ${steps} times`, got.join() === [steps % 2 ? 2 : 1, steps % 2 ? 1 : 2, 1 + steps].join(), got.join());
    if (queue) check("their work is submitted in chunks, not step by step", submits < steps / 8, `${submits} submits`);
  }

  const until = await held(() => loop([full([n], 0)], 10000, true, ([x]) => { const y = add(x!, 1); return [y, min(less(199.5, y))]; })![0]!.read())();
  check("a loop until holds two states", until.held <= 2.5 * state, mb(until.held));
  check("it stops where its verdict holds", until.v[n - 1] === 200);

  // 50 outer steps, each of 3 inner ones
  const inner = (x: Tensor) => loop([multiply(x, 1)], 10000, true, ([y]) => { const z = add(y!, 1); return [z, min(less(add(x, 2.5), z))]; })![0]!;
  const nested = await held(() => loop([full([n], 0)], 10000, true, ([x]) => { const z = inner(x!); return [z, min(less(149.5, z))]; })![0]!.read())();
  check("an inner loop's states go back with each outer step", nested.held <= 4.5 * state, mb(nested.held));
  check("the inner loop runs in every outer step", nested.v[n - 1] === 150);

  // Two loops in one step of a third, the first read twice: by the second – which closes over
  // a value made of it, or starts from it – and by the step around them both. Whichever of the
  // two the step's graph reaches first, the first loop's result is the step's to give back.
  // `ease` goes halfway to `to` until it is there: x → about 2x + 3 a step, four steps to 45
  const ease = (to: Tensor, from: Tensor) => loop([from], 10000, true, ([t]) => { const z = add(multiply(t!, 0.5), multiply(to, 0.5)); return [z, min(less(subtract(to, z), 1e-3))]; })![0]!;
  const twice = (second: (x: Tensor, a: Tensor) => Tensor, sum: (a: Tensor, b: Tensor) => Tensor) => async () => {
    try {
      return (await loop([full([n], 0)], 100, true, ([x]) => { const a = ease(add(x!, 1), multiply(x!, 0)), z = sum(a, second(x!, a)); return [z, min(less(40, z))]; })![0]!.read())[n - 1]!;
    } catch (e) { return String(e); }
  };
  const near45 = (v: number | string) => typeof v === "number" && Math.abs(v - 45) < 0.1;
  for (const [how, second] of [["closes over a value made of", (x: Tensor, a: Tensor) => ease(add(a, 1), multiply(x, 0))], ["starts from", (x: Tensor, a: Tensor) => ease(add(x, 2), a)]] as const) {
    for (const [order, sum] of [["after", (a: Tensor, b: Tensor) => add(a, b)], ["before", (a: Tensor, b: Tensor) => add(b, a)]] as const) {
      const v = await twice(second, sum)();
      check(`a loop that ${how} another's result, read ${order} it by the step around both`, near45(v), String(v));
    }
  }
  // A value every run of an inner loop reads, made on the device in one of them: a number of
  // a long range, scaled – work past what the host computes. The outer step that ran the
  // loop gives the number's buffer back, and the next run makes it again. 150 steps of the
  // inner loop's one more
  const one = add(max(multiply(arange(0, n), 1)), 1 - (n - 1)), more = (x: Tensor) => loop([multiply(x, 1)], 10000, true, ([y]) => { const z = add(y!, one); return [z, min(less(add(x, 2.5), z))]; })![0]!;
  const again = await (async () => { try { return (await loop([full([n], 0)], 10000, true, ([x]) => { const z = more(x!); return [z, min(less(149.5, z))]; })![0]!.read())[n - 1]!; } catch (e) { return String(e); } })();
  check("a value an inner loop made on the device is made again by its next run", again === 150, String(again));

  // A loop on a cell over a frame: each pixel of a Mandelbrot runs until it escapes, a lane
  // each – a small frame on the host, a large one on the device – against the same steps in
  // f32 here. Its state is each lane's step count.
  const N = 30;
  const escape = (w: number, h: number) => {
    const re = Float32Array.from({ length: w * h }, (_, i) => -2.5 + (3.5 * (i % w)) / (w - 1)), im = Float32Array.from({ length: w * h }, (_, i) => -1.25 + (2.5 * Math.floor(i / w)) / (h - 1));
    const counts = overFrame([h, w], [tensor(re, { shape: [h, w] }), tensor(im, { shape: [h, w] })], ([cr, ci]) => {
      const z = scalar(0);
      return loop([z, z, z], 10000, true, ([x, y, k]) => {
        const nx = add(subtract(multiply(x!, x!), multiply(y!, y!)), cr!), ny = add(multiply(multiply(x!, 2), y!), ci!), nk = add(k!, 1);
        return [nx, ny, nk, maximum(less(4, add(multiply(nx, nx), multiply(ny, ny))), less(N - 0.5, nk))];
      })![2];
    })!;
    const f = Math.fround, want = Array.from(re, (cr, i) => {
      const ci = im[i]!;
      let x = 0, y = 0, k = 0;
      for (;;) { const nx = f(f(f(x * x) - f(y * y)) + cr), ny = f(f(f(x * 2) * y) + ci); x = nx; y = ny; k++; if (4 < f(f(x * x) + f(y * y)) || k > N - 0.5) return k; }
    });
    return { counts: counts as Tensor, want };
  };
  for (const [w, h, where] of [[12, 8, "host"], [256, 128, "device"]] as const) {
    const { counts, want } = escape(w, h), got = await counts.read(), off = want.filter((s, i) => got[i] !== s).length;
    const steps = want.reduce((a, b) => a + b, 0), masked = Math.max(...want) * want.length;
    check(`each lane stops at its own step, ${w} × ${h} on the ${where}`, where === "host" ? off === 0 : off <= want.length / 1000,
      `${off} of ${want.length} lanes off by float rounding; ${steps} lane-steps where every lane runs ${masked}`);
  }
  // A count loop over a state small enough for the host: its steps after the first are one
  // order of nodes, computed again on what the step before gave, and no graph is built for a
  // step. A row that decays and takes a share of a number, the number – half of itself and a
  // hundredth of the row's greatest – and a row that adds a value the step closes over: 400
  // steps end where stepping by hand ends, bit for bit
  const row = tensor([1, 2, 3, 4]), share = tensor([0.5, -0.25, 0.125, 1]);
  const small = ([r, s, c]: Tensor[]) => [add(multiply(r!, 0.9), multiply(share, s!)), add(multiply(s!, 0.5), multiply(max(r!), 0.01)), add(c!, share)];
  let hand = [row, scalar(1), row];
  for (let i = 0; i < 400; i++) hand = small(hand);
  const before = made(), turned = loop([row, scalar(1), row], 400, false, small)!, nodes = made() - before;
  const same = (await Promise.all(turned.map(async (t, j) => (await t.read()).join() === (await hand[j]!.read()).join()))).every(Boolean);
  check("400 small steps on the host end where stepping by hand ends", same, `${(await turned[0]!.read()).join(", ")}; ${(await turned[1]!.read()).join()}; ${(await turned[2]!.read()).join(", ")}`);
  check("and build no graph for a step", nodes < 400, `${nodes} nodes made`);
  // A step that makes each number of its state from that number alone takes its turns in the
  // thread, 64 a run, and a number the step gives back as it was is stepped no more. Each
  // place climbs by 1 to a height of its own, 0 to 99: 150 steps are three runs, the last of
  // 21 turns, and end at the heights; 70 steps end at 70 where the height is more
  {
    const heights = tensor(Float32Array.from({ length: n }, (_, i) => i % 100)), queue = engineGpu()?.device.queue, submit = queue?.submit;
    for (const steps of [150, 70]) {
      let submits = 0;
      if (queue) queue.submit = function (...xs: Parameters<GPUQueue["submit"]>) { submits++; return submit!.apply(this, xs); };
      const got = await loop([full([n], 0)], steps, false, ([x]) => [minimum(add(x!, 1), heights)])![0]!.read();
      if (queue) queue.submit = submit!;
      const off = Array.from(got).filter((v, i) => v !== Math.min(steps, i % 100)).length;
      check(`${steps} steps of a climb to a height a place end at the heights`, off === 0, `${off} places off`);
      if (queue) check("and go to the device as a run for 64 turns: the first step, the runs, the read", submits <= 3, `${submits} submits`);
    }
    // a step that never gives back what it got takes every turn: x → 0.9 x + a number a place, 100 steps
    const f = Math.fround, start = Float32Array.from({ length: n }, (_, i) => (i % 13) - 6), pull = Float32Array.from({ length: n }, (_, i) => (i % 7) * 0.25);
    const got = await loop([tensor(start)], 100, false, ([x]) => [add(multiply(x!, 0.9), tensor(pull))])![0]!.read();
    const want = Float32Array.from(start, (x0, i) => { let x = x0; for (let k = 0; k < 100; k++) x = f(f(x * f(0.9)) + pull[i]!); return x; });
    const worst = Array.from(got).reduce((m, v, i) => Math.max(m, Math.abs(v - want[i]!)), 0);
    check("100 steps of a map that never settles end where stepping by hand ends", worst < 1e-5, `worst ${worst.toExponential(1)}`);
    // a state of NaN is given back as NaN, and a place of it holds no thread
    const nan = await loop([full([n], NaN)], 150, false, ([x]) => [add(x!, 1)])![0]!.read();
    check("a state of NaN stays NaN", Number.isNaN(nan[0]) && Number.isNaN(nan[n - 1]));
    // on the host too: a small state that stops changing ends its loop
    const small = await loop([tensor([0, 0, 0, 0])], 100000, false, ([x]) => [minimum(add(x!, 1), tensor([3, 1, 4, 1]))])![0]!.read();
    check("a small state that settles ends its loop on the host", small.join() === "3,1,4,1", small.join());
  }
  // A step that makes each cell of its state from that cell alone takes its turns in the
  // thread too, a cell the numbers along the last axis. A cell is how far it has gone and
  // the least room it has seen: it goes on by 1 while that is more than 0, and the room is
  // a limit of its own, 0 to 199, less how far it has gone. Each number is made from the
  // other, so a thread carries both: 150 steps are three runs, a cell past its limit is
  // stepped no more, and all end where stepping by hand ends
  {
    const m = n / 2, limit = Float32Array.from({ length: m }, (_, i) => i % 200), limits = reshape(tensor(limit), [m, 1]), queue = engineGpu()?.device.queue, submit = queue?.submit;
    const step = ([s]: Tensor[]) => {
      const far = reshape(take(s!, 0, -1), [m, 1]), least = reshape(take(s!, 1, -1), [m, 1]);
      return [where(tensor([1, 0]), add(s!, less(0, least)), minimum(s!, subtract(limits, far)))];
    };
    const start = reshape(tensor(Float32Array.from({ length: n }, (_, i) => i % 2)), [m, 2]);
    for (const steps of [150, 70]) {
      let submits = 0;
      if (queue) queue.submit = function (...xs: Parameters<GPUQueue["submit"]>) { submits++; return submit!.apply(this, xs); };
      const got = await loop([start], steps, false, step)![0]!.read();
      if (queue) queue.submit = submit!;
      let off = 0;
      for (let i = 0; i < m; i++) {
        let far = 0, least = 1;
        for (let k = 0; k < steps; k++) [far, least] = [far + (least > 0 ? 1 : 0), Math.min(least, limit[i]! - far)];
        if (got[2 * i] !== far || got[2 * i + 1] !== least) off++;
      }
      check(`${steps} steps of cells of two numbers, each made from the other, end where stepping by hand ends`, off === 0, `${off} cells off`);
      if (queue) check("and go to the device as a run for 64 turns", submits <= 3, `${submits} submits`);
    }
    // a step that reads a neighbouring cell is no step of a cell: a turn is a run, and the numbers are right
    const rolled = ([s]: Tensor[]) => [add(take(s!, tensor(Float32Array.from({ length: m }, (_, i) => (i + 1) % m)), 0), 1)];
    const got = await loop([start], 3, false, rolled)![0]!.read();
    check("a step that reads the next cell is stepped a run a turn", got[0] === 3 && got[1] === 4 && got[n - 1] === 4, `${got[0]}, ${got[1]}, ${got[n - 1]}`);
  }
  return { fails };
}
