// a loop of small steps that each read their step number – the course's stochastic gradient
// descent, 1000 steps: the shaders it compiles, the plans it builds, its time on a cold
// page and again, and the path it walks, to compare its numbers from one build to another.
//   bun engine/tests/run.ts engine/tests/bench-loop.ts
import { CodeParse, evaluateSyntaxTreeNode, evaluateGeneration, createScope, Signal } from "../../language.ts";
import { init, engineGpu, type Tensor } from "../tensor.ts";

const SOURCE = `n: 150,
x: rand([n]) * 0.9 + 0.3,
y: 0.3 + 2.4*x + (randn([n]) * 0.25),
h: { θ, x | θ_0 + θ_1*x },
chybaNa: { θ, i | (h(θ, x_i) - y_i)^2 },
α: { k | 0.3 ÷ (1 + k÷25) },
krokCezJeden: { θ, rad |
  i: rad_0,
  k: rad_1,
  θ - α(k)*(∇{ t | chybaNa(t, i) })(θ)
},
ktorý: floor(rand([1000]) * n),
poradie: stack((ktorý, 0 ..< 1000), 1),
stack(ListScan(unstack(poradie), krokCezJeden, [-1, 0.5]))`;

export default async function (): Promise<{ fails: number }> {
  await init();
  const dev = engineGpu()!.device as GPUDevice & Record<string, unknown>;
  let shaders = 0;
  const compile = dev.createComputePipeline.bind(dev);
  dev.createComputePipeline = (d: GPUComputePipelineDescriptor) => { shaders++; return compile(d); };
  const run = async (): Promise<{ ms: number; path: Float32Array }> => {
    const t0 = performance.now();
    let v: unknown = evaluateGeneration(() => evaluateSyntaxTreeNode(CodeParse(SOURCE), createScope()));
    while (v instanceof Signal || (v as { constructor?: { name?: string } })?.constructor?.name === "Numbers") v = (v as { value: unknown }).value;
    if (v instanceof Error) throw v;
    const values = await (v as Tensor).read();
    return { ms: performance.now() - t0, path: values };
  };
  const cold = await run(), coldShaders = shaders;
  const warm = await run();
  const bits = (a: Float32Array) => [...new Uint32Array(a.buffer, a.byteOffset, a.length)];
  const hash = bits(cold.path).reduce((h, b) => (Math.imul(h ^ b, 16777619) >>> 0), 2166136261);
  console.log(`loop: cold ${cold.ms.toFixed(0)} ms, ${coldShaders} shaders; again ${warm.ms.toFixed(0)} ms, ${shaders - coldShaders} more`);
  console.log(`loop: θ after 1000 steps [${[...cold.path.slice(-2)].join(", ")}], path hash ${hash.toString(16)}`);
  // a number a Scrubber moves: the same program with twenty values of it, one after another,
  // values no run has had before – the system keeps compiled shaders across runs
  const before = shaders, s0 = performance.now(), salt = Math.random();
  for (let i = 0; i < 20; i++) {
    let v: unknown = evaluateGeneration(() => evaluateSyntaxTreeNode(CodeParse(`c: ${1.5 + i + salt}, x: rand([200000]), sin(x * c) + (c ÷ 3)`), createScope()));
    while (v instanceof Signal) v = v.value;
    await (v as Tensor).read();
  }
  console.log(`scrub: 20 values, ${((performance.now() - s0) / 20).toFixed(1)} ms each, ${shaders - before} shaders`);
  return { fails: bits(cold.path).every((b, i) => b === bits(warm.path)[i]) ? 0 : 1 };
}
