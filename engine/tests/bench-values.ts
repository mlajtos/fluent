// every example and lesson computed on the GPU, as the page computes it – cell by cell in one
// scope, with the IDE's widgets – and each number it shows read and hashed bit for bit. Run it
// on two builds and compare the lines: a change to the engine that moves no number keeps them.
//   bun engine/tests/run.ts engine/tests/bench-values.ts | grep '^values'
import { evaluateCells, evaluateGeneration, createScope, Signal, type Value } from "../../language.ts";
import { startHost } from "../../host.ts";
import { blocksOf, sourcesOf } from "../../notebook.ts";
import { EXAMPLES } from "../../examples.ts";
import { init, Tensor } from "../tensor.ts";

// the tensors a value holds, in the order the page would draw them
const tensorsIn = (v: unknown, out: Tensor[], depth = 0): void => {
  while (v instanceof Signal) v = v.value;
  if (depth > 12 || v === null || typeof v !== "object") return;
  if (v instanceof Tensor) { out.push(v); return; }
  if (Array.isArray(v)) { for (const x of v) tensorsIn(x, out, depth + 1); return; }
  const o = v as { constructor?: { name?: string }; value?: unknown; slots?: Record<string, unknown>; children?: unknown[] };
  if (o.constructor?.name === "Numbers") tensorsIn(o.value, out, depth + 1);
  if (o.constructor?.name === "Widget") { for (const s of Object.values(o.slots ?? {})) tensorsIn(s, out, depth + 1); for (const c of o.children ?? []) tensorsIn(c, out, depth + 1); }
};

export default async function (): Promise<{ fails: number }> {
  await init();
  startHost(() => { });
  const only = new URLSearchParams(location.search).get("only");
  for (const [name, source] of Object.entries(EXAMPLES)) {
    if (only && name !== only) continue;
    const t0 = performance.now(), held: Tensor[] = [];
    let error = "";
    try {
      const cells = sourcesOf(blocksOf(source.trim())), scope = createScope();
      evaluateGeneration(() => { for (const v of evaluateCells(cells, scope)) tensorsIn(v, held); return null as unknown as Value; });
    } catch (e) { error = String((e as Error)?.message ?? e).slice(0, 60); }
    let h = 2166136261, n = 0;
    for (const t of held) {
      try {
        const values = await t.read();
        if (only) console.log(`dump ${t.shape} ${JSON.stringify([...values])}`);
        for (const b of new Uint32Array(values.buffer, values.byteOffset, values.length)) { h = Math.imul(h ^ b, 16777619) >>> 0; n++; }
      } catch { h = Math.imul(h ^ 0xdead, 16777619) >>> 0; }
    }
    console.log(`values ${name} ${h.toString(16)} ${held.length} tensors ${n} numbers ${Math.round(performance.now() - t0)} ms${error ? ` CRASH ${error}` : ""}`);
  }
  return { fails: 0 };
}
