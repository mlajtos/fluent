// A kernel is bound with every input it lists, read or not. A gather from a table whose rows
// are all one row reads none of its index: the index algebra drops the row, and the index
// stays among the kernel's inputs. A layout WebGPU derives from the shader leaves it out, the
// bind group that names it fails validation, and the whole submit is dropped: the sums came
// back 0 on the GPU, where the CPU gave the numbers. Runs in Chrome:
//   bun engine/tests/run.ts engine/tests/unread.ts
import { CodeParse, evaluateSyntaxTreeNode, evaluateGeneration, createScope, Signal } from "../../language.ts";
import { init, type Tensor } from "../tensor.ts";

// each case's lines run in one scope, a line at a time, as a program's cells do
const CASES: string[][] = [
  ["picked: (fill([128, 4], 1) * [1, 2, 3, 4])_(0..<512 % 128), 0", "Σ((0..<131072 % 7 ⍴ [512, 4, 64]) * (picked ⍴ [512, 4, 1]))"],
  ["picked: (fill([128, 4], 1) * [1, 2, 3, 4])_(0..<512 % 128), 0", "Σ(fill([512, 4, 64], 1) * (picked ⍴ [512, 4, 1]))"],
  // what the dropped submit computed beside the sum, a value of an earlier line, stays wrong
  ["x: 0..<131072 % 7 ⍴ [512, 4, 64], picked: (fill([128, 4], 1) * [1, 2, 3, 4])_(0..<512 % 128), 0", "Σ(x * (picked ⍴ [512, 4, 1]))", "Σ(x)"],
];

const values = (lines: string[]): number[] => {
  const scope = createScope();
  const run = (source: string): Tensor => { const v = evaluateGeneration(() => evaluateSyntaxTreeNode(CodeParse(source), scope)); return (v instanceof Signal ? v.peek() : v) as Tensor; };
  const out: number[] = [];
  // read as the IDE reads a cell's value: at once, before the device could report an error
  for (const line of lines) { const t = run(line); try { out.push(t.readSync()[0]!); } catch (e) { console.log(String(e)); out.push(NaN); } }
  return out;
};

export default async function (): Promise<{ fails: number }> {
  const cpu: number[][] = [];
  for (const c of CASES) cpu.push(values(c));
  await init();
  let fails = 0;
  for (const [i, c] of CASES.entries()) {
    const want = cpu[i]!, got = values(c);
    const ok = got.every((g, j) => Math.abs(g - want[j]!) <= 1e-5 * Math.abs(want[j]!));
    if (!ok) fails++;
    console.log(`${ok ? "ok  " : "FAIL"} cpu ${want.join(" ")} gpu ${got.join(" ")}  ${c.at(-1)}`);
  }
  return { fails };
}
