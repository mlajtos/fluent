// Runs course programs headlessly, as the notebook runs them – cell by cell in one scope,
// with the IDE's widgets bound – and prints each code cell's value: numbers rounded, a
// picture as its shape, a widget as its type and what it holds.
// Exits 1 when a cell fails to parse or holds an Error anywhere in its value, or when a
// code span in a lesson's prose – which the page colors as Fluent – does not parse as Fluent:
// mathematics is written as text, or in a ```text block.
// Usage: bun course/check.ts course/1-1-linearna-regresia.fl …   (no files: all of them)
//        bun course/check.ts example:mandelbrot …                (a gallery example by name)

import { CodeParse, getParseErrors, evaluateSyntaxTreeNode, evaluateGeneration, createScope, engine, Signal, type Value } from "../language"
import { startHost } from "../host"
import { cellsOf, sourcesOf } from "../notebook"
import { EXAMPLES } from "../examples"
import { Glob } from "bun"

startHost(() => { })

const round = (x: number) => Number.isFinite(x) ? Number(x.toPrecision(5)) : String(x)
let failures = 0

const show = (v: any, depth = 0): any => {
  while (v instanceof Signal) { v = v.value }
  if (depth > 8) { return "…" }
  if (v instanceof engine.Tensor) {
    const size = v.shape.reduce((a: number, b: number) => a * b, 1)
    if (size > 24) { return `<numbers ${v.shape.join("×")}>` }
    const r = (a: any): any => Array.isArray(a) ? a.map(r) : typeof a === "number" ? round(a) : a
    return r(v.js())
  }
  if (v instanceof Error) { failures++; return { ERROR: v.message } }
  if (Array.isArray(v)) { return v.map((x) => show(x, depth + 1)) }
  if (typeof v === "function") { return "<function>" }
  if (typeof v === "string" || v instanceof String) { return String(v) }
  if (v == null) { return null }
  if (v?.constructor?.name === "Widget") {
    const slots = Object.entries(v.slots).map(([k, s]) => [k, show(s, depth + 1)])
    const children = v.children.map((c: any) => show(c, depth + 1))
    return { [v.type]: [...slots.map(([, s]) => s), ...children] }
  }
  return `<${v?.constructor?.name ?? typeof v}>`
}

const args = Bun.argv.slice(2)
const files = args.length > 0 ? args : [...new Glob("course/*.fl").scanSync(".")].sort()

for (const file of files) {
  const source = file.startsWith("example:") ? (EXAMPLES as Record<string, string>)[file.slice(8)]?.trim() ?? "" : await Bun.file(file).text()
  const before = failures, t0 = performance.now()
  const cells = sourcesOf(cellsOf(source)), scope = createScope()
  const prose = cellsOf(source).filter((cell) => cell.kind === "text").map((cell) => cell.source).join("\n\n").replace(/```[\s\S]*?```/g, "")
  const notFluent = [...new Set([...prose.matchAll(/`([^`]+)`/g)].map((m) => m[1]!))].filter((span) => getParseErrors(span).length > 0)
  failures += notFluent.length
  let values: any[] = []
  try {
    values = evaluateGeneration(() => cells.map((cell) => {
      const errors = getParseErrors(cell)
      if (errors.length > 0) { failures++; return { PARSE: errors.map((e: any) => e.message ?? String(e)) } }
      try { return show(evaluateSyntaxTreeNode(CodeParse(cell), scope)) } catch (e: any) { failures++; return { CRASH: String(e?.message ?? e).slice(0, 400) } }
    }) as unknown as Value) as unknown as any[]
  } catch (e: any) { failures++; values = [{ CRASH: String(e?.message ?? e).slice(0, 400) }] }
  console.log(`\n── ${file}  ${failures > before ? "FAILED" : "ok"}  ${cells.length} cells  ${Math.round(performance.now() - t0)} ms`)
  for (const span of notFluent) { console.log(`prose shows as Fluent what is not: ${span}`) }
  values.forEach((value, i) => {
    const first = cells[i]!.split("\n").find((line) => !line.trimStart().startsWith(";")) ?? ""
    console.log(`[${i + 1}] ${first.slice(0, 50).padEnd(50)} → ${JSON.stringify(value)?.slice(0, Number(process.env.WIDE ?? 150))}`)
  })
}
process.exit(failures > 0 ? 1 : 0)
