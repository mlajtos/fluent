// MARK: Evaluation host
// The worker side of the IDE. It evaluates the program, binds the widgets and the live
// sources into the environment, and describes values to the page (protocol.ts). Values
// stay here – tensors, signals, variables; the page draws their descriptions and writes
// back through ids.

import {
  CodeParse, getParseErrors, evaluateProgram, evaluateCells, setFiles, forgetModules, treeOf as parsedOnce, listNames, CodeEvaluate, createScope, DefaultEnvironment,
  extendEnvironment, setCodeNodePrinter, beginGeneration, registerDisposable,
  getAsSyncList, getMeta, setMeta, getOrigin, SignalCreate, SignalUpdate, StringLiteral,
  Signal, computed, signal, onWrite, awaiting, occurrence, keepingFrom, density,
  engine, isTensor, TensorScalarLive, asError, nextFrame, stepsWaiting, describeArg, FluentVariable, PRELUDE, cardOf,
  type Value, type SyntaxTreeNode, type Origin, type CurrentScope, type ParseError,
} from "./language"
import {
  tensorView, labelled, heatScale, documentHash, cellsBefore,
  type Binding, type Desc, type Doc, type Given, type SourceKind, type Spot, type TensorView, type ToPage, type ToWorker, type Tree, type Where,
} from "./protocol"
import { Documentation } from "./documentation"
import { blocksOf } from "./notebook"
import { TOUR_SOURCE } from "./tour"
import { EXAMPLES } from "./examples"
import { CpuPainter, GpuPainter, type Picture } from "./painter"

type Post = (message: ToPage, transfer?: Transferable[]) => void
let post: Post = () => { }

let nextId = 0

// MARK: Widgets
// A widget is a value like any other: the program builds and composes it, the page draws
// it. Props are plain data; slots and children are values, described for the page.
class Widget {
  constructor(
    readonly type: string,
    readonly props: Record<string, unknown> = {},
    readonly slots: Record<string, Value> = {},
    readonly children: Value[] = [],
  ) { }
}
// a function the page may call – a button's action
class Callback { constructor(readonly fn: Function) { } }
// a quoted program, drawn as its syntax tree
class CodeTree { constructor(readonly node: SyntaxTreeNode) { } }
// numbers a table shows one by one: they cross as numbers, never as a picture
class Numbers { constructor(readonly value: Value) { } }

const widget = (type: string, props?: Record<string, unknown>, slots?: Record<string, Value>, children?: Value[]) =>
  new Widget(type, props, slots, children) as unknown as Value

// An edit's widgets are the last run's, where one of the same kind stands in the same place:
// each takes the number the page knows the earlier one by, so the page keeps what it has
// mounted for it – a canvas, an editor – and paints over a picture where it would take it
// away and put another.
const inherit = (was: Value, now: Value, depth = 0): void => {
  if (depth > 64 || was === now) { return }
  if (Array.isArray(was) && Array.isArray(now)) { now.forEach((item, i) => inherit(was[i] ?? null, item, depth + 1)); return }
  if (!(was instanceof Widget) || !(now instanceof Widget) || was.type !== now.type) { return }
  ids.set(now, idOf(was))
  now.children.forEach((child, i) => inherit(was.children[i] ?? null, child, depth + 1))
  for (const [slot, value] of Object.entries(now.slots)) { inherit(was.slots[slot] ?? null, value, depth + 1) }
}

// MARK: Pixels
// Pixels enter the language as float32 RGB in 0–1 of light, as pictures hold it: a screen's
// byte b is light(b ÷ 255), the Prelude's.

let pixelCanvas: OffscreenCanvas | null = null
const fromPixels = (image: ImageBitmap): engine.Tensor => {
  const { width, height } = image
  pixelCanvas ??= new OffscreenCanvas(1, 1)
  if (pixelCanvas.width !== width || pixelCanvas.height !== height) { Object.assign(pixelCanvas, { width, height }) }
  const context = pixelCanvas.getContext("2d", { willReadFrequently: true }) as OffscreenCanvasRenderingContext2D
  // drawImage composites source-over: clear first, or an image with alpha shows the
  // previous one through
  context.clearRect(0, 0, width, height)
  context.drawImage(image, 0, 0)
  image.close()
  const { data } = context.getImageData(0, 0, width, height)
  const flat = new Float32Array(width * height * 3)
  for (let i = 0, j = 0; i < data.length; i += 4, j += 3) {
    flat[j] = data[i]! / 255
    flat[j + 1] = data[i + 1]! / 255
    flat[j + 2] = data[i + 2]! / 255
  }
  const light = tensorOf(seeing.DrawLight(engine.tensor(flat, { shape: [height, width, 3] })))
  engine.materialize([light])
  return light
}

// MARK: Descriptions

// A document is named by its hash, each hashed once per evaluation; no document is the
// main program, 0
const documentIds = new Map<string, number>()
const where = (origin: Origin | undefined): Where | undefined => {
  if (!origin) { return undefined }
  const text = origin.document
  let d = text === undefined ? 0 : documentIds.get(text)
  if (d === undefined) { documentIds.set(text!, d = documentHash(text!)) }
  return { s: [origin.start.line, origin.start.column], e: [origin.end.line, origin.end.column], d }
}

// A live value the page shows: a signal or a variable. Showing it is sampling it: after a
// write, the next frame looks at every live and sends the new description of each one
// whose value changed – none while the tensors of the last one are still being read, and
// none while the page is still drawing the last batch.
type Live = {
  id: number,
  target: Signal,
  refs: number,
  // the instant of the value it showed last, and the value it shows next
  at: number,
  sample?: { value: Value },
  // looked at again no sooner than this
  quiet: number,
  reading: number,
  ack: number,
}
const ids = new WeakMap<object, number>()
const idOf = (o: object): number => {
  if (!ids.has(o)) { ids.set(o, ++nextId) }
  return ids.get(o)!
}
const lives = new Map<number, Live>()
const callbacks = new Map<number, { fn: Function, refs: number }>()
const dirty = new Set<Live>()
// the live whose value is being described: reads of its tensors pace its updates
let owner: Live | null = null
// The worker paints pictures into canvases the page hands it: a picture waits here, by
// id, for the page to ask for it, until the page lets go of it
let painter: GpuPainter | CpuPainter = new CpuPainter()
const pictures = new Map<number, Picture>()
const describing = new Set<number>()
// the transferable memory of the description being built
let transfers: Transferable[] = []

const send = (message: ToPage) => {
  const t = transfers
  transfers = []
  post(message, t)
}

const valueOf = (target: Signal): Value => {
  try {
    return target.value
  } catch (e) {
    return asError(e)
  }
}
// A live's value now, if it changed since it was shown. A sample that started reads from
// the GPU (text decoded from codes) is shown once they arrive, and the page keeps the last
// one until then: a value that changes every frame shows a little late, never blank.
// While the program has steps waiting – a ⟳ loop behind its count – looking at a live
// takes at most a twentieth of the worker, over time: a look that took s ms makes its next
// due 20s ms after this one was due, or now if it was idle. A look is the sample and its
// description: a live value is the graph it builds, and its numbers are computed where it
// is described. A cheap value is shown every frame, a costly one less often, and the steps
// keep the rest. With no steps waiting, every change is shown.
const sampleOf = (live: Live): void => {
  const start = performance.now(), share = stepsWaiting()
  if (share && start < live.quiet) { stale = true; return }
  const [value, reads] = awaiting(() => valueOf(live.target))
  live.quiet = share ? Math.max(live.quiet + 20 * (performance.now() - start), start) : start
  if (live.target.at === live.at) { return }
  live.at = live.target.at
  live.sample = { value }
  dirty.add(live)
  if (!reads.length) { return }
  live.reading++
  Promise.allSettled(reads).then(() => { live.reading--; markDirty() })
}

let flushScheduled = false
let pageDrawing = false
// a write happened: what changed is looked at as soon as the page can take it – on the
// next display frame, or when the page has drawn the last batch – so once a frame, however
// often the program writes
let stale = false
const markDirty = (live?: Live) => {
  if (live) { dirty.add(live) } else { stale = true }
  if (flushScheduled || pageDrawing) { return }
  flushScheduled = true
  nextFrame(() => { flushScheduled = false; flush() })
}
onWrite(() => markDirty())
const flush = () => {
  // the frame before the last is still on the GPU: the next waits for it
  if (pageDrawing || painter.pending > 1) { if (stale) { markDirty() } return }
  if (stale) {
    stale = false
    // a sample waiting to be shown, or for its reads, is shown before the next is taken
    for (const live of lives.values()) { if (live.reading === 0 && !live.sample) { sampleOf(live) } else { stale = true } }
    // a live still waiting its turn is looked at in a later frame
    if (stale) { markDirty() }
  }
  const batch: { id: number, desc: Desc, ack: number }[] = []
  for (const live of dirty) {
    if (live.reading > 0) { continue }
    dirty.delete(live)
    const start = performance.now()
    batch.push({ id: live.id, desc: describeNow(live), ack: live.ack })
    if (stepsWaiting()) { live.quiet += 20 * (performance.now() - start) }
  }
  if (!batch.length) { return }
  send({ t: "lives", lives: batch, opened: ran, sent: answered })
  pageDrawing = true
}

const describeNow = (live: Live): Desc => {
  const outer = owner
  owner = live
  describing.add(live.id)
  try {
    const value = live.sample ? live.sample.value : valueOf(live.target)
    if (!live.sample) { live.at = live.target.at }
    live.sample = undefined
    return describe(value)
  } finally {
    describing.delete(live.id)
    owner = outer
  }
}

const describeLive = (target: Signal): Desc => {
  const id = idOf(target)
  let live = lives.get(id)
  if (!live) {
    live = { id, target, refs: 0, at: -1, quiet: 0, reading: 0, ack: 0 }
    lives.set(id, live)
  }
  live.refs++
  // a value that contains itself is described once
  return describing.has(id) ? { k: "live", id } : { k: "live", id, now: describeNow(live) }
}

const describeCallback = (fn: Function): Desc => {
  const id = idOf(fn), known = callbacks.get(id)
  if (known) { known.refs++ } else { callbacks.set(id, { fn, refs: 1 }) }
  return { k: "callback", id }
}

// A tensor's numbers, as they cross: here when they are on the host, otherwise read and
// sent after – fresh memory either way, so they can be transferred
const numbersOf = (id: number, t: engine.Tensor): { payload?: Float32Array } => {
  const onHost = engine.hostValue(t)?.slice()
  if (onHost) {
    transfers.push(onHost.buffer)
    return { payload: onHost }
  }
  const live = owner
  if (live) { live.reading++ }
  t.read().then(
    (data) => {
      const payload = data.slice()
      post({ t: "tensor", id, payload }, [payload.buffer])
    },
    (e) => { post({ t: "tensor", id, error: asError(e).message }) },
  ).finally(() => {
    if (!live) { return }
    live.reading--
    if (dirty.has(live)) { flush() }
  })
  return {}
}

// How a tensor looks is the prelude's own heat and bars (prelude.fluent, Drawing), so a
// program that binds its own doesn't change how values show
let seeing: Record<"DrawHeatOf" | "DrawTiles" | "DrawBarsOf" | "DrawExtent" | "DrawLight" | "DrawShown", (...args: Value[]) => Value>
const tensorOf = (v: Value): engine.Tensor => {
  if (v instanceof Error) { throw v }
  return v as engine.Tensor
}
// a picture of light as the screen shows it, for the painter
const shown = (picture: Value): engine.Tensor => tensorOf(seeing.DrawShown(tensorOf(picture)))

// A vector is drawn through a window a power of two long, NaN past its end, with its
// length as data: the engine compiles a plan for each shape, and a vector that grows a
// value a frame – a loss curve – keeps its plan until it doubles
const windowOf = (t: engine.Tensor): engine.Tensor => {
  const n = t.size, N = 2 ** Math.ceil(Math.log2(n))
  if (N === n) { return t }
  const at = Float32Array.from({ length: N }, (_, i) => Math.min(i, n - 1)), inside = Float32Array.from({ length: N }, (_, i) => +(i < n))
  return engine.where(engine.tensor(inside), engine.take(t, engine.tensor(at)), NaN)
}

// the display's pixels a unit, now
const densityNow = (): number => getAsSyncList(density.peek()) as number

// A tensor's picture, and the numbers that cross with it for the page's labels: its values
// when they are labelled, otherwise the finite range they span. An image's colors are what
// it shows, and no numbers cross with it. Every picture is light, made as the screen shows
// it when it is painted, at the display's density – a heatmap with its maps laid out and
// magnified, its size in units, bars for the canvas's size – and lives only until it is on
// the screen.
const prepare = (view: TensorView, t: engine.Tensor): { picture: Picture, numbers?: engine.Tensor, size?: [number, number] } => {
  const numbers = (range: engine.Tensor) => (labelled(t.shape) ? t : range)
  if (view === "image") {
    engine.materialize([t])
    return { picture: () => shown(t) }
  }
  if (!t.size) { return { picture: () => null, numbers: t } }
  if (view === "heat") {
    // the maps' layout is known before anything is computed
    const range = tensorOf(seeing.DrawExtent(t)), [h = 1, w = 1] = tensorOf(seeing.DrawTiles(t)).shape, k = heatScale(h, w)
    engine.materialize([t, range])
    return { picture: () => shown(seeing.DrawHeatOf(t, range, engine.scalar(Math.max(1, Math.round(k * densityNow()))))), numbers: numbers(range), size: [w * k, h * k] }
  }
  const v = windowOf(t), n = engine.scalar(t.size), range = tensorOf(seeing.DrawExtent(v))
  engine.materialize([t, v, range])
  return {
    picture: ([w, h]) => (w >= 1 && h >= 1 ? shown(seeing.DrawBarsOf(v, n, range, ...[w, h, roomy(w), roomy(h), densityNow()].map(engine.scalar))) : null),
    numbers: numbers(range),
  }
}
// Bars are drawn in a picture a little larger than their canvas – each side rounded up to
// 128 pixels – so a canvas resized within that keeps its plan
const roomy = (s: number) => Math.ceil(s / 128) * 128

const describeTensor = (t: engine.Tensor): Desc => {
  const id = ++nextId, shape = [...t.shape], view = tensorView(shape)
  try {
    if (view === "number") { return { k: "tensor", id, shape, ...numbersOf(id, t) } }
    const { picture, numbers, size } = prepare(view, t)
    pictures.set(id, picture)
    return { k: "tensor", id, shape, paint: true, ...(numbers && numbersOf(id, numbers)), ...(size && { size }) }
  } catch (e) {
    return describeError(asError(e))
  }
}

const describeError = (error: Error): Desc => {
  const chain: Error[] = [error]
  for (let e: unknown = error.cause; e instanceof Error; e = e.cause) { chain.push(e) }
  // an Error's cause can be any value – what was tried, say – and it reads as the source
  // that reproduces it, ahead of the messages
  const payload = chain.at(-1)!.cause
  return {
    k: "error",
    chain: chain.reverse().map((e) => ({ message: e.message, o: where(getOrigin(e)) })),
    ...(payload !== undefined && !(payload instanceof Error) && { carried: StringLiteral(payload as Value) }),
  }
}

// What the program computed that nothing shows, marked where it arose: one per place
const warnings = new Map<string, { message: string, o: Where }>()
const warn = (error: Error, origin: Origin | undefined) => {
  const o = where(origin)
  if (o) { warnings.set(JSON.stringify(o), { message: error.message, o }) }
}
const sendWarnings = () => post({ t: "warnings", warnings: [...warnings.values()] })

// a built-in's doc card, from its metadata
const docOf = (value: unknown): Doc | undefined => cardOf(value)

// a function shows the expression that made it; a built-in's JS internals help nobody
const describeFunction = (fn: Function): Desc =>
  ({ k: "function", name: fn.name || "function", source: getOrigin(fn)?.source, doc: docOf(fn) })

const labelOf = (node: SyntaxTreeNode): string => {
  switch (node.type) {
    case "Symbol": return node.content.value
    case "Number": return node.content.value.toString()
    // a computed operator, (a, b) . (+ & -), shows as an explicit apply
    case "Operation": return node.content.operator.type === "Operation" ? "." : labelOf(node.content.operator)
    case "Tensor": return "[]"
    case "Lambda": return "{}"
    case "List": return "()"
    case "String": return `"${node.content.value}"`
    case "Code": return "``"
    case "Error": return "⚠"
    default: throw new Error(`Unknown type ${node.type}`)
  }
}
const childrenOf = (node: SyntaxTreeNode): SyntaxTreeNode[] => {
  switch (node.type) {
    case "Program": return node.content
    case "Operation": return node.content.operator.type === "Operation" ? [node.content.args, node.content.operator] : node.content.args.content.value
    case "Tensor": return node.content.value
    case "Lambda": return [
      { type: "List", content: { value: node.content.args }, origin: node.origin },
      ...(node.content.expr as SyntaxTreeNode & { type: "Program" }).content,
    ]
    case "List": return node.content.value
    default: return []
  }
}
const treeOf = (node: SyntaxTreeNode): Tree => ({ label: labelOf(node), o: where(node.origin)!, children: childrenOf(node).map(treeOf) })

const describeTree = (node: SyntaxTreeNode): Desc => {
  // a backtick literal whose program failed to parse holds an Error node
  if (node?.type !== "Program") {
    return describeError(new Error(node?.type === "Error" ? node.content : `CodePrint: expected a program, got ${(node as { type?: string })?.type ?? String(node)}`))
  }
  try {
    return { k: "tree", roots: node.content.map(treeOf) }
  } catch (e) {
    return describeError(asError(e))
  }
}

const describeBare = (value: unknown, depth: number): Desc => {
  const inner = (v: unknown) => describe(v as Value, depth + 1)
  if (depth > 64) { return { k: "other", v: "…" } }
  if (value === null || value === undefined) { return { k: "null" } }
  if (typeof value === "string" || value instanceof String) { return { k: "string", v: String(value) } }
  if (Array.isArray(value)) {
    // a list whose elements all have names is drawn as a record
    const names = listNames.get(value)
    return names?.every((n) => n !== undefined) ? { k: "record", entries: value.map((v, i) => [names[i]!, inner(v)]) } : { k: "list", items: value.map(inner) }
  }
  if (typeof value === "function") { return describeFunction(value) }
  if (typeof value === "symbol") { return { k: "other", v: ":" + (Symbol.keyFor(value) ?? value.description ?? "") } }
  if (typeof value !== "object") { return { k: "other", v: String(value) } }
  if (value instanceof Signal) { return describeLive(value) }
  if (isTensor(value)) { return describeTensor(value) }
  if (value instanceof Error) { return describeError(value) }
  if (value instanceof Widget) {
    const slots = Object.fromEntries(Object.entries(value.slots).map(([k, v]) => [k, inner(v)]))
    return { k: "ui", uid: idOf(value), type: value.type, props: value.props, slots, children: value.children.map(inner) }
  }
  if (value instanceof Callback) { return describeCallback(value.fn) }
  if (value instanceof CodeTree) { return describeTree(value.node) }
  if (value instanceof Numbers) {
    if (!isTensor(value.value)) { return inner(value.value) }
    const id = ++nextId
    return { k: "tensor", id, shape: [...value.value.shape], ...numbersOf(id, value.value) }
  }
  if (value instanceof Promise) { return { k: "other", v: "! Promise" } }
  return { k: "record", entries: Object.entries(value).map(([key, v]) => [key, inner(v)]) }
}

const describe = (value: Value, depth = 0): Desc => {
  const desc = describeBare(value, depth)
  const o = where(getOrigin(value))
  if (o) { desc.o = o }
  return desc
}

// MARK: Sources
// The camera, the microphone and the pointer live on the page: a source asks the page to
// stream its frames here. Frames that arrive faster than the program uses them are
// coalesced – each source applies its newest frame once per frame.

type Frame = { bitmap?: ImageBitmap, samples?: Float32Array }
const sources = new Map<number, (frame: Frame) => void>()
const pendingFrames = new Map<number, Frame>()
let framesScheduled = false

const applyFrames = () => {
  framesScheduled = false
  for (const [id, frame] of pendingFrames) {
    pendingFrames.delete(id)
    const apply = sources.get(id)
    if (apply) { apply(frame) } else { frame.bitmap?.close() }
  }
}
const receiveFrame = (id: number, frame: Frame) => {
  pendingFrames.get(id)?.bitmap?.close()
  pendingFrames.set(id, frame)
  if (!framesScheduled) {
    framesScheduled = true
    nextFrame(applyFrames)
  }
}

const pageSource = (kind: SourceKind, size: number[], initial: engine.Tensor, read: (frame: Frame) => engine.Tensor | null, fps?: number): Value => {
  const id = ++nextId
  const source = SignalCreate<engine.Tensor>(initial)
  sources.set(id, (frame) => {
    const next = read(frame)
    if (next) { SignalUpdate(source, next) }
  })
  post({ t: "source", id, kind, size, ...(fps !== undefined && { fps }) })
  registerDisposable(() => {
    sources.delete(id)
    pendingFrames.get(id)?.bitmap?.close()
    pendingFrames.delete(id)
    post({ t: "stop", id })
  })
  return computed(() => source.value) as unknown as Value
}
// frames of samples – the pointer's position, the microphone's waveform or spectrum
const samples = (f: Frame) => (f.samples ? engine.tensor(f.samples) : null)

const numberOr = (v: Value | undefined, fallback: number): number => (v === undefined || v === null ? fallback : getAsSyncList(v) as number)

// A value that arrives later: the signal holds `initial` until then, or an Error if it
// can't arrive. An evaluation retired by the time it arrives drops it.
const arriving = (failure: string, initial: unknown, load: () => Promise<unknown>) => {
  const value = SignalCreate<Value>(initial as Value)
  let retired = false
  registerDisposable(() => { retired = true })
  load().then(
    (v) => { if (!retired) { SignalUpdate(value, v as Value) } },
    (e) => { if (!retired) { value.value = new Error(`${failure}: ${e?.message ?? e}`) } },
  )
  return value as unknown as Value
}

// a response that is not ok is an Error
const fetched = async (url: string): Promise<Response> => {
  const response = await fetch(url)
  if (!response.ok) { throw new Error(`${response.status} ${url}`) }
  return response
}
// CORS fallback: a blocked cross-origin load is retried through the dev server; when the
// proxy can't help either, the first failure is the one that says why
const withProxy = <T>(url: string, load: (url: string) => Promise<T>): Promise<T> =>
  load(url).catch((first) => load(`/proxy?url=${encodeURIComponent(url)}`).catch(() => { throw first }))

// A download kept in the origin's private file system (OPFS), so reloads and hot updates
// don't fetch large weight files again; without OPFS it is a plain fetch.
const cachedFetch = async (url: string): Promise<Uint8Array> => {
  const dir = await navigator.storage?.getDirectory?.()
    .then((root) => root.getDirectoryHandle("fluent-downloads", { create: true }))
    .catch(() => null)
  const name = encodeURIComponent(url)
  if (dir) {
    try { return new Uint8Array(await (await (await dir.getFileHandle(name)).getFile()).arrayBuffer()) } catch { /* not cached yet */ }
  }
  const bytes = new Uint8Array(await (await fetched(url)).arrayBuffer())
  if (dir) {
    try { const w = await (await dir.getFileHandle(name, { create: true })).createWritable(); await w.write(bytes); await w.close() } catch { /* cache is best effort */ }
  }
  return bytes
}

// safetensors: an 8-byte little-endian header length, a JSON header giving each tensor's
// dtype, shape and byte range, then the raw bytes. Every tensor is read as float32.
const halfToFloat = (h: number): number => {
  const e = (h >> 10) & 0x1f, m = h & 0x3ff, sign = h & 0x8000 ? -1 : 1
  return sign * (e === 0 ? m * 2 ** -24 : e === 31 ? (m ? NaN : Infinity) : (1 + m / 1024) * 2 ** (e - 15))
}
const bfloatToFloat = (h: number): number => new Float32Array(Uint32Array.of(h << 16).buffer)[0]!
const SAFETENSOR_DTYPES: Record<string, [{ new(b: ArrayBuffer): ArrayLike<number | bigint>, BYTES_PER_ELEMENT: number }, (x: number) => number]> = {
  F32: [Float32Array, Number], F64: [Float64Array, Number], I32: [Int32Array, Number], I64: [BigInt64Array, Number],
  I16: [Int16Array, Number], I8: [Int8Array, Number], U8: [Uint8Array, Number], BOOL: [Uint8Array, Number],
  F16: [Uint16Array, halfToFloat], BF16: [Uint16Array, bfloatToFloat],
}
const parseSafetensors = (bytes: Uint8Array): [string, engine.Tensor][] => {
  const headerLength = Number(new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength).getBigUint64(0, true))
  const header = JSON.parse(new TextDecoder().decode(bytes.subarray(8, 8 + headerLength))) as Record<string, { dtype: string, shape: number[], data_offsets: [number, number] }>
  const body = bytes.slice(8 + headerLength).buffer
  return Object.entries(header).filter(([key]) => key !== "__metadata__").map(([key, t]) => {
    const dtype = SAFETENSOR_DTYPES[t.dtype]
    if (!dtype) { throw new Error(`safetensors: unsupported dtype ${t.dtype} for '${key}'`) }
    const [View, decode] = dtype, at = t.data_offsets[0], n = t.shape.reduce((a, b) => a * b, 1)
    const raw = new View(body.slice(at, at + n * View.BYTES_PER_ELEMENT)) as ArrayLike<number>
    // float32 is taken as it is
    return [key, engine.tensor(raw instanceof Float32Array ? raw : Float32Array.from(raw, decode), { shape: t.shape })]
  })
}

// The audio hardware's sample rate (Hz) is the page's to know: until it answers, 48000;
// when it answers with another rate, a program that read the rate runs again.
let sampleRate = 48000
let sampleRateKnown = false
let sampleRateRead = false

// MARK: Environment

const gridTemplate = (t: Value): string => {
  if (!isTensor(t)) { return "" }
  const v = getAsSyncList(t)
  if (t.ndim === 0) { return `repeat(${v}, minmax(auto, 1fr))` }
  if (t.ndim === 1) { return (v as number[]).map((x) => `minmax(0, ${x}fr)`).join(" ") }
  return ""
}

// a [2] point in a data range [[x0, x1], [y0, y1]], as fractions of the drawing
const pointMapping = (range?: Value) => {
  const [[x0, x1], [y0, y1]] = (range ? getAsSyncList(range) : [[0, 1], [0, 1]]) as [[number, number], [number, number]]
  return { x0, y0, spanX: x1 - x0 || 1, spanY: y1 - y0 || 1 }
}

// Text(s): markdown; a live s shows its text as it changes, the widget stays
const Text = (value: Value) =>
  typeof value === "string" || value instanceof String || value instanceof Signal ? widget("Text", {}, { text: value }) : new Error(`Text: expected string, got ${typeof value}`)

const Button = (label?: Value, onClick?: Value) =>
  widget("Button", {}, { label: label ?? "Button", ...(typeof onClick === "function" && { onClick: new Callback(onClick) as unknown as Value }) })

// TextEditor(text) – editable always; TextEditor(text, enabled) – read-only while `enabled` is falsy
const TextEditor = (target: Value, enabled?: Value) => widget("TextEditor", {}, { target, ...(enabled !== undefined && { enabled }) })
const Slider = (target: Value) => widget("Slider", {}, { target })
const Checkbox = (target: Value) => widget("Checkbox", {}, { target })
// sensitivity: 0 is stuck, negative is flipped. within: [lo, hi], the ends the hand does not
// take the value past.
const Scrubber = (target: Value, sensitivity?: Value, within?: Value) => {
  const step = numberOr(sensitivity, 1), ends = isTensor(within) ? [getAsSyncList(within)].flat() as number[] : []
  if (within != null && ends.length !== 2) { return new Error("Scrubber: the ends are two numbers, [lo, hi]") }
  return widget("Scrubber", { step, decimals: Math.max(0, Math.ceil(-Math.log10(Math.abs(step) || 1))), ...(ends.length && { lo: ends[0], hi: ends[1] }) }, { target })
}
// Image picker and drop zone: writes the image into `target` as a [h, w, 3] tensor
const ImageUpload = (target: Value) => widget("ImageUpload", {}, { target })

// Grid(cols, rows)(cells…): lists flatten into cells, and a signal holding a list
// re-renders its cells as it changes – Grid(3)(tasks) works when tasks is $((...))
const Grid = (cols: Value, rows?: Value) => {
  const columns = gridTemplate(cols), rowTemplate = rows === undefined ? "" : gridTemplate(rows)
  const cells = (...children: Value[]) => widget("Grid", { columns, rows: rowTemplate }, {}, children)
  setMeta(cells, { places: "cell" })
  return cells
}
// Table(values, rows?, columns?): a table – a matrix's numbers, or a list of rows of any
// values – its rows and its columns headed by the values listed. A cell's table follows it.
const itemsOf = (v: Value): Value[] => isTensor(v) && v.ndim > 0 ? [...v] : Array.isArray(v) ? v : [v]
const Table = (values: Value, rows?: Value, columns?: Value) => {
  const cells = (v: Value) => (isTensor(v) && v.ndim <= 2 ? new Numbers(v) : Array.isArray(v) ? v.map(itemsOf) : v) as Value
  return widget("Table", {}, {
    values: values instanceof Signal ? computed(() => cells(values.value)) as unknown as Value : cells(values),
    ...(rows != null && { rows: itemsOf(rows) }), ...(columns != null && { columns: itemsOf(columns) }),
  })
}
// Center(Text("Fluent Tour")): a child centered in its cell, both axes
const Center = (child: Value) => widget("Center", {}, {}, [child])
// Layers(surface, Point2D(θ, range)): the first child defines the size, the rest overlay it
const Layers = (...children: Value[]) => widget("Layers", {}, {}, children)

// A draggable point bound to a [2] variable (or signal), mapped to a data range; dragging
// assigns, and assignments (an optimizer's) move the dot
const Point2D = (target: Value, range?: Value, color?: Value) =>
  widget("Point2D", { ...pointMapping(range), color: String(color ?? "white") }, { target })
// The path a point has taken
const Trail = (target: Value, range?: Value, color?: Value) =>
  widget("Trail", { ...pointMapping(range), color: String(color ?? "white") }, { target })
// A surface over the layers below it, for dragging: while a button is held it writes where
// the pointer is, a [2] in a data range, into target; press runs as the button goes down,
// after that first write, and release as it comes up
const Pointer = (target: Value, range?: Value, press?: Value, release?: Value) =>
  widget("Pointer", pointMapping(range), {
    target,
    ...(typeof press === "function" && { press: new Callback(press) as unknown as Value }),
    ...(typeof release === "function" && { release: new Callback(release) as unknown as Value }),
  })

const Code = (source: Value) => widget("Code", {}, { source })
// CodeEditor(code) fills its container; CodeEditor(code, "auto") sizes itself to its
// content and grows as you type – for editors in auto-sized rows
const CodeEditor = (source: Value, sizing?: Value) => widget("CodeEditor", { auto: String(sizing ?? "") === "auto" }, { source })

const Print = (value: Value) => widget("Print", {}, {}, [value])
const PrettyPrint = (value: Value) => widget("PrettyPrint", {}, {}, [value])
const CodePrint = (node: Value) => new CodeTree(node as unknown as SyntaxTreeNode) as unknown as Value

const MousePosition = () => pageSource("pointer", [2], engine.tensor([0.5, 0.5]), samples)
const Camera = (width?: Value, height?: Value, fps?: Value) => {
  const w = numberOr(width, 640), h = numberOr(height, 480)
  // black until the camera starts, so the program's math has a frame to work on
  return pageSource("camera", [w, h], engine.zeros([h, w, 3]), (f) => (f.bitmap ? fromPixels(f.bitmap) : null), numberOr(fps, 30))
}
const Microphone = (bufferSize?: Value) => {
  const size = numberOr(bufferSize, 2048)
  return pageSource("microphone", [size], engine.zeros([size]), samples)
}
// the spectrum's magnitudes, normalized to 0–1
const MicrophoneSpectrum = (bufferSize?: Value) => {
  const size = numberOr(bufferSize, 1024)
  return pageSource("spectrum", [size], engine.zeros([size]), samples)
}

// seconds since the program started, every frame
const Time = () => {
  const start = performance.now()
  const time = SignalCreate<engine.Tensor>(TensorScalarLive(0))
  let active = true
  const tick = () => {
    if (!active) { return }
    SignalUpdate(time, TensorScalarLive((performance.now() - start) / 1000))
    nextFrame(tick)
  }
  nextFrame(tick)
  registerDisposable(() => { active = false })
  return computed(() => time.value) as unknown as Value
}

const SampleRate = () => {
  sampleRateRead = true
  if (!sampleRateKnown) { post({ t: "needSampleRate" }) }
  return TensorScalarLive(sampleRate)
}

const Fetch = (url: Value) => arriving("Error fetching data", null, () => fetched(String(url)).then((r) => r.text()))
const LoadTensorFromImageUrl = (url: Value) => arriving("LoadTensorFromImageUrl", null, () =>
  withProxy(String(url), (u) => fetched(u).then((r) => r.blob()).then((blob) => createImageBitmap(blob))).then(fromPixels))
// an empty list until it loads – readers can gate on `#(data()) > 0` – and an Error if it can't
const LoadSafeTensorFromURL = (url?: Value) => url == null
  ? new Error("LoadSafeTensorFromURL: url is required")
  : arriving("LoadSafeTensorFromURL", [], () => withProxy(String(url), cachedFetch).then(parseSafetensors))

// MARK: Files
// A Fluent file is named by its whole address, as a module of Deno is. The files a program
// imports are read before it runs, and the files those import: the addresses are written
// out in the program, so a run waits for nothing, and a file is read once for as long as
// the page is open. The site's own address is this copy of the site, wherever it is served.
const SITE = "https://mlajtos.github.io/fluent/"
const WHOLE = /^https?:\/\/\S+$/
const files = new Map<string, string>(), parsed = new Map<string, SyntaxTreeNode>(), unread = new Map<string, Error>()
const whereIs = (address: string) => address.startsWith(SITE) && typeof location !== "undefined" ? new URL(address.slice(SITE.length), location.href).href : address
// a file as it was read, to run: its lines are placed under its address
const treeAt = (address: string): SyntaxTreeNode | undefined => {
  const text = files.get(address)
  if (text === undefined || parsed.has(address)) { return parsed.get(address) }
  const tree = CodeParse(text, address)
  parsed.set(address, tree)
  return tree
}
// the addresses a program's imports spell out
const IMPORTS = ["ModuleImport", "import"]
const importsOf = (node: unknown, found: string[] = []): string[] => {
  if (!node || typeof node !== "object") { return found }
  if (Array.isArray(node)) { node.forEach((n) => importsOf(n, found)); return found }
  const { type, content } = node as SyntaxTreeNode
  if (type === "Operation" && content.operator.type === "Symbol" && IMPORTS.includes(content.operator.content.value)) {
    const first = content.args.content.value[0]
    if (first?.type === "String") { found.push(first.content.value) }
  }
  for (const key in node) { if (key !== "origin") { importsOf((node as Record<string, unknown>)[key], found) } }
  return found
}
const reading = new Map<string, Promise<void>>()
const read = (address: string): Promise<void> => {
  if (files.has(address) || !WHOLE.test(address)) { return Promise.resolve() }
  let arrival = reading.get(address)
  if (!arrival) {
    reading.set(address, arrival = withProxy(whereIs(address), (u) => fetched(u).then((r) => r.text())).then(
      (text) => { unread.delete(address); files.set(address, text); return readAll(treeAt(address)!) },
      (e) => { unread.set(address, new Error(`ModuleImport: ${address} could not be read – ${e?.message ?? e}`)) },
    ).finally(() => reading.delete(address)))
  }
  return arrival
}
const readAll = (tree: SyntaxTreeNode): Promise<void> => Promise.all(importsOf(tree).map(read)).then(() => { })

// the language asks here for a file's tree: one read before the run, or why there is none
setFiles((address) => !WHOLE.test(address) ? new Error(`ModuleImport: a file is named by its whole address, as ${SITE}examples/rays.fluent – got ${StringLiteral(address)}`)
  : treeAt(address) ?? unread.get(address) ?? new Error(`ModuleImport: ${address} was not read before the run – write the address out, as ModuleImport("…")`))

// A widget's places: the cell it writes, and the slots and children it shows live
for (const f of [Text, Button, Slider, Checkbox, Scrubber, ImageUpload, Center, Point2D, Trail, Pointer, Code, CodeEditor, Print, Table]) { setMeta(f, { places: ["cell"] }) }
setMeta(TextEditor, { places: ["cell", "cell"] })
setMeta(Layers, { places: "cell" })

// MARK: Running the program

// the program's text – or its code cells' texts
let source: string | string[] | null = null
// the last run's top-level scope: an edit keeps its cells by name
let lastScope: CurrentScope | null = null
// the cells' texts the last run ran, when it ran cells
let lastCells: string[] | null = null
// which of the programs the page has opened its last message was of, and which the last
// run was of; and the same of the page's messages themselves
let opened = 0, ran = 0, sent = 0, answered = 0
let runScheduled = false
// a run is on: what the page sends meanwhile, but a new text, waits for it to end
let running = false
const waiting: ToWorker[] = []

// a burst of edits runs only the latest
const scheduleRun = () => {
  if (runScheduled) { return }
  runScheduled = true
  setTimeout(run, 0)
}
// A run gives the thread away every few milliseconds, so a new text is heard while it runs:
// the run that has gone stale stops at its next cell, and the newest runs. A turn of the
// event loop through a channel, as a timer turn waits 4 ms once timers nest.
const SLICE = 5
const turn = new MessageChannel(), turns: (() => void)[] = []
turn.port1.onmessage = () => turns.shift()?.()
;(turn.port1 as { unref?: () => void }).unref?.()
const nextTurn = () => new Promise<void>((go) => { turns.push(go); turn.port2.postMessage(0) })

// The program's value is live 0, which the page holds from the start: each run sends it
const program = signal<Value>(null)
const root: Live = { id: 0, target: program, refs: 0, at: -1, quiet: 0, reading: 0, ack: 0 }
lives.set(0, root)


// What a name holds once the program has run, for the page's hover: the value's kind, and
// for a function the file it was written in and its parameters
const heldNow = (v: Value): string => {
  try {
    if (v instanceof FluentVariable) { return `a variable ~, now ${describeArg(v.peek() as Value)}` }
    if (v instanceof Signal) { return `a live value, now ${heldNow(v.peek() as Value)}` }
    if (v instanceof Error) { return `an Error: ${v.message}` }
    if (v instanceof Widget) { return `a ${v.type}` }
    if (typeof v === "function") {
      const text = getOrigin(v)?.document
      const file = text === undefined ? "" : text === PRELUDE ? "the Prelude" : [...files].find(([, held]) => held === text)?.[0].split("/").at(-1) ?? ""
      return `a function${file ? ` from ${file}` : ""}`
    }
    return describeArg(v)
  } catch { return "a value" }
}
const paramsOf = (v: Value): string | null => typeof v === "function" ? /^\{\s*([^|{}"]*?)\s*\|/.exec(getOrigin(v)?.source ?? "")?.[1] ?? null : null
// The program runs once, at the instant its text arrives: what it reads at its top level
// is read then, and what it shows live follows. Each run's value replaces the last one's;
// the page lets go of what it showed of the last one as it shows the new one.
const run = async () => {
  runScheduled = false
  // the run on now hears of the newer text, stops, and runs it
  if (source === null || running) { return }
  const code = source
  running = true
  // the files it imports are read first; a newer text that came meanwhile runs instead
  const whole = typeof code === "string" ? CodeParse(code) : null
  const wanted = (whole ? [whole] : (code as string[]).map(parsedOnce)).flatMap((tree) => importsOf(tree)).filter((address) => !files.has(address))
  if (wanted.length) {
    await Promise.all(wanted.map(read))
    if (source !== code) { running = false; afterRun(code); return }
  }
  documentIds.clear()
  sampleRateRead = false
  warnings.clear()
  const scope = createScope(), from = lastScope, of = { opened, sent }
  const end = beginGeneration()
  let value: Value = null, stale = false
  try {
    // the cells the last run trained are this run's, where the program still makes them
    // an Error that a statement before the last gives is shown nowhere, so it is marked where it is
    const dropped = (v: Value, statement: SyntaxTreeNode) => { if (v instanceof Error) { warn(v, statement.origin) } }
    if (whole) {
      value = keepingFrom(from, scope, () => evaluateProgram(whole!, scope, dropped))
    } else {
      const values: Value[] = []
      let since = performance.now()
      for (const text of code) {
        values.push(keepingFrom(from, scope, () => evaluateCells([text], scope, dropped)[0]!))
        if (performance.now() - since < SLICE) { continue }
        await nextTurn()
        since = performance.now()
        if (source !== code) { stale = true; break }
      }
      value = values
    }
  } catch (e) {
    value = asError(e)
  } finally {
    end(!stale)
    running = false
  }
  if (stale) { afterRun(code); return }
  ran = of.opened
  answered = of.sent
  // an edit's value is the last run's, edited: cell by cell where both ran cells
  const before = program.peek()
  if (from && Array.isArray(code) && lastCells && Array.isArray(before) && Array.isArray(value)) {
    cellsBefore(lastCells, code).forEach((had, i) => { if (had >= 0) { inherit(before[had] ?? null, (value as Value[])[i] ?? null) } })
  } else if (from) {
    inherit(before, value)
  }
  lastScope = scope
  lastCells = Array.isArray(code) ? code : null
  post({ t: "names", names: Object.keys(scope).map((name) => { const v = scope[name] as Value; return [name, heldNow(v), paramsOf(v), docOf(v) ?? null] }) })
  // the value goes at once if the page may take it, before any loop's first frame
  program.value = value
  dirty.add(root)
  flush()
  sendWarnings()
  afterRun(code)
}
// what waited for the run is heard now, in order; a newer text runs next
const afterRun = (code: string | string[]) => {
  for (const m of waiting.splice(0)) { receive(m) }
  if (source !== code) { scheduleRun() }
}

// a value written by the page, as the language holds it
const fromPage = (value: number | number[] | string | ImageBitmap): Value =>
  typeof value === "number" ? TensorScalarLive(value)
    : Array.isArray(value) ? engine.tensor(value)
      : typeof value === "string" ? value
        : fromPixels(value)

// The page's own Fluent ("ask"): a scope apart from the program's, kept from one question
// to the next. It is no run of the program – nothing of the program is retired by it.
let own: CurrentScope | null = null
const given = (value: Given): Value =>
  value instanceof ArrayBuffer ? parseSafetensors(new Uint8Array(value))
    : Array.isArray(value) ? value.map(given)
      : engine.tensor(value.values, { shape: value.shape })

// A document's parse errors, cell by cell as its cells run, each cell's once for its text:
// an error stands in its cell's lines, and stretches to the cell's end
const cellErrors = new Map<string, ParseError[]>()
const errorsOf = (source: string): ParseError[] => blocksOf(source).flatMap((block) => {
  if (block.kind !== "code") { return [] }
  let errors = cellErrors.get(block.source)
  if (!errors) { if (cellErrors.size > 4096) { cellErrors.clear() } cellErrors.set(block.source, errors = getParseErrors(block.source)) }
  const line = (p: ParseError["start"]) => ({ line: p.line + block.from, column: p.column })
  return errors.map((e) => ({ message: e.message.replace(/^Line (\d+)/, (_, n) => `Line ${Number(n) + block.from}`), start: line(e.start), end: line(e.end) }))
})
// A document's names: each place its text binds one, and for each use the binding it reads.
// The walk keeps the evaluator's scopes. The cells of a program share one; a function, a
// ( … ), a [ … ] and a call whose arguments bind each have their own. A use reads the last
// binding of its name that stands whole before it, in the nearest scope that has one; a
// use inside a function may read one bound after it, since the function runs later – so a
// function finds itself, and a word written under it. A name no scope of the text binds is
// the environment's, and has no place here. A cell that does not parse has no names.
type NameScope = { up: NameScope | null, runs: boolean, bound: Map<string, { i: number, from: number }[]> }
const namesOfText = (source: string): { bound: Binding[], reads: [Spot, number][] } => {
  const bound: Binding[] = [], uses: { name: string, at: Spot, scope: NameScope }[] = []
  const top: NameScope = { up: null, runs: false, bound: new Map() }
  const within = (up: NameScope, runs = false): NameScope => ({ up, runs, bound: new Map() })
  let line = 0
  const spot = ({ start, end }: Origin): Spot => [start.line + line, start.column, end.column]
  const order = (l: number, column: number) => l * 2 ** 24 + column
  // a name is bound from a place on: a parameter from itself, a `name: value` from its end
  const bind = (node: SyntaxTreeNode & { type: "Symbol" }, scope: NameScope, from: { line: number, column: number }, head?: string, alone = false) => {
    const how = head !== undefined ? "given" : scope === top ? "top" : (function runs(s: NameScope | null): boolean { return !!s && (s.runs || runs(s.up)) })(scope) ? "run" : "inside"
    const all = scope.bound.get(node.content.value) ?? scope.bound.set(node.content.value, []).get(node.content.value)!
    all.push({ i: bound.push({ at: spot(node.origin), how, ...(head !== undefined && { head }), ...(alone && { ends: [from.line + line, from.column] as [number, number] }) }) - 1, from: order(from.line + line, from.column) })
  }
  const isName = (n: SyntaxTreeNode | null | undefined): n is SyntaxTreeNode & { type: "Symbol" } => n?.type === "Symbol"
  const colon = (n: SyntaxTreeNode): SyntaxTreeNode[] | null =>
    n.type === "Operation" && isName(n.content.operator) && n.content.operator.content.value === ":" ? n.content.args.content.value : null
  // the names a name place spells: name, (a, b), (:a, :b)
  const spelled = (place: SyntaxTreeNode): (SyntaxTreeNode & { type: "Symbol" })[] | null => {
    if (isName(place)) { return [place] }
    if (place.type !== "List" || place.content.synthetic || place.content.value.length === 0) { return null }
    const names = place.content.value.map((n) => isName(n) ? n : colon(n)?.length === 1 && isName(colon(n)![0]) ? colon(n)![0] : null)
    return names.every(isName) ? names : null
  }
  const walk = (node: SyntaxTreeNode, scope: NameScope): void => {
    switch (node.type) {
      case "Program": { for (const n of node.content) { walk(n, scope) } return }
      case "Symbol": { uses.push({ name: node.content.value, at: spot(node.origin), scope }); return }
      case "Tensor": case "List": { const local = within(scope); for (const n of node.content.value) { walk(n, local) } return }
      case "Lambda": {
        const local = within(scope, true), given = node.content.args.filter(isName), head = given.map((a) => a.content.value).join(", ")
        for (const a of given) { bind(a, local, a.origin.start, head) }
        walk(node.content.expr, local)
        return
      }
      case "Operation": {
        const { operator, args } = node.content, { synthetic, value: argNodes } = args.content
        const local = synthetic || !argNodes.some((a) => a.type === "Operation") ? scope : within(scope)
        const named = colon(node)
        // :name is the name, as text
        if (named?.length === 1 && isName(named[0])) { return }
        const names = named?.length === 2 ? spelled(named[0]!) : null
        if (names) {
          walk(named![1]!, local)
          for (const name of names) { bind(name, scope, node.origin.end, undefined, isName(named![0])) }
          return
        }
        walk(operator, scope)
        for (const a of argNodes) { walk(a, local) }
        return
      }
      // a quoted program is drawn, not run; numbers and text read no name
      default: return
    }
  }
  for (const block of blocksOf(source)) {
    if (block.kind !== "code") { continue }
    line = block.from
    const tree = parsedOnce(block.source)
    if (tree.type !== "Error") { walk(tree, top) }
  }
  const reads: [Spot, number][] = []
  for (const { name, at, scope } of uses) {
    const here = order(at[0], at[1])
    let later = false
    for (let s: NameScope | null = scope; s; later ||= s.runs, s = s.up) {
      const all = s.bound.get(name)
      const found = all?.findLast((b) => b.from <= here) ?? (later ? all?.find((b) => b.from > here) : undefined)
      if (found) { reads.push([at, found.i]); break }
    }
  }
  return { bound, reads }
}
const receive = (m: ToWorker) => {
  if (running && m.t !== "code" && m.t !== "cells" && m.t !== "parse") { waiting.push(m); return }
  switch (m.t) {
    case "code": {
      source = m.source
      scheduleRun()
      return
    }
    case "cells": {
      // another program is no edit of the last one: it starts with none of its cells
      if (m.opened !== opened) { opened = m.opened; lastScope = null; forgetModules() }
      sent = m.sent
      source = m.sources
      scheduleRun()
      return
    }
    case "parse": {
      const d = documentHash(m.source)
      post({ t: "parsed", d, errors: errorsOf(m.source).map(({ message, start, end }) => ({ message, o: { s: [start.line, start.column], e: [end.line, end.column], d } as Where })), ...namesOfText(m.source) })
      return
    }
    case "set": {
      const live = lives.get(m.id)
      if (!live) {
        if (typeof m.value === "object" && !Array.isArray(m.value)) { m.value.close() }
        return
      }
      // answered whether or not the write can be made: the page stops showing its own
      // value once it hears back
      live.ack = m.seq
      markDirty(live)
      const value = fromPage(m.value)
      let written: Value = null
      try {
        written = SignalUpdate(live.target, value)
      } catch (e) {
        written = asError(e)
      }
      // a computed value can't be set: the editor says so where it is computed
      if (written instanceof Error) { warn(written, getOrigin(live.target)); sendWarnings() }
      return
    }
    case "call": {
      // a press is an occurrence; what fails in it is marked where its code is
      const fn = callbacks.get(m.id)?.fn
      const result = fn && occurrence(() => fn())
      if (result instanceof Error) { warn(result, getOrigin(fn)); sendWarnings() }
      return
    }
    case "drop": {
      // what the page shows no more stops, and is let go of
      const live = lives.get(m.id), callback = callbacks.get(m.id)
      if (live && (live.refs -= m.count) <= 0) { lives.delete(m.id); dirty.delete(live) }
      if (callback && (callback.refs -= m.count) <= 0) { callbacks.delete(m.id) }
      pictures.delete(m.id)
      return
    }
    case "frame": {
      receiveFrame(m.id, { bitmap: m.bitmap, samples: m.samples })
      post({ t: "took", id: m.id })
      return
    }
    case "canvas": { painter.attach(m.slot, m.canvas); return }
    case "canvasGone": { painter.detach(m.slot); return }
    case "paint": {
      // the canvas's box, from units to the display's pixels
      const picture = pictures.get(m.id), D = densityNow()
      if (!picture) { return }
      painter.paint(m.slot, picture, [m.size[0] * D, m.size[1] * D]).then(
        () => { if (dirty.size) { flush() } },
        (e) => { post({ t: "tensor", id: m.id, error: asError(e).message }) },
      )
      return
    }
    case "drawn": {
      // the page answers once a frame, so the next batch can go now
      pageDrawing = false
      flush()
      return
    }
    case "density": {
      // a picture drawn in units follows it, and the page paints its canvases again
      if (m.value !== densityNow()) { density.value = TensorScalarLive(m.value) }
      return
    }
    case "ask": {
      const began = performance.now()
      let evaluated = 0
      const tell = (answer: { shape?: number[], values?: Float32Array, error?: string }) =>
        post({ t: "told", id: m.id, ...answer, took: [evaluated, performance.now() - began - evaluated] }, answer.values ? [answer.values.buffer as ArrayBuffer] : [])
      try {
        own ??= createScope()
        for (const [name, value] of Object.entries(m.given)) { own[name] = given(value) }
        let value = evaluateProgram(CodeParse(m.source), own)
        while (value instanceof Signal) { value = value.value as Value }
        evaluated = performance.now() - began
        if (value instanceof Error) { throw value }
        if (!(value instanceof engine.Tensor)) { tell({}); return }
        const shape = [...value.shape]
        value.read().then((data) => tell({ shape, values: data.slice() }), (e) => tell({ error: asError(e).message }))
      } catch (e) {
        tell({ error: asError(e).message })
      }
      return
    }
    case "sampleRate": {
      sampleRateKnown = true
      if (m.value === sampleRate) { return }
      sampleRate = m.value
      if (sampleRateRead) { scheduleRun() }
      return
    }
  }
}

// a file given without the web: a test's, read from the checkout
export const giveFile = (address: string, text: string): void => { files.set(address, text); parsed.delete(address) }
export { forgetModules }
export { SITE }
export { namesOfText }
export const startHost = (postMessage: Post): ((message: ToWorker) => void) => {
  post = postMessage
  const gpu = engine.engineGpu()
  painter = gpu ? new GpuPainter(gpu.device) : new CpuPainter()
  setCodeNodePrinter((node) => new CodeTree(node) as unknown as Value)
  extendEnvironment({
    Documentation: Text(Documentation),
    Examples: Object.entries(EXAMPLES), // every example, a (name, source) pair
    CodePrint,
    Button, Center, Checkbox, Grid, ImageUpload, Layers, MousePosition, Point2D, Pointer, Trail, Slider, Scrubber, Table,
    Text, TextEditor, Code, CodeEditor,
    Fetch, LoadSafeTensorFromURL, LoadTensorFromImageUrl, Camera, Microphone, MicrophoneSpectrum, SampleRate, Time,
    Print, PrettyPrint,
  } as Record<string, Value>)
  // The Tour is Fluent source: each read builds a fresh one in a fresh scope, so every
  // evaluation gets its own live tour. Non-enumerable, so listing the environment never
  // builds one: it is named with its card instead.
  Object.defineProperty(DefaultEnvironment, "Tour", {
    get: () => CodeEvaluate.call(createScope(), TOUR_SOURCE),
    enumerable: false,
    configurable: true,
  })
  // every name in the environment, with its doc card – for hover and completion on the page
  const scope = createScope(), names: [string, string, Doc | null][] = [["Tour", "Tour", { doc: "The Fluent tour: from 1 + 2 to a value that learns." }]]
  seeing = scope as unknown as typeof seeing
  // the color table, decoded once
  engine.materialize([scope["DrawViridisTable"] as engine.Tensor])
  // a value bound under several names – √ and root, # and length – lists the others on its card
  const namesOf = new Map<unknown, string[]>()
  for (const key in scope) {
    const value = scope[key]
    if (typeof value === "function") { namesOf.set(value, [...(namesOf.get(value) ?? []), key]) }
  }
  for (const key in scope) {
    const value = scope[key], meta = typeof value === "function" ? getMeta(value) : {}, doc = docOf(value)
    const also = namesOf.get(value)?.filter((name) => name !== key)
    names.push([key, meta.signature ?? (typeof value === "function" ? "function" : String(value).slice(0, 50)), doc ? { ...doc, ...(also?.length && { also }) } : null])
  }
  post({ t: "ready", names })
  return receive
}
