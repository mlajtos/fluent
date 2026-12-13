// MARK: Setup

/*

1. clone the repo: `git clone https://github.com/mlajtos/fluent.git`
2. install dependencies: `cd fluent && bun install`
3. start the development server: `bun dev`
4. open `http://localhost:3000/?code=RG9jdW1lbnRhdGlvbg` in your browser
5. edit `language.ts` and `prelude.fluent` to modify the language; the IDE is
   `host.ts` (the worker: evaluation, widgets, sources) and `client.tsx` (this
   file: the page, drawing what the worker describes)
6. share your changes with others

*/

/*

# TODO

## Features

- `Canvas` UI component for rapid tensor creation
  - draw pixels to create image tensors
- `Curve` UI component for interactive function definition
  - same UI as for easing curves in animation tools
- `ImageUpload` should survive code changes (image is lost on re-evaluation)
- syntax tree literals:
  - syntax for symbol literal – `symbol`
  - string interpolation
    - "Hello `user`!"
  - use syntax tree literals for macros / metaprogramming
    - https://rosettacode.org/wiki/Metaprogramming
- more economical syntax for tensors:
  - `[1 2 3]` instead of `[1, 2, 3]`
  - `[[1 2] [3 4]]` instead of `[[1, 2], [3, 4]]`
  - `[1 2, 3 4]` for 2D matrices
  - `[1 (1 + 1) 3]` for expressions
    - brackets `()` would expect a single expression
    - `[1 fn() 3]` – not allowed
    - `[1 (fn()) 3]` – allowed

## Other

- https://ceur-ws.org/Vol-1785/M2.pdf
  - may be relevant
- https://medium.com/data-science/why-not-mse-as-a-loss-function-for-logistic-regression-589816b5e03c
  - might be good demo example
- https://einx.readthedocs.io/en/stable/faq/universal.html
  - think about benefits of alternative universal notation
- https://arxiv.org/pdf/2303.15784
  - ideograph – inspiration for visualization of syntax tree
- https://github.com/Rogue-Frontier/Oblivia
  - APL+JS hybrid language
- https://maggieappleton.com/learnable-programming/
- effective fluent?
  - https://github.com/vahidk/EffectivePyTorch
- JAX autodiff resources
  - https://docs.jax.dev/en/latest/notebooks/autodiff_cookbook.html
  - https://docs.jax.dev/en/latest/autodidax.html
- https://docs.google.com/presentation/d/1m16fO-oKQM_J6G4LZNNJ64kXTurS_T6eU5dcz_3n8XM/edit?slide=id.g361713f9018_1_65#slide=id.g361713f9018_1_65
- Can Tensor Programming Be Liberated from the Fortran Data Paradigm? -- Conal Elliott
  - https://www.youtube.com/watch?v=oaIMMclGuog
- fancy signals
  - https://www.npmjs.com/package/@preact-signals/utils
  - https://rodydavis.com/posts/async-preact-signal
- https://github.com/naver/lispe/wiki/5.3-A-la-APL
  - lispE with APL-like operators
- https://tinyapl.rubenverg.com/docs/info/combinators
  - combinators with diagrams
- https://github.com/aburjg/k.py
  - K golfed in Python

*/

// MARK: Imports

import { signal, computed, effect, batch } from "@preact/signals-core"
import {
  tensorView, labelled, heatScale, numberText, documentHash, identifierRegexp, numberRegexp, numberRules, stringRegexp, operatorRegexp, delimiterRegexp, wordRegexp,
  connect, mirrors, payloads, root, update, write, call, told, cellsBefore,
  type Binding, type Desc, type Doc, type SourceKind, type Spot, type ToPage, type ToWorker, type Tree as SyntaxTree, type Where,
} from "./protocol"
import { EXAMPLES } from "./examples"
import { COURSE } from "./course/index"
import { LAIK } from "./examples/math-for-layman-iverson-sk/index"
import { ADVENT_DAYS } from "./examples/advent-of-code-2026/index"
import { blocksOf, codeOf, notesOf, sourcesOf, type NotebookCell } from "./notebook"
import { useSignals } from "@preact/signals-react/runtime"
import { ErrorBoundary } from "react-error-boundary"
import { useEffect, useLayoutEffect, type CSSProperties, type JSX, memo, useMemo, useRef, useState } from "react"
import { createRoot } from "react-dom/client"
import { type OnMount, Editor, loader } from "@monaco-editor/react"
import * as monaco from "monaco-editor"
import { type editor } from "monaco-editor"
// @ts-ignore
import { renderMarkdown } from "monaco-editor/esm/vs/base/browser/markdownRenderer.js"
// @ts-ignore
import { IQuickInputService } from "monaco-editor/esm/vs/platform/quickinput/common/quickInput"
// @ts-ignore
import { QuickInputController } from "monaco-editor/esm/vs/platform/quickinput/browser/quickInputController.js"
import dedent from "ts-dedent"
import { Base64 } from "js-base64"
import "./index.css"
import { parsed as parsedOnPage } from "./ink"
import { Canvas } from "./canvas"
import { Copybook } from "./copybook"
import { Hand } from "./hand"

// The workers' scripts: a build names them by their content (build.ts), the dev server by
// their purpose
declare const MONACO_WORKER: string, FLUENT_WORKER: string
const startWorker = (name: string) => new Worker(new URL(name, document.baseURI), { type: "module" })
;(globalThis as { MonacoEnvironment?: typeof MonacoEnvironment }).MonacoEnvironment = {
  getWorker: () => startWorker(typeof MONACO_WORKER === "string" ? MONACO_WORKER : "monaco.worker.js"),
}

// In Safari, Monaco's clipboard service hands ClipboardItem a promise on every click
// and keypress, then cancels it on the next one, with nothing handling the
// rejection. A ClipboardItem here handles the promises it is given; the clipboard
// still receives them unchanged.
if (typeof ClipboardItem === "function") {
  const Native = ClipboardItem
  ;(globalThis as { ClipboardItem: typeof ClipboardItem }).ClipboardItem = class extends Native {
    constructor(items: Record<string, string | Blob | PromiseLike<string | Blob>>, options?: ClipboardItemOptions) {
      for (const item of Object.values(items)) { if (item instanceof Promise) { item.catch(() => { }) } }
      super(items, options)
    }
  }
}

// @monaco-editor/react uses the bundled monaco-editor, not a CDN copy
loader.config({ monaco })

// MARK: Worker
// The program runs in a worker (worker.ts): the engine, the GPU and every value live
// there. The page draws descriptions of values (protocol.ts), writes back through ids,
// and streams the camera, the microphone and the pointer in.

const environmentNames = signal(new Map<string, { detail: string, doc: Doc | null }>())
// what the program's names hold after its last run
const programNames = signal(new Map<string, { held: string, params: string | null, doc: Doc | null }>())

// The display's pixels a CSS pixel: the worker draws pictures at it, and hears of each change
// – a move to another screen, a zoom
const density = signal(devicePixelRatio)
const watchDensity = () => matchMedia(`(resolution: ${devicePixelRatio}dppx)`).addEventListener("change", () => {
  density.value = devicePixelRatio
  toWorker({ t: "density", value: devicePixelRatio })
  watchDensity()
}, { once: true })
watchDensity()

// A hot update starts a fresh evaluator and stops the old one's sources; so does a lost GPU
const hot = globalThis as { __fluentWorker?: Worker, __fluentSources?: Map<number, () => void> }
const pageSources = hot.__fluentSources ??= new Map()
let worker: Worker
const spawn = () => {
  hot.__fluentWorker?.terminate()
  for (const stop of pageSources.values()) { stop() }
  pageSources.clear()
  worker = hot.__fluentWorker = startWorker(typeof FLUENT_WORKER === "string" ? FLUENT_WORKER : "fluent.worker.js")
  toWorker({ t: "density", value: density.peek() })
  worker.onmessage = receive
  worker.onerror = (e) => { showError(`The evaluator stopped: ${e.message || "it failed to start"}`) }
  // a batch is drawn by the next frame
  connect(toWorker, (answer) => requestAnimationFrame(answer))
}
const toWorker = (message: ToWorker, transfer: Transferable[] = []) => worker.postMessage(message, transfer)
const showError = (message: string) => { root.desc.value = { k: "error", chain: [{ message }] } }

// what a worker sent after it was replaced names nothing here
function receive({ data: m, target }: MessageEvent<ToPage>) {
  if (target !== worker) { return }
  switch (m.t) {
    case "ready": {
      environmentNames.value = new Map(m.names.map(([name, detail, doc]) => [name, { detail, doc }]))
      return
    }
    case "parsed": { showParseErrors(m); keepNames(m); parsedOnPage(m); return }
    case "names": { programNames.value = new Map(m.names.map(([name, held, params, doc]) => [name, { held, params, doc }])); return }
    case "warnings": { showWarnings(m); return }
    case "lives": case "tensor": {
      // the program's value says which program it is of, as it is shown
      batch(() => { if (m.t === "lives" && m.lives.some((l) => l.id === 0)) { valued.value = m.opened; valuesOf(m.sent) } update(m) })
      return
    }
    case "told": { told(m); return }
    case "source": { startSource(m.id, m.kind, m.size, m.fps); return }
    case "stop": { pageSources.get(m.id)?.(); pageSources.delete(m.id); return }
    case "took": { taking.delete(m.id); return }
    case "needSampleRate": { toWorker({ t: "sampleRate", value: sampleRate() }); return }
    case "lost": {
      // the GPU took the values with it: another worker runs the program again
      spawn()
      showError(`The GPU was lost: ${m.message}. Starting again…`)
      sendProgram()
      return
    }
  }
}
spawn()

// What a description shows now – through live values to their current value. Reading it
// in a component subscribes the component.
const resolve = (d: Desc | undefined): Desc | undefined => {
  for (let i = 0; d?.k === "live" && i < 64; i++) { d = mirrors.get(d.id)?.desc.value }
  return d
}
const payloadOf = (d: Desc | undefined): Float32Array | undefined => {
  const p = d?.k === "tensor" ? payloads.get(d.id)?.value : undefined
  return typeof p === "string" ? undefined : p
}
const numberOf = (d: Desc | undefined): number | undefined => payloadOf(resolve(d))?.[0]
const textOf = (d: Desc | undefined): string | undefined => {
  const r = resolve(d)
  return r?.k === "string" ? r.v : undefined
}

// A control bound to a live value shows its own write until the worker has answered it,
// then the worker's value
const useBound = (target: Desc | undefined) => {
  const id = target?.k === "live" ? target.id : undefined
  const mirror = id === undefined ? undefined : mirrors.get(id)
  const local = mirror?.local.value
  return {
    remote: resolve(target),
    local: mirror && mirror.ack < mirror.sent ? local : undefined,
    write: (value: number | number[] | string | ImageBitmap) => { if (id !== undefined) { write(id, value) } },
  }
}
const useText = (target: Desc | undefined) => {
  const { remote, local, write } = useBound(target)
  return { text: (local as string | undefined) ?? (remote?.k === "string" ? remote.v : ""), write }
}

// The audio hardware's sample rate, read once
let knownSampleRate: number | undefined
const sampleRate = (): number => knownSampleRate ??= (() => {
  const context = new AudioContext(), rate = context.sampleRate
  context.close()
  return rate
})()

// The camera, the microphone, the pointer: the worker asks for a source, and the page
// streams its frames there – one per display frame at most, and none while the worker
// has yet to take the last
const taking = new Set<number>()
const startSource = (id: number, kind: SourceKind, size: number[], fps = 30) => {
  let active = true
  const cleanups: (() => void)[] = []
  pageSources.set(id, () => { active = false; taking.delete(id); cleanups.forEach((f) => f()) })
  const everyFrame = (f: (now: number) => void) => {
    const tick = (now: number) => {
      if (!active) { return }
      if (!taking.has(id)) { f(now) }
      requestAnimationFrame(tick)
    }
    requestAnimationFrame(tick)
  }
  const send = (frame: { bitmap?: ImageBitmap, samples?: Float32Array }) => {
    taking.add(id)
    toWorker({ t: "frame", id, ...frame }, frame.bitmap ? [frame.bitmap] : [frame.samples!.buffer as ArrayBuffer])
  }
  // a device granted after the source stopped is released at once
  const media = (constraints: MediaStreamConstraints, use: (stream: MediaStream) => void) =>
    navigator.mediaDevices.getUserMedia(constraints).then((stream) => {
      const stop = () => stream.getTracks().forEach((track) => track.stop())
      if (!active) { stop(); return }
      cleanups.push(stop)
      use(stream)
    }).catch((err) => console.error(`${kind} access denied:`, err))

  if (kind === "pointer") {
    // normalized to the viewport, 0–1
    let latest: Float32Array | null = null
    const onMove = (e: PointerEvent) => { latest = Float32Array.of(e.clientX / window.innerWidth, e.clientY / window.innerHeight) }
    window.addEventListener("pointermove", onMove)
    cleanups.push(() => window.removeEventListener("pointermove", onMove))
    everyFrame(() => {
      if (!latest) { return }
      send({ samples: latest })
      latest = null
    })
    return
  }

  if (kind === "camera") {
    const [width, height] = size
    const video = Object.assign(document.createElement("video"), { autoplay: true, playsInline: true })
    media({ video: { width, height } }, (stream) => {
      video.srcObject = stream
      video.onloadedmetadata = () => video.play()
    })
    cleanups.push(() => { video.srcObject = null })
    let last = 0, grabbing = false
    everyFrame((now) => {
      if (grabbing || now - last < 1000 / fps || video.readyState !== video.HAVE_ENOUGH_DATA) { return }
      last = now
      grabbing = true
      createImageBitmap(video).then((bitmap) => {
        grabbing = false
        if (active) { send({ bitmap }) } else { bitmap.close() }
      }, () => { grabbing = false })
    })
    return
  }

  // the microphone: its waveform, or its spectrum normalized to 0–1
  const [n = 1024] = size
  let analyser: AnalyserNode | null = null
  media({ audio: true }, (stream) => {
    const context = new AudioContext()
    cleanups.push(() => context.close())
    analyser = context.createAnalyser()
    analyser.fftSize = n * 2
    if (kind === "spectrum") { analyser.smoothingTimeConstant = 0.8 }
    context.createMediaStreamSource(stream).connect(analyser)
  })
  const bytes = new Uint8Array(n)
  everyFrame(() => {
    if (!analyser) { return }
    const samples = new Float32Array(n)
    if (kind === "microphone") {
      analyser.getFloatTimeDomainData(samples)
    } else {
      analyser.getByteFrequencyData(bytes)
      for (let i = 0; i < n; i++) { samples[i] = bytes[i]! / 255 }
    }
    send({ samples })
  })
}

// MARK: Colors and prose

const tokenColors = {
  number: "0A81EF",
  identifier: "30CD50",
  operator: "F238E3",
  string: "D8D8D8",
  delimiter: "F94C4A",
  comment: "8C8C8C",
}
// Python shown beside Fluent, in the colors editors give Python: the two read apart
const pythonColors = {
  comment: "6A9955",
  string: "CE9178",
  number: "B5CEA8",
  keyword: "C586C0",
  function: "DCDCAA",
  variable: "9CDCFE",
  operator: "D4D4D4",
  delimiter: "D4D4D4",
}
// brackets take the editor's bracket pair colors by how deep they stand, each kind counted
// on its own: the tokenizer gives them too, so code in a card or in prose matches the editor
const BRACKET_COLORS = ["FFD700", "DA70D6", "179FFF"]
const COLORS: editor.ITokenThemeRule[] = [
  ...Object.entries(tokenColors).map(([token, foreground]) => ({ token, foreground })),
  ...BRACKET_COLORS.map((foreground, depth) => ({ token: `bracket.${depth}`, foreground })),
  ...Object.entries(pythonColors).map(([token, foreground]) => ({ token: `${token}.py`, foreground })),
  { token: "comment.md", foreground: "7F7F7F" },
  { token: "keyword.md", foreground: "7F7F7F" },
]

// a syntax tree node's label, colored as the editor colors the token it starts with
const TOKEN_KINDS = ([[numberRegexp, "number"], [stringRegexp, "string"], [identifierRegexp, "identifier"], [operatorRegexp, "operator"]] as const)
  .map(([pattern, kind]) => [new RegExp(`^(?:${pattern.source})`, pattern.flags), kind] as const)
const colorOf = (label: string): string => {
  const kind = TOKEN_KINDS.find(([pattern]) => pattern.test(label))?.[1]
  return kind ? `#${tokenColors[kind]}` : "#D4D4D4"
}

// the color the editor gives a token of this type – a bracket by its depth
const tokenColor = (type: string | undefined): string => {
  const [kind, depth] = (type ?? "").split(".")
  return `#${kind === "bracket" ? BRACKET_COLORS[Number(depth)] : tokenColors[kind as keyof typeof tokenColors] ?? tokenColors.string}`
}

// each character of a line of Fluent in the color the editor gives it
const colorsOf = (text: string): string[] => {
  const tokens = monaco.editor.tokenize(text, "fluent")[0] ?? []
  return Array.from({ length: text.length }, (_, at) => tokenColor(tokens.findLast(({ offset }) => offset <= at)?.type))
}

const StringSerialize = (s: string) => Base64.encodeURI(s)
const StringDeserialize = (s: string) => Base64.decode(s)

// Fluent in prose, colored as the editor colors it: a block in its own div, an inline
// `code` on its line
const colorize = (text: string) => monaco.editor.colorize(text, "fluent", {})
const colorizeBlock = async (language: string, value: string) => {
  const e = document.createElement("div")
  e.className = "overflow-hidden"
  e.style.fontFamily = "monospace"
  // Python by the tokenizer below: Monaco's own loads late and names fewer kinds
  try { e.innerHTML = await monaco.editor.colorize(value, language === "python" ? PYTHON : language, {}) } catch { e.textContent = value }
  return e
}

// Monaco's markdown renderer refuses relative link targets ("?example=lenia")
// and renders them as plain text. Smuggle them through as an absolute URL on
// a sentinel origin, then rewrite the rendered hrefs back to relative – so
// prose can link into the playground ([gallery](?example=lenia)).
const RELATIVE_LINK_SENTINEL = "https://fluent-relative.internal/"

const convertTextToHTML = async (value: string) => {
  const renderable = value.replace(/\]\((\?[^)\s]+)\)/g, (_, query) => `](${RELATIVE_LINK_SENTINEL}${query})`)
  const element = (await renderMarkdown({ value: renderable }, { codeBlockRenderer: colorizeBlock })).element as HTMLElement
  for (const a of element.querySelectorAll("a")) {
    // the renderer leaves href empty and expects an action handler to run
    // data-href – prose wants real navigation
    const href = a.getAttribute("href") || a.getAttribute("data-href")
    if (!href) { continue }
    const relative = href.startsWith(RELATIVE_LINK_SENTINEL) ? new URL(href).search : null
    a.setAttribute("href", relative ?? href)
    if (relative) { a.setAttribute("title", relative) }
  }
  // a single paragraph is unwrapped, so one line of text sits inline
  const only = element.children[0]
  if (element.children.length === 1 && only?.tagName === "P") { only.replaceWith(...only.childNodes) }
  await Promise.all([...element.querySelectorAll("code:not(.code code)")].map(async (code) => {
    if (!code.textContent) { return }
    try {
      // colorize wraps its lines in divs: take the first one's content, without breaks
      const temp = document.createElement("div")
      temp.innerHTML = await colorize(code.textContent)
      code.innerHTML = (temp.querySelector("div")?.innerHTML ?? temp.innerHTML).replace(/<br\/?>/g, "")
    } catch { /* the plain text stays */ }
  }))
  return element
}

// MARK: Widgets
// What the program's widget values draw as. A widget binds to live values by id: it
// shows them, and its edits go back to the worker.

type UIDesc = Extract<Desc, { k: "ui" }>
type TensorDesc = Extract<Desc, { k: "tensor" }>

// Markdown, rendered off the page's critical path: the previous rendering stays until
// the new one is ready
const Markdown = ({ text }: { text: string }) => {
  const ref = useRef<HTMLDivElement>(null)
  useEffect(() => {
    let current = true
    convertTextToHTML(text).then((element) => { if (current) { ref.current?.replaceChildren(element) } })
    return () => { current = false }
  }, [text])
  return <div className="prose prose-neutral prose-invert font-sans"><div ref={ref}></div></div>
}

const TextView = ({ d }: { d: UIDesc }) => {
  useSignals()
  return <Markdown text={textOf(d.slots.text) ?? ""} />
}

const ButtonView = ({ d }: { d: UIDesc }) => {
  useSignals()
  const action = d.slots.onClick?.k === "callback" ? d.slots.onClick.id : undefined
  return (
    <button
      className="bg-neutral-900 hover:bg-neutral-800 active:bg-neutral-700 rounded-xl border border-neutral-400 hover:border-neutral-300 active:border-neutral-200 disabled:border-neutral-800 disabled:cursor-not-allowed p-2 overflow-hidden"
      onClick={action === undefined ? undefined : () => call(action)} disabled={action === undefined}
    >
      {textOf(d.slots.label) ?? "Button"}
    </button>
  )
}

// read-only while `enabled` is falsy – readOnly, not disabled: the text stays selectable
// and the same <textarea> reconciles in place, so cursor and scroll survive
const TextEditorView = ({ d }: { d: UIDesc }) => {
  useSignals()
  const { text, write } = useText(d.slots.target)
  const on = d.slots.enabled === undefined || (numberOf(d.slots.enabled) ?? 1) >= 0.5
  return (
    <div className="grid">
      <textarea
        value={text}
        readOnly={!on}
        title={on ? undefined : "read-only while training"}
        onChange={(e) => { if (on) { write(e.target.value) } }}
        className={`block bg-neutral-800 focus:bg-neutral-900 rounded-xl border border-neutral-600 hover:border-neutral-500 focus:border-neutral-300 outline-none p-2 field-sizing-content ${on ? "" : "opacity-50 cursor-not-allowed"}`}
        // @ts-ignore
        style={{ fieldSizing: "content" }}
        rows={1}
      />
    </div>
  )
}

// the last value seen, while a newer one is read off the GPU
const useNumber = (target: Desc | undefined) => {
  const { remote, local, write } = useBound(target)
  const last = useRef(0)
  const value = (local as number | undefined) ?? numberOf(remote)
  if (value !== undefined) { last.current = value }
  return { value: last.current, write }
}

const SliderView = ({ d }: { d: UIDesc }) => {
  useSignals()
  const { value, write } = useNumber(d.slots.target)
  return (
    <div className="grid">
      <input
        type="range" aria-label="Slider" min={0} max={1} step={0.01} value={value}
        onChange={(e) => write(parseFloat(e.target.value))}
        className="bg-neutral-900 focus:bg-neutral-800 rounded-xl border border-neutral-800 hover:border-neutral-700 focus:border-neutral-600 outline-none p-2 w-full h-2 cursor-pointer dark:bg-gray-700 place-self-center"
      />
    </div>
  )
}

const CheckboxView = ({ d }: { d: UIDesc }) => {
  useSignals()
  const { value, write } = useNumber(d.slots.target)
  return (
    <input
      type="checkbox" aria-label="Checkbox" checked={value >= 0.5}
      onChange={(e) => write(e.target.checked ? 1 : 0)}
      className="w-5 h-5 accent-white cursor-pointer place-self-start"
    />
  )
}

// a number you drag sideways, `step` per 10 pixels, or step with the arrow keys – no further
// than its ends, when it has them
const ScrubberView = ({ d }: { d: UIDesc }) => {
  useSignals()
  const { step, decimals, lo = -Infinity, hi = Infinity } = d.props as { step: number, decimals: number, lo?: number, hi?: number }
  const { value, write } = useNumber(d.slots.target)
  const set = (v: number) => write(Math.min(hi, Math.max(lo, Math.round(v * 10 ** decimals) / 10 ** decimals)))
  const onPointerDown = (e: React.PointerEvent<HTMLSpanElement>) => {
    e.preventDefault()
    const startX = e.clientX, startValue = value
    const onMove = (me: PointerEvent) => set(startValue + (me.clientX - startX) * step * 0.1)
    const onUp = () => {
      window.removeEventListener("pointermove", onMove)
      window.removeEventListener("pointerup", onUp)
    }
    window.addEventListener("pointermove", onMove)
    window.addEventListener("pointerup", onUp)
  }
  const onKeyDown = (e: React.KeyboardEvent) => {
    const by = ({ ArrowRight: 1, ArrowUp: 1, ArrowLeft: -1, ArrowDown: -1 } as Record<string, number>)[e.key]
    if (by) { e.preventDefault(); set(value + by * step) }
  }
  return (
    <span
      role="slider" tabIndex={0} aria-label="Scrubber" aria-valuenow={value} aria-valuemin={Number.isFinite(lo) ? lo : undefined} aria-valuemax={Number.isFinite(hi) ? hi : undefined}
      style={{ color: `#${tokenColors.number}`, cursor: "ew-resize", userSelect: "none" }}
      onPointerDown={onPointerDown} onKeyDown={onKeyDown}
    >
      {numberText(value)}
    </span>
  )
}

// Drag & drop works even where native file dialogs are unavailable (embedded webviews)
const ImageUploadView = ({ d }: { d: UIDesc }) => {
  const { write } = useBound(d.slots.target)
  const input = useRef<HTMLInputElement>(null)
  const load = async (file: File | null | undefined) => {
    if (file?.type.startsWith("image")) { write(await createImageBitmap(file)) }
  }
  return (
    <>
      <button
        type="button"
        className="text-sm text-neutral-400 hover:text-neutral-200 border border-dashed border-neutral-600 hover:border-neutral-400 rounded-xl p-3 text-center cursor-pointer select-none"
        onClick={() => input.current?.click()}
        onDragOver={(e) => { e.preventDefault() }}
        onDrop={(e) => { e.preventDefault(); load(e.dataTransfer.files?.[0]) }}
      >
        drop an image here – or click to choose
      </button>
      <input ref={input} type="file" accept="image/*" className="hidden" onChange={(e) => load(e.target.files?.[0])} />
    </>
  )
}

// Lists flatten into cells, and a live list re-renders its cells as it changes
const flattenCells = (ds: Desc[]): Desc[] => ds.flatMap((d) => {
  if (d.k === "list") { return flattenCells(d.items) }
  const now = d.k === "live" ? resolve(d) : undefined
  return now?.k === "list" ? flattenCells(now.items) : [d]
})

// Without a row template, rows hug their content (content-start) instead of sharing the
// panel's spare height, and auto-rows-max keeps a tall page of cells from being crushed
// to slivers when it overflows – the grid scrolls instead.
const GridView = ({ d }: { d: UIDesc }) => {
  useSignals()
  const { columns, rows } = d.props as { columns: string, rows: string }
  return (
    <div className={`grid gap-2 overflow-scroll h-full ${rows ? "" : "content-start auto-rows-max"}`} style={{ gridTemplateColumns: columns, gridTemplateRows: rows }}>
      {flattenCells(d.children).map((cell, i) => <div key={i} className="contents"><Cell d={cell} /></div>)}
    </div>
  )
}

// A table: a matrix's numbers or rows of any values, a number right-aligned and whole on
// hover, the headings set apart by thin rules. A wide table scrolls.
type Item = Desc | number | undefined
const TableItem = ({ d, head }: { d: Item, head?: string }) => {
  const n = typeof d === "number" ? d : d?.k === "tensor" && !d.shape.length ? payloadOf(d)?.[0] : undefined
  return (
    <div className={`px-2 py-0.5 ${n === undefined ? "" : "text-right"} ${head ?? ""}`} style={head || n === undefined ? undefined : { color: `#${tokenColors.number}` }} title={n === undefined ? undefined : numberText(n)}>
      {n !== undefined ? numberText(n, 6) : d === undefined || typeof d === "number" ? "" : d.k === "string" ? d.v : <Cell d={d} />}
    </div>
  )
}
const TableView = ({ d }: { d: UIDesc }) => {
  useSignals()
  const itemsOf = (x?: Desc) => { const r = resolve(x); return r?.k === "list" ? r.items : undefined }
  const v = resolve(d.slots.values), rows = itemsOf(d.slots.rows), columns = itemsOf(d.slots.columns)
  const p = v?.k === "tensor" ? payloads.get(v.id)?.value : undefined
  if (typeof p === "string") { return <ErrorView d={{ k: "error", chain: [{ message: p }] }} /> }
  const [r = 1, c = 1] = v?.k !== "tensor" ? [] : v.shape.length === 2 ? v.shape : [1, v.shape[0] ?? 1]
  const body: Item[][] = v?.k === "tensor" ? Array.from({ length: r }, (_, i) => Array.from({ length: c }, (_, j) => p?.[i * c + j]))
    : v?.k === "list" ? v.items.map((row) => itemsOf(row) ?? [row]) : [[v]]
  const width = Math.max(columns?.length ?? 0, ...body.map((row) => row.length)), head = "text-neutral-400 border-neutral-600"
  return (
    <div className="overflow-x-auto">
      <div className="inline-grid tabular-nums" style={{ gridTemplateColumns: `repeat(${width + (rows ? 1 : 0)}, auto)` }} data-testid="table">
        {columns && [...(rows ? [<div key="corner" className={`${head} border-b border-r`} />] : []), ...columns.map((h, j) => <TableItem key={`h${j}`} d={h} head={`${head} border-b`} />)]}
        {body.flatMap((row, i) => [...(rows ? [<TableItem key={`r${i}`} d={rows[i]} head={`${head} border-r`} />] : []), ...Array.from({ length: width }, (_, j) => <TableItem key={`${i},${j}`} d={row[j]} />)])}
      </div>
    </div>
  )
}

// Grid cells default to top-left, which reads wrong for headers and captions
const CenterView = ({ d }: { d: UIDesc }) => (
  <div className="grid place-items-center text-center h-full">
    {d.children[0] && <Cell d={d.children[0]} />}
  </div>
)

// Overlays must not eat pointer events, or the topmost layer swallows every click;
// interactive children (a Point2D's dot) re-enable them with pointer-events-auto
const LayersView = ({ d }: { d: UIDesc }) => (
  <div className="relative w-fit" data-layers="true">
    {d.children.map((child, i) => (
      <div key={i} className={i === 0 ? "" : "absolute inset-0 pointer-events-none"}><View d={child} /></div>
    ))}
  </div>
)

type PointProps = { x0: number, y0: number, spanX: number, spanY: number, color: string }

const usePoint = (target: Desc | undefined) => {
  const { remote, local, write } = useBound(target)
  const last = useRef<number[]>([0, 0])
  const known = (local as number[] | undefined) ?? (payloadOf(remote) && [...payloadOf(remote)!])
  if (known && known.length >= 2) { last.current = known }
  return { point: last.current as [number, number], write }
}

// A draggable dot; the layer is transparent to pointer events, so several share a stack
const Point2DView = ({ d }: { d: UIDesc }) => {
  useSignals()
  const { x0, y0, spanX, spanY, color } = d.props as PointProps
  const { point: [px, py], write } = usePoint(d.slots.target)
  const place = (event: React.PointerEvent<HTMLDivElement>) => {
    const rect = event.currentTarget.parentElement!.getBoundingClientRect()
    write([x0 + (event.clientX - rect.left) / rect.width * spanX, y0 + (event.clientY - rect.top) / rect.height * spanY])
  }
  // Grab arbitration: the dot whose center is nearest the pointer wins, not the topmost
  // layer (ties go to the earlier layer)
  const grab = (e: React.PointerEvent<HTMLDivElement>) => {
    const distanceTo = (el: Element) => {
      const r = el.getBoundingClientRect()
      return Math.hypot(e.clientX - (r.left + r.width / 2), e.clientY - (r.top + r.height / 2))
    }
    let nearest: Element = e.currentTarget, best = Infinity
    for (const el of e.currentTarget.closest("[data-layers]")?.querySelectorAll("[data-point2d]") ?? []) {
      const distance = distanceTo(el)
      if (distance < best) { best = distance; nearest = el }
    }
    if (nearest === e.currentTarget) { e.currentTarget.setPointerCapture(e.pointerId); return }
    e.stopPropagation()
    nearest.dispatchEvent(new PointerEvent("pointerdown", {
      bubbles: true, clientX: e.clientX, clientY: e.clientY, pointerId: e.pointerId, buttons: e.buttons, isPrimary: true,
    }))
  }
  return (
    <div className="absolute inset-0 pointer-events-none touch-none select-none">
      <div
        data-point2d="true"
        className="absolute pointer-events-auto cursor-grab active:cursor-grabbing"
        style={{
          left: `${(px - x0) / spanX * 100}%`, top: `${(py - y0) / spanY * 100}%`, transform: "translate(-50%, -50%)",
          width: 32, height: 32, display: "grid", placeItems: "center",
        }}
        onPointerDown={grab}
        onPointerMove={(e) => { if (e.buttons) { place(e) } }}
      >
        <div style={{ width: 12, height: 12, borderRadius: 999, background: color, border: "2px solid black", boxShadow: "0 0 6px rgba(0,0,0,0.8)" }} />
      </div>
    </div>
  )
}

// A surface over the layers below it: while a button is held it writes where the pointer is
// into its target, and runs press and release as the button goes down and up. It takes the
// press from the browser, so a drag never lifts the picture under it out as an image.
const PointerView = ({ d }: { d: UIDesc }) => {
  useSignals()
  const { x0, y0, spanX, spanY } = d.props as PointProps
  const { write } = useBound(d.slots.target)
  const callback = (slot?: Desc) => slot?.k === "callback" ? slot.id : undefined
  const press = callback(d.slots.press), release = callback(d.slots.release)
  // write the pointer's place, then run the callback
  const at = (e: React.PointerEvent<HTMLDivElement>, then?: number) => {
    const rect = e.currentTarget.getBoundingClientRect()
    write([x0 + (e.clientX - rect.left) / rect.width * spanX, y0 + (e.clientY - rect.top) / rect.height * spanY])
    if (then !== undefined) { call(then) }
  }
  return (
    <div
      className="absolute inset-0 pointer-events-auto touch-none select-none cursor-grab active:cursor-grabbing [-webkit-user-drag:none]"
      onPointerDown={(e) => {
        e.preventDefault()
        e.currentTarget.setPointerCapture(e.pointerId)
        at(e, press)
      }}
      onPointerMove={(e) => { if (e.buttons) { at(e) } }}
      onPointerUp={(e) => at(e, release)}
      onPointerCancel={(e) => at(e, release)}
      onDragStart={(e) => e.preventDefault()}
    />
  )
}

// The path a point has taken: the last 500 places it was shown at
const TrailView = ({ d }: { d: UIDesc }) => {
  useSignals()
  const { x0, y0, spanX, spanY, color } = d.props as PointProps
  const { point: [px, py] } = usePoint(d.slots.target)
  const points = useRef<string[]>([])
  const here = `${(px - x0) / spanX * 100},${(py - y0) / spanY * 100}`
  if (points.current.at(-1) !== here) {
    points.current.push(here)
    if (points.current.length > 500) { points.current.shift() }
  }
  return (
    <svg className="absolute inset-0 w-full h-full pointer-events-none" viewBox="0 0 100 100" preserveAspectRatio="none">
      <polyline points={points.current.join(" ")} fill="none" stroke={color} strokeOpacity={0.75} strokeWidth={1.5} vectorEffect="non-scaling-stroke" />
    </svg>
  )
}

const CodeWidgetView = ({ d }: { d: UIDesc }) => {
  useSignals()
  const { text, write } = useText(d.slots.source)
  return <CodeView value={text} onChange={write} />
}

const CodeEditorWidgetView = ({ d }: { d: UIDesc }) => {
  useSignals()
  const { text, write } = useText(d.slots.source)
  return <CodeEditorView value={text} onChange={write} auto={d.props.auto === true} />
}

const WIDGETS: Record<string, (p: { d: UIDesc }) => JSX.Element> = {
  Text: TextView, Button: ButtonView, TextEditor: TextEditorView, Slider: SliderView, Checkbox: CheckboxView,
  Scrubber: ScrubberView, ImageUpload: ImageUploadView, Grid: GridView, Table: TableView, Center: CenterView, Layers: LayersView,
  Point2D: Point2DView, Pointer: PointerView, Trail: TrailView, Code: CodeWidgetView, CodeEditor: CodeEditorWidgetView,
  Print: ({ d }) => <Framed d={d.children[0] ?? { k: "null" }} />,
  PrettyPrint: ({ d }) => <View d={d.children[0] ?? { k: "null" }} />,
}

// a widget is keyed by its identity: a different widget at the same place never inherits
// another's mounted state (an editor, a plot)
const WidgetView = ({ d }: { d: UIDesc }) => {
  const Widget = WIDGETS[d.type]
  return Widget ? <Widget key={d.uid} d={d} /> : <div className="text-violet-500">{d.type}</div>
}

// MARK: Syntax trees
// A quoted program draws as one tree per statement, read right to left: a node shares its
// row with its first child, and its trunk runs down the gap to the rest.

const TREE = { fontSize: 14, padX: 8, padY: 3, rowGap: 15, colGap: 24, radius: 5 }
const NODE_HEIGHT = TREE.fontSize * 1.2 + 2 * TREE.padY
const ROW_HEIGHT = NODE_HEIGHT + TREE.rowGap
const nodeWidth = (label: string) => label.length * TREE.fontSize * 0.6 + 2 * TREE.padX

type GridNode = { label: string, row: number, col: number, width: number, origin: Where, children: GridNode[], parent: GridNode | null }

// The keys of the subtree under the hovered node – its nodes get brighter frames and its
// edges brighter strokes. Null when nothing is hovered.
const hoverSubtree = signal<Set<string> | null>(null)

// the app's main editor: the global shortcuts' target, and the main program's document
let mainEditor: editor.IStandaloneCodeEditor | null = null

// Every mounted CodeEditor (the main panel AND embedded cells – tour rooms,
// REPL). An origin names the document it indexes into, so a hover routes
// to the editor whose text IS that document instead of always painting the
// main editor. Disposed editors are pruned lazily on lookup – Editor has no
// unmount callback to hook.
const editorRegistry = new Set<editor.IStandaloneCodeEditor>()
const hoverCollections = new WeakMap<editor.IStandaloneCodeEditor, editor.IEditorDecorationsCollection>()
let hoverTarget: editor.IStandaloneCodeEditor | null = null

// The editors whose text is a document. One the text has moved on from shows none of
// its ranges: better no highlight than the right range in the wrong text.
const editorsShowing = (document: number): editor.IStandaloneCodeEditor[] => [...editorRegistry].filter((ed) => {
  const model = ed.getModel()
  if (!model) { editorRegistry.delete(ed) }
  return model && documentHash(model.getValue()) === document
})
const rangeOf = (o: Where) => ({ startLineNumber: o.s[0], startColumn: o.s[1], endLineNumber: o.e[0], endColumn: o.e[1] })

// A place in one of the program's cells counts lines in that cell; the main editor shows
// the whole program, where the cell starts further down
const inProgram = (origin: Where): Where | null => {
  const cell = blocks.peek().find((b) => b.kind === "code" && documentHash(b.source) === origin.d)
  return cell ? { s: [origin.s[0] + cell.from, origin.s[1]], e: [origin.e[0] + cell.from, origin.e[1]], d: origin.d } : null
}
const setHoverHighlight = (from: Where | null) => {
  const inCell = from && inProgram(from), origin = inCell ?? from
  // an origin without a document is the main program's
  const target = !origin ? null : inCell || origin.d === 0 ? mainEditor : editorsShowing(origin.d)[0] ?? null
  if (hoverTarget && hoverTarget !== target) { hoverCollections.get(hoverTarget)?.set([]) }
  hoverTarget = target
  if (!target || !origin) { return }
  let collection = hoverCollections.get(target)
  if (!collection) { hoverCollections.set(target, collection = target.createDecorationsCollection()) }
  collection.set([{ range: rangeOf(origin), options: { className: "ast-hover-highlight" } }])
}

const markersOf = (list: { message: string, o: Where }[], severity: monaco.MarkerSeverity) =>
  list.map(({ message, o }) => ({ message, severity, ...rangeOf(o) }))
// The worker parses every edit: its errors mark each editor that shows the document
const showParseErrors = ({ d, errors }: Extract<ToPage, { t: "parsed" }>) => {
  for (const ed of editorsShowing(d)) { monaco.editor.setModelMarkers(ed.getModel()!, "fluent-syntax", markersOf(errors, monaco.MarkerSeverity.Error)) }
}
// Its names come with the errors: where each is bound, and which binding each use reads.
// They are kept for the text they were read from; a text that has moved on has none.
const namesIn = new WeakMap<editor.ITextModel, { version: number, bound: Binding[], reads: [Spot, number][] }>()
const keepNames = ({ d, bound, reads }: Extract<ToPage, { t: "parsed" }>) => {
  for (const ed of editorsShowing(d)) { const model = ed.getModel()!; namesIn.set(model, { version: model.getVersionId(), bound, reads }) }
}
const rangeAt = ([line, from, to]: Spot) => new monaco.Range(line, from, line, to)
// the name at a place – the pointer on it, or the cursor at its end – and its binding
const nameAt = (model: editor.ITextModel, position: monaco.Position): { at: monaco.Range, of: Binding } | null => {
  const names = namesIn.get(model)
  if (!names || names.version !== model.getVersionId()) { return null }
  const find = (reach: number) => {
    const on = ([line, from, to]: Spot) => line === position.lineNumber && from <= position.column && position.column < to + reach
    const read = names.reads.find(([at]) => on(at)), of = read ? names.bound[read[1]] : names.bound.find(({ at }) => on(at))
    return of ? { at: rangeAt(read ? read[0] : of.at), of } : null
  }
  return find(0) ?? find(1)
}
// The warnings since the program last ran mark each editor that shows their document
const showWarnings = ({ warnings }: Extract<ToPage, { t: "warnings" }>) => {
  for (const ed of editorRegistry) {
    const model = ed.getModel(), d = model && documentHash(model.getValue())
    if (!model) { continue }
    const here = ed === mainEditor ? warnings.flatMap((w) => { const o = inProgram(w.o); return o ? [{ ...w, o }] : [] }) : warnings.filter(({ o }) => o.d === d)
    monaco.editor.setModelMarkers(model, "fluent-run", markersOf(here, monaco.MarkerSeverity.Warning))
  }
}

// laid out once, re-tinted on hover
function TreeView({ roots }: { roots: SyntaxTree[] }): JSX.Element {
  return useMemo(() => drawTree(roots), [roots])
}

let treeInstance = 0
function drawTree(roots: SyntaxTree[]): JSX.Element {
  const nodes = layoutGrid(roots)
  if (nodes.length === 0) { return <svg /> }
  // columns run right to left from column 1, each as wide as its widest node
  const maxCol = Math.max(...nodes.map((n) => n.col)), maxRow = Math.max(...nodes.map((n) => n.row))
  const colWidth = Array<number>(maxCol + 1).fill(0), colX = Array<number>(maxCol + 1).fill(0), gapX = Array<number>(maxCol + 1).fill(0)
  for (const n of nodes) { colWidth[n.col] = Math.max(colWidth[n.col]!, n.width) }
  let width = 0
  for (let c = maxCol; c >= 1; c--) {
    colX[c] = width + colWidth[c]! / 2
    width += colWidth[c]!
    if (c > 1) {
      gapX[c - 1] = width + TREE.colGap / 2
      width += TREE.colGap
    }
  }
  const rowY = (r: number) => (r - 0.5) * ROW_HEIGHT, height = maxRow * ROW_HEIGHT
  // hoverSubtree is one global signal and grid coordinates repeat across
  // trees – prefix keys with this tree's identity, or hovering one graph
  // tints the same coordinates in every other graph on the page
  const treeId = ++treeInstance
  const keyOf = (n: GridNode) => `${treeId}:${n.row},${n.col}`
  const subtreeKeys = (n: GridNode, keys = new Set<string>()): Set<string> => {
    keys.add(keyOf(n))
    for (const c of n.children) { subtreeKeys(c, keys) }
    return keys
  }
  // Boundary nodes' rect strokes are CENTERED on the viewport edge (half the
  // stroke lives outside), and glyph labels can run a hair wider than the
  // 0.6em-per-char width estimate. A small bleed gutter plus visible
  // overflow lets the drawing breathe – the surrounding panel's padding
  // absorbs it, so edges stop getting chopped.
  const bleed = 2
  return (
    <svg className="ast-tree" style={{ width: width + 2 * bleed, height, overflow: "visible", shapeRendering: "optimizeSpeed" }} viewBox={`${-bleed} 0 ${width + 2 * bleed} ${height}`}>
      {/* one reactive region: it re-renders on hover to re-tint frames and edges, while the
          layout above is computed once per program */}
      {computed(() => {
        const active = hoverSubtree.value
        return (
          <>
            {nodes.flatMap((n) => n.children.map((c) => (
              <TreeEdge
                key={`${keyOf(n)}-${keyOf(c)}`}
                x1={colX[n.col]! - n.width / 2} y1={rowY(n.row)} x2={colX[c.col]! + c.width / 2} y2={rowY(c.row)}
                trunkX={gapX[n.col]!} active={active?.has(keyOf(n)) ?? false}
              />
            )))}
            {nodes.map((n) => (
              <TreeNode
                key={keyOf(n)} x={colX[n.col]!} y={rowY(n.row)} label={n.label} width={n.width} origin={n.origin}
                active={active?.has(keyOf(n)) ?? false} onEnter={() => { hoverSubtree.value = subtreeKeys(n) }}
              />
            ))}
          </>
        )
      }) as unknown as JSX.Element}
    </svg>
  )
}

// straight across, or down the trunk in the column gap with rounded corners
function TreeEdge({ x1, y1, x2, y2, trunkX, active }: { x1: number, y1: number, x2: number, y2: number, trunkX: number, active: boolean }): JSX.Element {
  const dy = y2 - y1, r = Math.min(TREE.radius, Math.abs(dy) / 2), s = Math.sign(dy) * r
  const d = Math.abs(dy) < 1 ? `M${x1} ${y1} L${x2} ${y2}`
    : `M${x1} ${y1} L${trunkX + r} ${y1} Q${trunkX} ${y1}, ${trunkX} ${y1 + s} L${trunkX} ${y2 - s} Q${trunkX} ${y2}, ${trunkX - r} ${y2} L${x2} ${y2}`
  return <path d={d} fill="none" strokeWidth={1} className={active ? "stroke-neutral-300" : "stroke-neutral-600"} />
}

function TreeNode({ x, y, label, width, origin, active, onEnter }: { x: number, y: number, label: string, width: number, origin: Where, active: boolean, onEnter: () => void }): JSX.Element {
  return (
    <g transform={`translate(${x - width / 2}, ${y - NODE_HEIGHT / 2})`}>
      <rect
        className="cursor-pointer fill-transparent hover:fill-[#101010]"
        width={width}
        height={NODE_HEIGHT}
        rx={NODE_HEIGHT / 4}
        stroke={active ? "rgba(255,255,255, 0.55)" : "rgba(255,255,255, 0.1)"}
        strokeWidth={active ? 1 : 0.5}
        onPointerOver={(e) => { e.stopPropagation(); setHoverHighlight(origin); onEnter() }}
        onPointerOut={(e) => { e.stopPropagation(); setHoverHighlight(null); hoverSubtree.value = null }}
      />
      <text
        transform={`translate(${width / 2}, ${NODE_HEIGHT / 2})`}
        textAnchor="middle"
        dominantBaseline="central"
        fill={colorOf(label)}
        style={{ fontSize: TREE.fontSize }}
        className="font-mono pointer-events-none"
      >
        {label}
      </text>
    </g>
  )
}

// Assigns each node its (row, col) on the grid
function layoutGrid(roots: SyntaxTree[]): GridNode[] {
  const nodes: GridNode[] = []
  const used = new Set<string>()

  // A node sits on the same row as its first child, so the leftmost spine of
  // every subtree is horizontal; its length is how many columns it spans.
  const spineOf = (node: SyntaxTree): SyntaxTree[] => node.children.length ? [node, ...spineOf(node.children[0]!)] : [node]

  // Anchor each subtree at the first row where its spine fits, then pack the
  // remaining children snugly below (childMin = previous child's row + 1).
  //
  // `used` reserves both node cells AND each parent's trunk – the vertical run in
  // the column gap, from the parent's row down to its last child's row. A node
  // may pack into any free row except one where another same-column parent's
  // trunk already passes; that reservation is what keeps unrelated trunks from
  // overlapping, while still letting non-conflicting subtrees interleave tightly.
  function layout(node: SyntaxTree, minRow: number, col: number, parent: GridNode | null): { node: GridNode, maxRow: number } {
    // every spine node but the last leaf owns a trunk
    const spine = spineOf(node)
    const fitsAt = (r: number) => spine.every((s, i) => !used.has(`${r},${col + i}`) && !(s.children.length && used.has(`g:${r},${col + i}`)))
    let row = minRow
    while (!fitsAt(row)) { row++ }

    const self: GridNode = { label: node.label, row, col, width: nodeWidth(node.label), origin: node.o, children: [], parent }
    nodes.push(self)
    used.add(`${row},${col}`)
    let maxRow = row, childMin = row, lastChildRow = row
    for (const child of node.children) {
      const placed = layout(child, childMin, col + 1, self)
      self.children.push(placed.node)
      maxRow = Math.max(maxRow, placed.maxRow)
      lastChildRow = Math.max(lastChildRow, placed.node.row)
      childMin = placed.node.row + 1
    }
    // reserve this parent's trunk (its row → its last child's row) in the gap
    if (node.children.length) {
      for (let r = row; r <= lastChildRow; r++) { used.add(`g:${r},${col}`) }
    }
    return { node: self, maxRow }
  }

  let row = 1
  for (const stmt of roots) { row = layout(stmt, row, 1, null).maxRow + 1 }

  // Pull floating spines down toward their subtree. A node whose first child is
  // small but whose other children were pushed far below (by an unrelated
  // subtree's reserved trunk) dangles high above the bulk of its own subtree –
  // e.g. `⊢ : { … }` leaves `⊢ :` stranded rows above its lambda. Slide each such
  // spine down into the free rows just above its nearest branch child. Only ever
  // moves nodes down into empty cells, so it can't create overlaps or crossings.
  const spineRoots = nodes.filter((n) => n.parent === null || n.parent.children[0] !== n).sort((a, b) => a.row - b.row)
  for (const root of spineRoots) {
    const spine: GridNode[] = []
    for (let s: GridNode | undefined = root; s; s = s.children[0]) { spine.push(s) }
    const nearestBranch = Math.min(...spine.flatMap((s) => s.children.slice(1).map((c) => c.row)))
    // no branch child to hug
    if (!isFinite(nearestBranch)) { continue }
    let newRow = root.row
    for (let r = nearestBranch - 1; r > root.row; r--) {
      if (spine.every((s) => !used.has(`${r},${s.col}`))) { newRow = r; break }
    }
    for (const s of newRow > root.row ? spine : []) {
      used.delete(`${s.row},${s.col}`)
      s.row = newRow
      used.add(`${newRow},${s.col}`)
    }
  }
  return nodes
}

// MARK: Values
// How a value's description draws: text, lists, records, errors, functions, trees,
// tensors – and live values, each its own reactive island.

const frameStyle = "rounded-xl border border-neutral-800 hover:border-neutral-700 p-2"

const Panel = ({ children, className = "", testId }: { children: JSX.Element, className?: string, testId?: string }) =>
  <div className={`${frameStyle} ${className}`} data-testid={testId}>{children}</div>

// hovering a value highlights the source it came from
function WithOrigin({ o, children }: { o?: Where, children: JSX.Element }): JSX.Element {
  if (!o) { return children }
  return (
    <span style={{ display: "contents" }} onPointerOver={(e) => { e.stopPropagation(); setHoverHighlight(o) }} onPointerOut={() => setHoverHighlight(null)}>
      {children}
    </span>
  )
}

function View({ d }: { d: Desc }): JSX.Element {
  return <WithOrigin o={d.o}><ViewInner d={d} /></WithOrigin>
}

function ViewInner({ d }: { d: Desc }): JSX.Element {
  switch (d.k) {
    case "null": return <div className="font-extrabold text-3xl">◌</div>
    // a string shows its line breaks and spaces as they are, in the source's face, where every
    // character is as wide as the next: a map drawn in text stands as it was drawn
    case "string": return <div className="font-mono leading-snug" style={{ color: `#${tokenColors.string}`, whiteSpace: "pre-wrap" }}>"{d.v}"</div>
    case "other": return <div className="text-violet-500">{d.v}</div>
    case "list": return (
      <div className="grid gap-1 rounded-xl">
        {d.items.map((item, key) => (
          // the origin wrapper sits outside the row box – hovering a row's empty space
          // highlights that item's source, not the whole list
          <WithOrigin key={key} o={item.o}>
            <div className={`${frameStyle} !border-0 grid hover:bg-neutral-900`}><View d={item} /></div>
          </WithOrigin>
        ))}
      </div>
    )
    case "record": return <RecordView d={d} />
    case "function": return <FunctionView d={d} />
    case "error": return <ErrorView d={d} />
    case "tree": return <TreeView roots={d.roots} />
    case "tensor": return <TensorPlot d={d} />
    case "live": return <LiveView id={d.id} />
    case "callback": return <div className="text-violet-500">function</div>
    case "ui": return <WidgetView d={d} />
  }
}

// A list with names. The names stand in a column of their own, written as the source
// writes them, and each value stands beside its name.
function RecordView({ d }: { d: Extract<Desc, { k: "record" }> }): JSX.Element {
  return (
    <div className="grid gap-x-3" style={{ gridTemplateColumns: "max-content minmax(0, 1fr)" }}>
      {d.entries.map(([key, value], row) => (
        <div key={key} className={`grid col-span-2 ${row ? "border-t border-neutral-800 mt-1.5 pt-1.5" : ""}`} style={{ gridTemplateColumns: "subgrid" }}>
          <div className="font-mono"><span style={{ color: `#${tokenColors.identifier}` }}>{key}</span><span style={{ color: `#${tokenColors.operator}` }}>:</span></div>
          <div><View d={value} /></div>
        </div>
      ))}
    </div>
  )
}

const Pending = () => <span className="opacity-50">…</span>

// a live value redraws on its own when it changes – nothing around it does
function LiveView({ id }: { id: number }): JSX.Element {
  useSignals()
  const now = mirrors.get(id)?.desc.value
  return now ? <View d={now} /> : <Pending />
}

// A cell of a grid or a center: a widget draws bare, a value inside a framed panel – the
// frame marks the cell
function Cell({ d }: { d: Desc }): JSX.Element {
  useSignals()
  const now = resolve(d) ?? d
  if (now.k === "ui") { return <WithOrigin o={now.o}><WidgetView d={now} /></WithOrigin> }
  // a tree grows with its drawing: no scroll container, which would clip it
  if (now.k === "tree") { return <WithOrigin o={now.o}><Panel><TreeView roots={now.roots} /></Panel></WithOrigin> }
  return <Framed d={now} />
}

// A value in a framed, scrolling panel whose whole extent carries the hover highlight; a
// view that fails to draw shows why, in place
function Framed({ d }: { d: Desc | null }): JSX.Element {
  return (
    <WithOrigin o={d?.o}>
      <Panel className="overflow-scroll" testId="print-panel">
        <ErrorBoundary fallbackRender={({ error }) => <ErrorView d={{ k: "error", chain: [{ message: `This view failed: ${(error as Error)?.message ?? error}` }] }} />} resetKeys={[d]}>
          {d ? <View d={d} /> : <Pending />}
        </ErrorBoundary>
      </Panel>
    </WithOrigin>
  )
}

// a function's source, whole – a long line wraps – colored as the editor colors it
const SourceView = ({ source, className = "text-sm" }: { source: string, className?: string }) => {
  const ref = useRef<HTMLDivElement>(null)
  useEffect(() => {
    let current = true
    colorize(source).then((html) => { if (current && ref.current) { ref.current.innerHTML = html } }, () => { })
    return () => { current = false }
  }, [source])
  return <div ref={ref} className={`${className} font-mono whitespace-pre-wrap [overflow-wrap:anywhere]`}>{source}</div>
}

// a function shows its doc card; one that has none, its source
function FunctionView({ d }: { d: Extract<Desc, { k: "function" }> }): JSX.Element {
  if (d.doc) { return <Markdown text={docCard(d.doc)} /> }
  return d.source !== undefined ? <SourceView source={d.source} /> : <Markdown text={`\`${d.name}\` — a built-in without a doc card yet`} />
}

function ErrorView({ d }: { d: Extract<Desc, { k: "error" }> }): JSX.Element {
  return (
    <ol className="list-decimal list-inside flex flex-col gap-2 border rounded-lg border-red-700 bg-red-950 overflow-scroll max-h-24">
      {d.carried !== undefined && <li className="list-item px-2 py-0.5 text-red-700">{d.carried}</li>}
      {d.chain.map((error, index) => (
        <li
          key={index}
          className="list-item px-2 py-0.5 text-red-700 cursor-pointer hover:bg-red-700 hover:text-red-200"
          onPointerOver={() => setHoverHighlight(error.o ?? null)}
          onPointerOut={() => setHoverHighlight(null)}
        >
          {error.message}
        </li>
      ))}
    </ol>
  )
}

// MARK: Plots
// A tensor draws by its rank (tensorView): a number, bars, a heatmap, an image. The worker
// paints the pictures, the page labels them: a number shows its value, and a few bars or
// cells theirs; more show the range they span. The numbers arrive with the description or
// right after it, and until new ones arrive, the view keeps the last.

// three significant digits, for labels
const short = (value: number) => numberText(value, 3)

// the smallest and the largest finite value, [0, 0] when there is none
const extent = (values: ArrayLike<number>): [number, number] => {
  let lo = Infinity, hi = -Infinity
  for (let i = 0; i < values.length; i++) {
    const v = values[i]!
    if (Number.isFinite(v)) {
      lo = Math.min(lo, v)
      hi = Math.max(hi, v)
    }
  }
  return lo > hi ? [0, 0] : [lo, hi]
}

// A plot's frame: the y range to its left – `inset`, between the ends of a plot that keeps
// room above and below – and the x range below
const Axes = ({ y, x, inset = false, children }: { y?: [number, number], x?: [number, number], inset?: boolean, children: JSX.Element }) => (
  <div className="grid gap-x-2 text-xs text-neutral-500 font-mono" style={{ gridTemplateColumns: "auto 1fr" }}>
    <div className={`flex flex-col justify-between text-right ${inset ? "py-4" : ""}`}>{y && <><span>{short(y[1])}</span><span>{short(y[0])}</span></>}</div>
    <div className="relative" style={{ height: "10em" }}>{children}</div>
    {x && <><div /><div className="flex justify-between"><span>{short(x[0])}</span><span>{short(x[1])}</span></div></>}
  </div>
)

// Bars over the range they span, zero in it, with room above and below for a label. A few
// bars are each labelled with its value at its end – a NaN at zero, ∞ at the top; more are
// drawn in the same frame with no labels. A bar is 40 pixels wide at most, as a heatmap's
// cell is, so one value is one bar, not the panel's width.
const Bars = ({ id, count, range: [lo, hi], values }: { id: number, count: number, range: [number, number], values?: Float32Array }) => {
  const n = values?.length ?? 0, labels = [...values ?? []].map(short)
  const y = (v: number) => (hi - (Number.isNaN(v) ? 0 : Math.min(Math.max(v, lo), hi))) / (hi - lo || 1) * 100
  // the longest label fits its bar, between 7 and 12 pixels high, as a heatmap cell's does
  const longest = Math.max(1, ...labels.map((l) => l.length))
  return (
    <Axes y={[lo, hi]} inset>
      <div className="absolute left-0 top-4 bottom-4" style={{ width: `min(100%, ${count * 40}px)`, containerType: "inline-size" }}>
        <PaintedCanvas id={id} fill />
        {[...values ?? []].map((v, i) => (
          <span key={i} className="absolute text-neutral-300" style={{ left: `${(i + 0.5) / n * 100}%`, top: `${y(v)}%`, transform: `translate(-50%, ${v < 0 ? 0 : -100}%)`, fontSize: `clamp(7px, ${(100 / n / (longest * 0.62 + 0.8)).toFixed(2)}cqw, 12px)` }}>{labels[i]}</span>
        ))}
      </div>
    </Axes>
  )
}

// A heatmap, each cell labelled with its value: dark on the bright part of viridis, from
// 0.45 of the range up, where dark text stands out more than light. A cell is 40 pixels wide
// at most, and narrower where the panel is; the longest label fills its cell. The whole
// number and the cell's place show on hover.
const Cells = ({ id, values, shape: [rows = 1, columns = 1] }: { id: number, values?: Float32Array, shape: number[] }) => {
  const [lo, hi] = extent(values ?? []), labels = [...(values ?? [])].slice(0, rows * columns).map(short)
  // the longest label fills its cell, between 7 and 12 pixels high
  const longest = Math.max(1, ...labels.map((l) => l.length))
  return (
    <div className="relative" style={{ aspectRatio: `${columns / rows}`, width: `min(100%, ${columns * 40}px)`, containerType: "inline-size" }}>
      <PaintedCanvas id={id} style={{ position: "absolute", width: "100%", height: "100%", imageRendering: "pixelated" }} />
      <div className="absolute inset-0 grid font-mono" style={{ gridTemplateColumns: `repeat(${columns}, 1fr)`, fontSize: `clamp(7px, ${(100 / columns / (longest * 0.62 + 0.8)).toFixed(2)}cqw, 12px)` }}>
        {[...(values ?? [])].slice(0, rows * columns).map((v, i) => (
          <div key={i} className={`grid place-items-center overflow-hidden ${(v - lo) / (hi - lo) > 0.45 ? "text-neutral-900" : "text-neutral-100"}`} style={{ boxShadow: "inset 0 0 0 0.5px #171717" }} title={`[${Math.floor(i / columns)}, ${i % columns}] ${numberText(v)}`}>{labels[i]}</div>
        ))}
      </div>
    </div>
  )
}

// A picture's range under it – a heatmap's on the viridis scale – and one value alone when
// they are all the same
const VIRIDIS_CSS = "linear-gradient(to right, #440154, #3b528b, #21918c, #5ec962, #fde725)"
const Legend = ({ range: [lo, hi], ramp }: { range: Float32Array, ramp: boolean }) => lo! > hi! ? null : (
  <>
    {short(lo!)}
    {lo! < hi! && <>{ramp ? <div className="h-1.5 w-16 rounded-full" style={{ background: VIRIDIS_CSS }} /> : <span>…</span>}{short(hi!)}</>}
  </>
)

function TensorPlot({ d }: { d: TensorDesc }): JSX.Element {
  useSignals()
  const view = tensorView(d.shape), few = labelled(d.shape), key = `${view}${few}`
  const fresh = payloads.get(d.id)?.value
  const last = useRef<{ key: string, values: Float32Array } | null>(null)
  if (typeof fresh === "string") { return <ErrorView d={{ k: "error", chain: [{ message: fresh }] }} /> }
  if (fresh) { last.current = { key, values: fresh } }
  // a picture's values when they are labelled, otherwise the range they span
  const values = last.current?.key === key ? last.current.values : undefined

  switch (view) {
    case "number": return <span style={{ color: `#${tokenColors.number}`, opacity: values ? 1 : 0.5 }}>{values ? numberText(values[0]!) : "…"}</span>
    case "bars":
      if (few) { return <Bars id={d.id} count={d.shape[0]!} range={extent([...values ?? [], 0])} values={values} /> }
      return <Bars id={d.id} count={d.shape[0]!} range={values ? [Math.min(values[0]!, 0), Math.max(values[1]!, 0)] : [0, 0]} />
    case "heat":
      if (few) { return <Cells id={d.id} values={values} shape={d.shape} /> }
  }
  // A picture shows at its size in units, a CSS pixel each: a heatmap's comes laid out and
  // magnified, and an image has the display's pixels, density of them a unit. An image under
  // 128 units – a raster of data, not a drawing – is magnified as a heatmap is, each pixel a
  // whole number of the display's, sampled nearest-neighbour. A picture wider than its panel
  // scales down, smoothed, so no row or column drops out. Small multiples say the shape they
  // lay out.
  const w = (d.shape[1] ?? 1) / density.value, h = (d.shape[0] ?? 1) / density.value
  const m = d.size || Math.max(w, h) >= 128 ? 1 : heatScale(h, w), [width, height] = d.size ?? [w * m, h * m]
  return (
    <div className="grid gap-1">
      <PaintedCanvas id={d.id} style={{ width: `${width}px`, maxWidth: "100%", minHeight: "4px", aspectRatio: `${width / height}`, imageRendering: m > 1 ? "pixelated" : "auto" }} />
      {/* empty, it takes no row: layers over the picture map onto the picture alone */}
      <div className="flex items-center gap-2 text-xs text-neutral-500 font-mono empty:hidden">
        {values && <Legend range={values} ramp={view === "heat"} />}
        {view === "heat" && d.shape.length > 2 && <span className="ml-2">[{d.shape.join(", ")}]</span>}
      </div>
    </div>
  )
}

// A canvas the worker paints: handed over once, then told which picture to paint as each
// new one arrives, and again at a new density. Its pixels are the worker's to size: a
// picture's own, or – filling its box, as bars do – the box's, sent in units whenever it
// changes.
let nextSlot = 0
const PaintedCanvas = ({ id, style, fill = false }: { id: number, style?: CSSProperties, fill?: boolean }) => {
  useSignals()
  const ref = useRef<HTMLCanvasElement>(null)
  const slot = useRef(0), shown = useRef(id), size = useRef<[number, number]>([0, 0])
  shown.current = id
  useEffect(() => {
    const element = ref.current!, canvas = element.transferControlToOffscreen(), mine = slot.current = ++nextSlot
    toWorker({ t: "canvas", slot: mine, canvas }, [canvas])
    const observer = new ResizeObserver(([entry]) => {
      size.current = [entry!.contentRect.width, entry!.contentRect.height]
      toWorker({ t: "paint", slot: mine, id: shown.current, size: size.current })
    })
    if (fill) { observer.observe(element) }
    return () => {
      observer.disconnect()
      toWorker({ t: "canvasGone", slot: mine })
    }
  }, [])
  useEffect(() => { if (!fill || size.current[0]) { toWorker({ t: "paint", slot: slot.current, id, size: size.current }) } }, [id, density.value])
  // A picture off the screen is not drawn – Safari would composite every canvas on the page
  // as the page scrolls – and its box keeps the size it has.
  const { imageRendering, ...box } = fill ? { width: "100%", height: "100%" } : style ?? {}
  return <div style={{ ...box, contentVisibility: "auto" }}><canvas ref={ref} style={{ display: "block", width: "100%", height: "100%", imageRendering }} /></div>
}

// MARK: Examples

const getExample = (k: keyof typeof EXAMPLES) => EXAMPLES[k].trim()

// ?example=nope – a binary tensor that spells 404 (2-D tensors print as a
// heatmap, so the bits render as the actual digits)
const example404 = (name: string) => dedent`
  ; example "${name.replace(/\s+/g, " ").slice(0, 60)}" not found
  [[1,0,1, 0, 1,1,1, 0, 1,0,1],
   [1,0,1, 0, 1,0,1, 0, 1,0,1],
   [1,1,1, 0, 1,0,1, 0, 1,1,1],
   [0,0,1, 0, 1,0,1, 0, 0,0,1],
   [0,0,1, 0, 1,1,1, 0, 0,0,1]]
`

// what a ?example= URL resolves to – a gallery example by name, or the 404
const exampleSource = (name: string) =>
  name in EXAMPLES ? getExample(name as keyof typeof EXAMPLES) : example404(name)

// MARK: Editor

// a context of the page's source alone, for its keys
const PAGE_SOURCE = "pageSource"

const EDITOR_OPTIONS: editor.IStandaloneEditorConstructionOptions = {
  minimap: { enabled: false },
  wordWrap: "on",
  fontSize: 14,
  // BQN386 serves only the symbol blocks (its FontFace unicodeRange, below) – both
  // hook glyphs ⊸/⟜ come from one face instead of two mismatched fallbacks
  fontFamily: '"BQN386", Menlo, Monaco, "Courier New", monospace',
  fixedOverflowWidgets: true,
  // the page's names are offered by its own provider, which offers no name spelled in glyphs
  wordBasedSuggestions: "off",
  scrollBeyondLastLine: false,
  bracketPairColorization: { independentColorPoolPerBracketType: true, enabled: true },
  unicodeHighlight: { ambiguousCharacters: false },
  // a ( or " typed over a selection wraps it, and the ) or " typed at the end steps over the
  // one the wrap added, so typing "(a + 2)" over a selection gives (a + 2)
  autoClosingOvertype: "always",
  // p-2
  padding: { top: 8, bottom: 8 },
  automaticLayout: true,
  scrollbar: { alwaysConsumeMouseWheel: false },
  // Where the editor types through a text area – Safari – its text for screen readers holds a
  // selection made backwards as (end, start), which a text area takes as no selection: the
  // next key went in beside the selected text, and the editor, finding what it did not
  // expect, took nothing. Without that text the area holds the selection alone, forwards.
  accessibilitySupport: "off",
}
// a source shown, not edited: no gutter, cursor, hover, suggestions or scrollbars
const READONLY_OPTIONS: editor.IStandaloneEditorConstructionOptions = {
  ...EDITOR_OPTIONS,
  readOnly: true,
  contextmenu: false,
  lineNumbers: "off",
  stickyScroll: { enabled: false },
  overviewRulerBorder: false,
  overviewRulerLanes: 0,
  folding: false,
  lineDecorationsWidth: 0,
  lineNumbersMinChars: 0,
  cursorBlinking: "solid",
  cursorStyle: "line-thin",
  cursorWidth: 0,
  selectionHighlight: false,
  hover: { enabled: false },
  quickSuggestions: false,
  parameterHints: { enabled: false },
  autoClosingBrackets: "never",
  renderLineHighlight: "none",
  renderLineHighlightOnlyWhenFocus: false,
  renderValidationDecorations: "off",
  renderWhitespace: "none",
  renderControlCharacters: false,
  matchBrackets: "never",
  glyphMargin: false,
  foldingStrategy: "indentation",
  foldingHighlight: false,
  scrollbar: { vertical: "hidden", horizontal: "hidden", useShadows: true },
}

// A read-only editor: a function's source, a Code(…) value
function CodeView({ value, onChange }: { value: string, onChange?: (code: string) => void }) {
  return (
    <Panel className="!p-0 border-none overflow-hidden h-[5em] shown-source">
      <Editor
        onMount={editorOnMount}
        height="100%"
        defaultLanguage="fluent"
        theme="fluentTheme"
        value={value}
        onChange={(next) => { if (next !== undefined) { onChange?.(next) } }}
        options={READONLY_OPTIONS}
      />
    </Panel>
  )
}

// An editor fills its container – the page's source; with `auto` it sizes
// itself to its content and grows as you type – for editors in auto-sized rows (tour
// cells, REPL cells), where "100%" of an auto row would collapse to nothing. It grows to
// `limit` pixels and scrolls from there.
type EditorProps = {
  value: string, onChange: (code: string) => void, auto: boolean,
  limit?: number, options?: editor.IStandaloneEditorConstructionOptions, mounted?: (editor: editor.IStandaloneCodeEditor) => void,
  frame?: string,
}
function CodeEditorView({ value, onChange, auto, limit = 320, options = EDITOR_OPTIONS, mounted, frame = frameStyle }: EditorProps) {
  const [height, setHeight] = useState(auto ? "38px" : "100%")
  const shownHeight = useRef(height)
  const changed = useRef(onChange)
  changed.current = onChange
  // each editor's text is parsed on its own (REPL cells stay independent)
  const validate = (source: string) => toWorker({ t: "parse", source })

  const onMount: OnMount = (editor) => {
    editorOnMount(editor)
    editorRegistry.add(editor)
    // Global shortcuts (⌘O gallery, ⌘S share) target the app's MAIN editor – the one
    // that fills its panel. Auto-grown editors are embedded cells that mount first and
    // unmount on navigation; one of them claiming this would leave the shortcuts wired
    // to a disposed editor.
    if (!auto) { mainEditor ??= editor }
    if (auto) {
      const fit = () => {
        const next = `${Math.min(editor.getContentHeight(), limit)}px`
        if (shownHeight.current === next) { return }
        shownHeight.current = next
        // next frame, not now: a same-frame resize inside a ResizeObserver delivery is
        // the textbook "ResizeObserver loop" error, and the dev overlay blocks the page
        requestAnimationFrame(() => setHeight(next))
      }
      editor.onDidContentSizeChange(fit)
      fit()
      // word-wrap breaks are computed on the first real layout, one frame after mount –
      // measure once more when that layout has run
      requestAnimationFrame(() => requestAnimationFrame(fit))
    }
    validate(editor.getValue())
    mounted?.(editor)
  }

  return (
    <Editor
      onMount={onMount}
      height={height}
      defaultLanguage="fluent"
      className={`${frame} !p-0 overflow-hidden`}
      theme="fluentTheme"
      value={value}
      onChange={(next) => {
        if (next === undefined) { return }
        changed.current(next)
        validate(next)
      }}
      options={options}
    />
  )
}

// The token under the cursor: a letter-identifier (Greek included) via Monaco's
// word detection, or an operator run (..<, ⌈, ⊗, ∇, ←) expanded by hand – the
// language's word pattern only covers letters, so glyphs need this.
const RESERVED_HOVER = new Set(["|", ",", "{", "}", "(", ")", "[", "]", ";", '"', "`"])
const isOperatorChar = (ch: string | undefined): ch is string =>
  !!ch && !/\s/.test(ch) && !/[\p{L}\p{N}]/u.test(ch) && !RESERVED_HOVER.has(ch)
const isIdentChar = (ch: string | undefined): ch is string => !!ch && /[\p{L}\p{N}]/u.test(ch)

function fluentTokenAt(model: editor.ITextModel, position: monaco.Position): string | null {
  const line = model.getLineContent(position.lineNumber)
  const classify = (ch: string | undefined) => isIdentChar(ch) ? isIdentChar : isOperatorChar(ch) ? isOperatorChar : null
  // the character at the cursor, or the one just before it
  let i = position.column - 1
  let same = classify(line[i])
  if (!same) { i -= 1; same = classify(line[i]) }
  if (!same) { return null }
  let start = i, end = i
  while (start > 0 && same(line[start - 1])) { start-- }
  while (end < line.length - 1 && same(line[end + 1])) { end++ }
  return line.slice(start, end + 1)
}

// A hover or completion card: signature, one-liner, the value's other names, worked
// example. Completion's details pane already shows the signature as its header, so its
// body leaves it out.
const fenced = (code?: string) => code && "```fluent\n" + code + "\n```"
const backticked = (code: string) => "`" + code + "`"
const docCard = (m: Doc, signature = true, inline = backticked): string =>
  [signature && fenced(m.signature), m.doc?.replace(/`([^`]+)`/g, (_, code: string) => inline(code)), m.also && "Also " + m.also.map(inline).join(", "), fenced(m.example)].filter(Boolean).join("\n\n")
// Monaco's hover and completion cards leave inline `code` one color: there a card's inline
// code is colored spans, the only HTML they keep, every other character an entity so the
// Markdown around it reads none of it
const coloredInline = (code: string): string => {
  const tokens = monaco.editor.tokenize(code, "fluent")[0] ?? []
  const safe = (text: string) => [...text].map((c) => /[A-Za-z0-9 ]/.test(c) ? c : `&#${c.codePointAt(0)};`).join("")
  return "<code>" + tokens.map((t, i) => `<span style="color:${tokenColor(t.type)};">${safe(code.slice(t.offset, tokens[i + 1]?.offset ?? code.length))}</span>`).join("") + "</code>"
}

// Monaco's language setup is global, so it runs once, as the page loads – before any
// editor mounts or any text is colorized. register*Provider calls accumulate, each one
// stacking another doc card onto every hover: the providers live on globalThis, and a
// hot-reloaded module replaces its predecessor's instead of adding to them.
const registeredProviders: { dispose(): void }[] =
  ((globalThis as Record<string, unknown>).__fluentMonacoProviders ??= []) as { dispose(): void }[]
for (const p of registeredProviders.splice(0)) {
  try { p.dispose() } catch { /* already gone */ }
}

monaco.languages.register({ id: "fluent" })

// Docs live on the built-ins' metadata (attached inline in the prelude via doc()); the
// worker lists every name in the environment with its card when it starts.
registeredProviders.push(monaco.languages.registerHoverProvider("fluent", {
  provideHover(model, position) {
    // a name the text binds is the text's, whatever the environment calls by it
    const token = nameAt(model, position) ? null : fluentTokenAt(model, position)
    const meta = token ? environmentNames.peek().get(token)?.doc : null
    return meta ? { contents: [{ value: docCard(meta, true, coloredInline), supportHtml: true }] } : null
  },
}))

// A name goes to the place the text binds it: Cmd+Click and F12 ask here. The worker
// resolved every name as it parsed the text; a name of the environment has no place.
registeredProviders.push(monaco.languages.registerDefinitionProvider("fluent", {
  provideDefinition(model, position) {
    const found = nameAt(model, position)
    if (!found) { return null }
    const of = rangeAt(found.of.at)
    return [{ uri: model.uri, range: of, targetSelectionRange: of, originSelectionRange: found.at }]
  },
}))
// What a name of the text is: how it is called or the line that binds it, what it holds
// now, and its card. A parameter and a name bound inside a function hold a value only
// while the function runs, and the worker keeps none. What a name of the program's own
// scope holds is what the last run left under it.
registeredProviders.push(monaco.languages.registerHoverProvider("fluent", {
  provideHover(model, position) {
    const found = nameAt(model, position)
    if (!found) { return null }
    const { at, of } = found, name = model.getValueInRange(rangeAt(of.at))
    if (of.how === "given") {
      return { range: at, contents: [{ value: [fenced(`{ ${of.head} | … }`), "given when the function is called"].join("\n\n") }] }
    }
    const held = of.how === "top" ? programNames.peek().get(name) : undefined
    // the binding as written, to the end of its first line and without the card it gives its
    // value; one that binds more names says no more than this name
    const [row, from] = of.at, last = of.ends && (of.ends[0] === row ? of.ends[1] : model.getLineMaxColumn(row))
    const written = last ? model.getValueInRange(new monaco.Range(row, from, row, last)).trim().replace(/\s+doc\s+"(?:\\.|[^"\\])*"$/, "") : name
    const head = held?.doc?.signature || (held?.params != null ? `${name}(${held.params})` : held?.held.startsWith("a function") ? name : written.length > 80 ? written.slice(0, 79) + "…" : written)
    // a head that is a call already says the name holds a function
    const kind = held ? (held.doc?.signature || held.params) != null ? held.held.replace(/^a function ?/, "") : held.held : of.how === "run" ? "bound each time the function runs" : ""
    const said = held?.doc ? docCard(held.doc, false, coloredInline) : ""
    return { range: at, contents: [{ value: [fenced(head), kind, said].filter(Boolean).join("\n\n"), supportHtml: true }] }
  },
}))
// the page's tests ask for the editor here, to put its cursor at a name and see where it goes
;(globalThis as Record<string, unknown>).__fluentEditor = () => mainEditor

// Brackets are counted as they open and close, all kinds together as the editor counts
// them: the state stack holds how deep the text stands, three colors round, so a bracket's
// token says its depth. The first state pops nothing – a closing bracket nothing opened
// stays a delimiter. A number glued after an opening bracket keeps its - as its sign.
const [lineStart, afterSpace, , bareNumber] = numberRules.map(([regexp, ...tokens]): [RegExp, string | string[]] => [regexp, tokens.length > 1 ? tokens : tokens[0]!])
const fluentRules = (depth: number, top: boolean): monaco.languages.IMonarchLanguageRule[] => {
  const open = { token: `bracket.${depth}`, next: `@d${(depth + 1) % 3}` }, close = { token: `bracket.${(depth + 2) % 3}`, next: "@pop" }
  return [
    [/;.*$/, { token: "comment" }],
    lineStart!, afterSpace!,
    [new RegExp(`([(\\[{])(${numberRegexp.source})`), [open, "number"]],
    [/[(\[{]/, open],
    ...top ? [] : [[/[)\]}]/, close] as monaco.languages.IMonarchLanguageRule],
    [new RegExp(`([|,])(${numberRegexp.source})`), ["delimiter", "number"]],
    bareNumber!,
    [/"/, { token: "string", next: "@string" }],
    [identifierRegexp, { token: "identifier" }],
    [delimiterRegexp, { token: "delimiter" }],
    [operatorRegexp, { token: "operator" }],
  ]
}
monaco.languages.setMonarchTokensProvider("fluent", {
  defaultToken: "",
  unicode: true,
  tokenizer: {
    root: fluentRules(0, true),
    d0: fluentRules(0, false), d1: fluentRules(1, false), d2: fluentRules(2, false),
    // a backslash escapes the character after it
    string: [
      [/[^"\\]+/, { token: "string" }],
      [/\\./, { token: "string" }],
      [/"/, { token: "string", next: "@pop" }],
    ],
  },
})

const PAIRS = ["{}", "[]", "()"]
monaco.languages.setLanguageConfiguration("fluent", {
  brackets: PAIRS.map(([open, close]) => [open!, close!]),
  autoClosingPairs: [...PAIRS, '""'].map(([open, close]) => ({ open: open!, close: close! })),
  surroundingPairs: [...PAIRS, '""'].map(([open, close]) => ({ open: open!, close: close! })),
  indentationRules: { increaseIndentPattern: /^\s*[\(\{\[]/, decreaseIndentPattern: /^\s*[\)\}\]]/ },
  // a word is what the grammar reads as one: a number, a name, a name spelled in glyphs
  wordPattern: wordRegexp,
  comments: { lineComment: ";" },
})

// Python as prose shows it: a line or a few of NumPy, not a program to edit
const PYTHON = "python-shown"
monaco.languages.register({ id: PYTHON })
monaco.languages.setMonarchTokensProvider(PYTHON, {
  defaultToken: "",
  keywords: ["for", "in", "if", "elif", "else", "while", "def", "return", "import", "from", "as", "and", "or", "not", "lambda", "with", "class", "pass", "break", "continue", "None", "True", "False"],
  tokenizer: {
    root: [
      [/#.*$/, "comment.py"],
      [/"[^"]*"|'[^']*'/, "string.py"],
      [/\d+(?:\.\d+)?(?:[eE][-+]?\d+)?/, "number.py"],
      // a name before ( is called
      [/[A-Za-z_]\w*(?=\s*\()/, { cases: { "@keywords": "keyword.py", "@default": "function.py" } }],
      [/[A-Za-z_]\w*/, { cases: { "@keywords": "keyword.py", "@default": "variable.py" } }],
      [/[-+*\/%=<>!&|^~@:]+/, "operator.py"],
      [/[()\[\]{},.]/, "delimiter.py"],
    ],
  },
})

// One theme: the editor's theme is the page's, not an editor's own
monaco.editor.defineTheme("fluentTheme", {
  base: "vs-dark",
  inherit: true,
  rules: COLORS,
  colors: {
    "editor.foreground": `#${tokenColors.string}`,
    "editorSuggestWidget.foreground": "#D8D8D8",
    "editorSuggestWidget.background": "#1C1C1C",
    "editor.background": "#1C1C1C",
    ...Object.fromEntries(BRACKET_COLORS.map((color, depth) => [`editorBracketHighlight.foreground${depth + 1}`, `#${color}`])),
    "focusBorder": "#FF000000",
  },
})
// code in prose is colored by this theme: before any editor is on the page, and on a page with none
monaco.editor.setTheme("fluentTheme")

// BQN386 (dzaima/BQN386, APL385-derived, free for any use) supplies the
// tacit/APL glyph blocks as one matched set – system monospace fonts miss
// ⟜ (U+27DC) and pull its mirror ⊸ (U+22B8) from a different fallback, so
// the pair renders at two sizes. Registered via the FontFace API instead of
// a CSS @font-face because Bun's bundler fails hot-swapping CSS that
// carries a binary asset; /BQN386.ttf is served as a plain static file.
// The unicode-range keeps ASCII and letters on the system mono.
// relative URL, like mnist.safetensors: GitHub Pages serves the app from
// /fluent/, so an absolute /BQN386.ttf would 404 and silently drop the font
const symbolFont = new FontFace("BQN386", 'url("BQN386.ttf")', {
  unicodeRange: "U+2016, U+2190-23FF, U+27C0-27FF, U+2980-29FF, U+2A00-2AFF",
})
document.fonts.add(symbolFont)
// Monaco measures glyph widths at mount – remeasure once the font arrives
// or cursor/selection x-positions drift on lines with ⊸ ⟜ ⍨ ⍥. A failed
// load (e.g. a dev server started before the /BQN386.ttf route existed)
// must degrade to the system fallback fonts, not an error overlay.
symbolFont.load()
  .then(() => monaco.editor.remeasureFonts())
  .catch(() => console.warn("BQN386 failed to load – symbol glyphs fall back to system fonts"))

// ⌘⇧F formats, ⌘K and ⌘P open the command palette, and F1 doesn't. In the page's source
// ⌘F, ⌘G and ⌘⌥F are the browser's: every line of it is on the page, which is searched as a
// page is, prose and source alike – its own find box would stand at its top, off the screen.
for (const [keybinding, command, when] of [
  [monaco.KeyMod.CtrlCmd | monaco.KeyMod.Shift | monaco.KeyCode.KeyF, "editor.action.formatDocument"],
  [monaco.KeyMod.CtrlCmd | monaco.KeyCode.KeyK, "editor.action.quickCommand", "editorTextFocus"],
  [monaco.KeyMod.CtrlCmd | monaco.KeyCode.KeyP, "editor.action.quickCommand", "editorTextFocus"],
  [monaco.KeyCode.F1, "-editor.action.quickCommand", "editorTextFocus"],
  ...[monaco.KeyCode.KeyF, monaco.KeyCode.KeyG, monaco.KeyMod.Shift | monaco.KeyCode.KeyG, monaco.KeyMod.Alt | monaco.KeyCode.KeyF].map((key) => [monaco.KeyMod.CtrlCmd | key, null, PAGE_SOURCE]),
] as [number, string | null, string?][]) {
  monaco.editor.addKeybindingRule({ keybinding, command, when })
}

// Completion offers symbols by name – "alpha" for α – and every name in scope: the
// canonical binding (SignalOnce) and its prelude alias (once) both list, and share one
// doc card, since the doc lives on the value they both name.
// [symbol, name, detail, filter terms]
const GREEK = (letters: string, detail: string) => letters.split(",").map((entry) => {
  const [symbol, name, ...terms] = entry.split(" ")
  return [symbol!, name!, `Greek ${detail} ${name}`, [name, ...terms].join(" ")] as [string, string, string, string]
})
const SYMBOL_TABLE: [string, string, string, string][] = [
  ...GREEK("α alpha a,β beta b,γ gamma g,δ delta d,ε epsilon e,ζ zeta z,η eta,θ theta,ι iota i,κ kappa k,λ lambda l,μ mu m,ν nu n,ξ xi x,π pi p,ρ rho r,σ sigma s,τ tau t,υ upsilon u,φ phi f,χ chi c,ψ psi,ω omega o", "lowercase"),
  ...GREEK("Γ Gamma G,Δ Delta D,Θ Theta,Λ Lambda L,Ξ Xi X,Φ Phi F,Ψ Psi,Ω Omega O", "uppercase"),
  ["Π", "Pi", "Greek uppercase Pi / Product", "Pi P product"],
  ["Σ", "Sigma", "Greek uppercase Sigma / Sum", "Sigma S sum summation"],
  // Calculus & Analysis
  ["∇", "nabla", "Nabla / Gradient", "nabla gradient grad del"],
  ["∂", "partial", "Partial derivative", "partial derivative"],
  ["∫", "integral", "Integral", "integral int"],
  ["∮", "contour", "Contour integral", "contour integral oint"],
  ["∬", "double integral", "Double integral", "double integral iint"],
  ["∞", "infinity", "Infinity", "infinity inf"],
  ["′", "prime", "Prime (derivative)", "prime derivative"],
  ["″", "double prime", "Double prime", "double prime pprime"],
  // Arithmetic operators
  ["×", "times", "Multiplication / Cross product", "times cross multiply x"],
  ["÷", "divide", "Division", "divide division"],
  ["±", "plus-minus", "Plus-minus", "plus minus pm plusminus"],
  ["∓", "minus-plus", "Minus-plus", "minus plus mp minusplus"],
  ["√", "sqrt", "Square root", "sqrt square root"],
  ["∛", "cbrt", "Cube root", "cbrt cube root"],
  ["·", "dot", "Matrix product / Dot product", "dot cdot matmul matrix product"],
  ["∘", "compose", "Function composition", "compose circ circle"],
  // Comparison & Relations
  ["≠", "not equal", "Not equal", "not equal neq !="],
  ["≈", "approx", "Approximately equal", "approx approximately"],
  ["≡", "match", "Match – same value, whole", "match equiv equivalent identical same"],
  ["≢", "not equiv", "Not equivalent", "not equiv nequiv"],
  ["≤", "leq", "Less than or equal", "leq less equal <="],
  ["≥", "geq", "Greater than or equal", "geq greater equal >="],
  ["≪", "much less", "Much less than", "much less ll"],
  ["≫", "much greater", "Much greater than", "much greater gg"],
  ["∝", "proportional", "Proportional to", "proportional propto"],
  ["≅", "congruent", "Congruent / Isomorphic", "congruent cong isomorphic"],
  ["∼", "similar", "Similar to", "similar sim tilde"],
  // Set theory
  ["∈", "element of", "Element of", "element of in"],
  ["∉", "not element", "Not element of", "not element notin"],
  ["∋", "contains", "Contains as member", "contains ni"],
  ["⊂", "subset", "Subset", "subset sub"],
  ["⊃", "superset", "Superset", "superset sup"],
  ["⊆", "subseteq", "Subset or equal", "subseteq subset equal"],
  ["⊇", "supseteq", "Superset or equal", "supseteq superset equal"],
  ["∪", "union", "Union", "union cup"],
  ["∩", "intersection", "Intersection", "intersection cap"],
  ["∅", "empty set", "Empty set", "empty set emptyset null"],
  ["∖", "set minus", "Set minus", "set minus setminus difference"],
  // Logic
  ["∀", "forall", "For all", "forall for all universal"],
  ["∃", "exists", "There exists", "exists exist existential"],
  ["∄", "not exists", "There does not exist", "not exists nexists"],
  ["¬", "not", "Logical not", "not neg lnot"],
  ["∧", "and", "Logical and", "and land wedge"],
  ["∨", "or", "Logical or", "or lor vee"],
  ["⊕", "xor", "Exclusive or / Direct sum", "xor oplus direct sum"],
  ["⊗", "tensor", "Tensor product", "tensor otimes product"],
  ["⊥", "perpendicular", "Perpendicular / Bottom", "perpendicular perp bottom false"],
  ["⊤", "top", "Top / True", "top true tautology"],
  ["⊢", "proves", "Proves / Entails", "proves vdash entails turnstile"],
  ["⊨", "models", "Models / Satisfies", "models vDash satisfies"],
  // Arrows
  ["→", "right arrow", "Right arrow", "right arrow to ->"],
  ["←", "left arrow", "Left arrow / Signal write", "left arrow from <- assign write"],
  ["↔", "bidir arrow", "Bidirectional arrow", "bidir arrow leftrightarrow <->"],
  ["⇒", "implies", "Implies", "implies Rightarrow =>"],
  ["⇐", "implied by", "Implied by", "implied by Leftarrow <="],
  ["⇔", "iff", "If and only if", "iff Leftrightarrow biconditional <=>"],
  ["↑", "up arrow", "Up arrow / Take", "up arrow uparrow take"],
  ["↓", "down arrow", "Down arrow / Drop", "down arrow downarrow drop"],
  ["↦", "maps to", "Maps to", "maps to mapsto"],
  ["⟳", "loop", "Loop / Repeat", "loop repeat cycle"],
  ["⍣", "power", "Power / Inverse / Until", "power iterate repeat star inverse until fixpoint"],
  ["⍢", "around", "Around – do f in g's world", "around under dual conjugate"],
  // Number sets
  ["ℕ", "naturals", "Natural numbers", "naturals N natural numbers"],
  ["ℤ", "integers", "Integers", "integers Z integer numbers"],
  ["ℚ", "rationals", "Rational numbers", "rationals Q rational numbers"],
  ["ℝ", "reals", "Real numbers", "reals R real numbers"],
  ["ℂ", "complex", "Complex numbers", "complex C complex numbers"],
  // Other useful symbols
  ["°", "degree", "Degree", "degree deg"],
  ["‖", "norm", "Norm", "norm parallel Vert"],
  ["∥", "parallel", "Parallel", "parallel"],
  ["⟨", "langle", "Left angle bracket", "langle left angle bracket"],
  ["⟩", "rangle", "Right angle bracket", "rangle right angle bracket"],
  ["⌊", "floor", "Floor (left)", "floor lfloor"],
  ["⌋", "floor", "Floor (right)", "floor rfloor"],
  ["⌈", "ceil", "Ceiling (left)", "ceil ceiling lceil"],
  ["⌉", "ceil", "Ceiling (right)", "ceil ceiling rceil"],
  ["ℏ", "hbar", "Reduced Planck constant", "hbar planck"],
  ["ℓ", "ell", "Script small l", "ell script l"],
  ["℘", "wp", "Weierstrass p", "wp weierstrass"],
  ["ℵ", "aleph", "Aleph (cardinal)", "aleph cardinal"],
]
const TABLED = new Set(SYMBOL_TABLE.map(([symbol]) => symbol))
registeredProviders.push(monaco.languages.registerCompletionItemProvider("fluent", {
  provideCompletionItems: (model, position) => {
    const word = model.getWordUntilPosition(position)
    // a name spelled in glyphs is typed whole: nothing is offered to finish `+` or `..<`
    if (word.word && !/[\p{L}\p{N}]/u.test(word.word) && !identifierRegexp.test(word.word)) { return { suggestions: [] } }
    const range = { startLineNumber: position.lineNumber, endLineNumber: position.lineNumber, startColumn: word.startColumn, endColumn: word.endColumn }
    // the names the page's text holds, but the one being typed and those the environment offers
    const held = new Set(model.getValue().match(new RegExp(identifierRegexp.source, "gu")))
    held.delete(word.word)
    return {
      suggestions: [
        ...[...held].filter((name) => !environmentNames.peek().has(name)).map((name) => ({ label: name, kind: monaco.languages.CompletionItemKind.Text, insertText: name, range })),
        ...SYMBOL_TABLE.map(([symbol, name, detail, filterText]) => ({
          label: `${symbol} ${name}`, kind: monaco.languages.CompletionItemKind.Text, insertText: symbol, detail, range, filterText,
        })),
        ...[...environmentNames.peek()].map(([key, { detail, doc }]) => {
          // a glyph the table doesn't name is found by its other names: "each" offers ¨
          const names = /[\p{L}\p{N}\x00-\x7f]/u.test(key) || TABLED.has(key) ? [] : [...doc?.also ?? []].sort((a, b) => a.length - b.length)
          return {
            label: [key, ...names].join(" "), kind: monaco.languages.CompletionItemKind.Function, insertText: key,
            documentation: doc ? { value: docCard(doc, false, coloredInline), supportHtml: true } : `Function: ${key}`, detail, range, filterText: [...names, key].join(" "),
          }
        }),
      ],
    }
  },
}))

// the URL names a pristine example; a saved program is its own document, in ?code=
const setUrl = (key: string, value: string) => {
  const url = new URL(window.location.href)
  url.searchParams.delete(key === "code" ? "example" : "code")
  url.searchParams.set(key, value)
  window.history.pushState({}, "", url.toString())
}
// an example by name, in an editor – the main one, when none is named, where it is a
// program opened
const openExample = (name: string, into: editor.ICodeEditor | null = mainEditor) => {
  batch(() => {
    if (into === mainEditor) { opened.value++ }
    into?.getModel()?.setValue(exampleSource(name))
  })
  setUrl("example", name)
}

// Monaco lays out its palette – the command palette, the gallery – in the editor it is opened
// from: at the editor's top, its list 0.4 of the editor tall. The page's editor is a window
// three screens tall that stands above and below the screen (Page), so the palette is laid out
// in the part of the editor on the sheet's screen; an editor all on the screen is that part.
const paletteLayout = QuickInputController.prototype.updateLayout
QuickInputController.prototype.updateLayout = function (this: any) {
  paletteLayout.call(this)
  const host: HTMLElement | null = this.ui?.container.parentElement
  if (!host || !this.isVisible() || !this.dimension) { return }
  const own = host.getBoundingClientRect(), pane = host.closest("[data-testid=split-sheet]")?.getBoundingClientRect() ?? { top: 0, bottom: innerHeight }
  const above = Math.max(0, pane.top - own.top), shown = Math.max(0, Math.min(this.dimension.height, pane.bottom - own.top) - above)
  this.ui.container.style.top = `${above + this.titleBarOffset}px`
  this.ui.list.layout(shown * 0.4)
  this.ui.tree.layout(shown * 0.4)
}

// the gallery (⌘O) and sharing as a URL (⌘S), for every editor
const editorOnMount = (editor: editor.IStandaloneCodeEditor) => {
  const quickInput = editor.addCommand(0, (accessor, use) => use(accessor.get(IQuickInputService)))!
  editor.addAction({
    id: "fluent-load-example",
    label: "Load example",
    contextMenuGroupId: "navigation",
    contextMenuOrder: 1.5,
    keybindings: [monaco.KeyMod.CtrlCmd | monaco.KeyCode.KeyO],
    run: (editor) => {
      // the examples the side lists, each described by its first line
      const items = LISTED.map(({ name, title }) => ({ label: name, description: title }))
      editor.trigger("", quickInput, (service: any) => {
        service.pick(items, { placeHolder: "Select an example to load" }).then((selected: any) => {
          if (selected) { openExample(selected.label, editor) }
        })
      })
    },
  })
  editor.addAction({
    id: "fluent-save-example",
    label: "Save example",
    keybindings: [monaco.KeyMod.CtrlCmd | monaco.KeyCode.KeyS],
    run: (editor) => setUrl("code", StringSerialize(editor.getModel()?.getValue() ?? "")),
  })
}

// MARK: Page
// The program as it draws, beside its source in one editor: prose – every comment – and each
// cell's value on one side, what wrote them on the other. The source is what is edited; the
// drawn side follows it.
//
// The two are laid out as rows, a cell a row (notebook.ts): the shorter side of a row is
// padded to the taller – the drawn side by its own height, the source by a gap after the
// cell's lines – so a cell and its source start at one height all the way down, and the two
// sides scroll as one page. The row under the pointer is tinted across both sides, and the
// row the cursor is in is marked on both.
//
// A narrow screen shows one side at a time, and a button turns the page over, at the row
// that was on top.

// Shortcuts the browser also wants (Safari especially: ⌘O = open file,
// ⌘S = save page, ⌘P = print). Monaco's own keybindings only hear keys while
// the editor is focused – claim these at the window level, capture phase,
// so they work from anywhere on the page and beat the browser dialog.
// Safari handles ⌘O in its menu BEFORE the page ever sees a keydown, so it
// cannot be intercepted at all there – the ⇧ variants are the escape hatch
// (⌘⇧O opens the gallery everywhere; ⌘⇧P matches VS Code's palette anyway).
const GLOBAL_SHORTCUTS: Record<string, { action: string, withShift?: boolean }> = {
  KeyO: { action: "fluent-load-example", withShift: true },
  KeyS: { action: "fluent-save-example" },
  KeyP: { action: "editor.action.quickCommand", withShift: true },
}

// The one window error the spec itself calls ignorable: Monaco's automaticLayout inside a
// same-frame-resized container (an auto-growing editor cell) reports "ResizeObserver loop
// completed with undelivered notifications", and the dev overlay would block the page.
window.addEventListener("error", (e) => {
  if (String(e.message).includes("ResizeObserver loop")) { e.stopImmediatePropagation(); e.preventDefault() }
}, true)

// The program: from the URL – ?code=, or a gallery ?example= – then every edit. The worker
// runs the latest, cell by cell.
const programInUrl = (): { source: string } | null => {
  const params = new URLSearchParams(window.location.search)
  const code = StringDeserialize(params.get("code") ?? ""), example = params.get("example")
  return code !== "" ? { source: code } : example !== null ? { source: exampleSource(example) } : null
}
const linked = programInUrl()
// ?copybook is the copybook (copybook.tsx): it has no program
const onCopybook = new URLSearchParams(window.location.search).has("copybook")
// ?hand is the copybook's lines in the hand's form (hand.tsx): it has no program
const onHand = new URLSearchParams(window.location.search).has("hand")
// ?canvas is the canvas (canvas.tsx): its lines are the program
const onCanvas = new URLSearchParams(window.location.search).has("canvas")
const program = signal(linked?.source ?? (onCopybook || onHand || onCanvas ? "" : "Tour"))
const blocks = computed(() => blocksOf(program.value))
// How many programs the page has opened: an example, a link gone back to. A program opened
// is not an edit of the one before – the worker keeps none of that one's cells for it, and
// the page draws it anew, from its top – even when its text is the same.
const opened = signal(0)
// The program the value the page holds is of. While it is not the one open – the worker is
// still running that – the page draws no values: the last program's are not this one's.
const valued = signal(0)
// The cells each message to the worker carried, by its number, and the cells the values the
// page holds were computed for: until the values of an edit arrive, the page holds the ones
// of the cells before it.
let sends = 0
const sentCells = new Map<number, string[]>()
const computedFor = signal<string[]>([])
const valuesOf = (sent: number) => {
  computedFor.value = sentCells.get(sent) ?? computedFor.peek()
  for (const earlier of sentCells.keys()) { if (earlier < sent) { sentCells.delete(earlier) } }
}
// which of the values the page holds is each code cell's: none, -1, for a cell not computed yet
const valueAt = computed(() => cellsBefore(computedFor.value, sourcesOf(blocks.value)))
// Each cell's key on the page: the one it had before the edit, where it stands as it was. A
// cell put in, or taken out, leaves the others' rows – and what is drawn in them – in place.
let keyed: { cells: string[], keys: number[] } = { cells: [], keys: [] }, cellsKeyed = 0
const cellKeys = computed(() => {
  const cells = blocks.value.map((cell) => `${cell.kind} ${cell.source}`)
  const keys = cellsBefore(keyed.cells, cells).map((had) => had >= 0 ? keyed.keys[had]! : ++cellsKeyed)
  keyed = { cells, keys }
  return keys
})
function sendProgram() {
  const sources = sourcesOf(blocks.value)
  sentCells.set(++sends, sources)
  toWorker({ t: "cells", sources, opened: opened.value, sent: sends })
}
effect(sendProgram)

// The page's source: the cursor's row is marked by its bar, not by a frame around its line.
// It is as tall as its text and scrolls nothing itself: the page scrolls it, with the
// drawn side.
const SOURCE_OPTIONS: editor.IStandaloneEditorConstructionOptions = {
  ...EDITOR_OPTIONS, renderLineHighlight: "none", stickyScroll: { enabled: false }, overviewRulerLanes: 0,
  scrollbar: { vertical: "hidden", handleMouseWheel: false, alwaysConsumeMouseWheel: false },
}

// Every example by the head of its first line, the gallery's and then the course's – the side
// lists them, and so does ⌘O; the Slovak Math for the Layman and Advent of Code's days open
// by their links alone
const LISTED = Object.entries(EXAMPLES).filter(([name]) => !(name in LAIK || name in ADVENT_DAYS)).map(([name, code]) => {
  const first = code.trim().split("\n")[0] ?? "", title = first.startsWith(";") ? first.replace(/^;\s*(?:# )?/, "") : name
  return { name, title, head: title.split(" – ")[0]! }
})
const SHELVES = [["Gallery", LISTED.filter(({ name }) => !(name in COURSE))], ["Course", LISTED.filter(({ name }) => name in COURSE)]] as const
// whether the examples' side was left open, kept by the browser where it keeps anything
const LISTED_KEY = "fluent:examples"
const wasListed = (): boolean => { try { return localStorage.getItem(LISTED_KEY) === "open" } catch { return false } }

// The examples' side: every example, the one open marked. It stands beside a wide page and
// over a narrow one, where choosing an example closes it.
function Examples({ current, over, close }: { current: string, over: boolean, close: () => void }): JSX.Element {
  const list = useRef<HTMLElement>(null)
  useEffect(() => { list.current?.querySelector("[aria-current]")?.scrollIntoView({ block: "center" }) }, [])
  return (
    <>
      {over && <div className="fixed inset-0 z-20 bg-black/50" onClick={close} />}
      {/* the list scrolls under a head as tall as the button in the corner, which stays clear */}
      <nav ref={list} className={`flex flex-col min-h-0 bg-neutral-950 text-[13px] pt-10 ${over ? "fixed inset-y-0 left-0 z-30 w-72 max-w-[85vw] shadow-lg" : ""}`} data-testid="examples">
        <div className="overflow-y-auto min-h-0 pb-8">{SHELVES.map(([shelf, examples]) => (
          <div key={shelf}>
            <div className="px-3 pt-3 pb-1 text-[11px] font-mono uppercase tracking-wider text-neutral-500">{shelf}</div>
            {examples.map(({ name, title, head }) => (
              <button
                key={name}
                className={`block w-full text-left px-3 py-1 truncate cursor-pointer hover:bg-neutral-800 hover:text-neutral-100 ${name === current ? "text-neutral-100 bg-neutral-800" : "text-neutral-400"}`}
                title={`${title} (${name})`}
                aria-current={name === current ? "page" : undefined}
                data-example={name}
                onClick={() => { openExample(name); if (over) { close() } }}
              >{head}</button>
            ))}
          </div>
        ))}</div>
      </nav>
    </>
  )
}

type Side = "drawn" | "source"

// A code cell's value: the item of the program's value that is its. A cell that gives
// nothing – it is empty, or all comment – shows nothing, and so does one that gives a
// function: that prints as its source, which stands beside it.
const CellValue = memo(function CellValue({ index }: { index: number }): JSX.Element | null {
  useSignals()
  const all = valued.value === opened.value ? resolve(root.desc.value) : undefined, at = valueAt.value[index] ?? -1
  const d = all?.k === "list" && at >= 0 ? all.items[at] : undefined, now = resolve(d)
  if (!d || !now || now.k === "null") { return null }
  // A function with no doc card is drawn as its source – not beside the cell that wrote it.
  // Only a cell that gives such a function reads its source here, and is drawn again as that
  // is typed.
  if (now.k === "function" && !now.doc && now.source !== undefined && (sourcesOf(blocks.value)[index] ?? "").includes(now.source)) { return null }
  return <div className="py-1.5 px-2 min-w-0 overflow-x-auto" data-testid="cell-value"><Drawn d={d} /></div>
})
// a value as it is drawn: drawn again when it is another value, not when a cell elsewhere is edited
const Drawn = memo(function Drawn({ d }: { d: Desc }): JSX.Element {
  return (
    <ErrorBoundary fallbackRender={({ error }) => <ErrorView d={{ k: "error", chain: [{ message: `This view failed: ${(error as Error)?.message ?? error}` }] }} />} resetKeys={[d]}>
      <View d={d} />
    </ErrorBoundary>
  )
})

// A cell as it reads: its prose, or its value – among the comments its source carries, in
// the source's order, so no comment on the source side is missing from this one
const Prose = ({ text }: { text: string }) => text === "" ? null : <div className="px-2 py-1 min-w-0"><Markdown text={text} /></div>
// On a narrow screen no source stands beside the drawn side, so a cell shows its code there,
// between its prose and its value
const DrawnCell = memo(({ kind, source, n, coded }: { kind: NotebookCell["kind"], source: string, n: number, coded: boolean }) => {
  if (kind === "text") { return <Prose text={source} /> }
  const { above, below } = notesOf(source)
  return <><Prose text={above} />{coded && <CellCode code={codeOf(source)} />}<CellValue index={n - 1} /><Prose text={below} /></>
})
// a cell's code on the drawn side, set as a block of code in prose is, with a rule at its left
const CellCode = ({ code }: { code: string }) => (
  <div className="mx-2 my-1 pl-2.5 border-l-2 border-neutral-700" data-testid="cell-code"><SourceView source={code} className="text-[13px] leading-5" /></div>
)

const useMedia = (media: string): boolean => {
  const [matches, setMatches] = useState(() => window.matchMedia(media).matches)
  useEffect(() => {
    const query = window.matchMedia(media), changed = () => setMatches(query.matches)
    query.addEventListener("change", changed)
    return () => query.removeEventListener("change", changed)
  }, [media])
  return matches
}
const NARROW = "(max-width: 767px)"
// a phone on its side: wide enough for both sides, and a few lines tall
const LOW = "(max-height: 500px) and (pointer: coarse)"
// the source where the screen is low: smaller type, and no line numbers
const LOW_SOURCE_OPTIONS: editor.IStandaloneEditorConstructionOptions = {
  ...SOURCE_OPTIONS, fontSize: 12, lineNumbers: "off", folding: false, lineDecorationsWidth: 10, lineNumbersMinChars: 0,
}

// a gap in the source, and the row it pads: -1 is the drawn side's header
type Gap = { id: string, zone: editor.IViewZone & { marginDomNode: HTMLElement }, row: number }

function Page(): JSX.Element {
  useSignals()
  const text = program.value, cells = blocks.value, keys = cellKeys.value, which = opened.value
  // the row the cursor is in
  const [active, setActive] = useState(-1)
  const narrow = useMedia(NARROW), low = useMedia(LOW), [shown, setShown] = useState<Side>("drawn"), [listed, setListed] = useState(wasListed)
  const list = (open: boolean) => { setListed(open); try { localStorage.setItem(LISTED_KEY, open ? "open" : "closed") } catch { /* nowhere to keep it */ } }
  // one sheet scrolls both sides: the drawn side, and the source as tall as its text
  const sheet = useRef<HTMLDivElement>(null), drawn = useRef<HTMLDivElement>(null), lead = useRef<HTMLDivElement>(null)
  const box = useRef<HTMLDivElement>(null), source = useRef<editor.IStandaloneCodeEditor | null>(null)
  const gaps = useRef<Gap[]>([]), queued = useRef(false)
  const tint = useRef<HTMLDivElement>(null), bar = useRef<HTMLDivElement>(null), pointed = useRef(-1)
  // the version of the source the gaps were last placed for, and the rows they were placed beside
  const measured = useRef(-1), rowsMeasured = useRef("")
  const now = useRef({ cells, active, narrow })
  now.current = { cells, active, narrow }
  const failed = valued.value === which ? resolve(root.desc.value) : undefined
  const example = new URLSearchParams(window.location.search).get("example") ?? ""

  // the source is as tall as its text, gaps and all
  const fit = () => { if (box.current && source.current) { box.current.style.height = `${source.current.getContentHeight()}px`; slide(true) } }
  // The editor is a window onto the source, three screens tall, standing where the sheet is,
  // scrolled so that each line stands where it is on the sheet: it draws only the lines in it,
  // and moves with the sheet in every frame. Near its edge it is moved on, which changes
  // nothing on the screen.
  const win = useRef<HTMLDivElement>(null), windowAt = useRef(0), sliding = useRef(false)
  const slide = (moved = false) => {
    const ed = source.current, w = win.current, pane = sheet.current, b = box.current
    if (!ed || !w || !pane || !b) { return }
    const screen = pane.clientHeight, content = ed.getContentHeight(), height = Math.min(3 * screen, content)
    const seen = pane.getBoundingClientRect().top - b.getBoundingClientRect().top
    const at = Math.max(0, Math.min(seen - screen, content - height))
    // it stays while the screen is half a screen or more inside it – or at the source's own end
    const top = windowAt.current, bottom = top + height
    const near = (top > 0 && seen - top < screen / 2) || (bottom < content && bottom - (seen + screen) < screen / 2)
    if (!moved && !near && w.offsetHeight === height) { return }
    windowAt.current = at
    Object.assign(w.style, { top: `${at}px`, height: `${height}px` })
    ed.layout()
    sliding.current = true
    ed.setScrollTop(at, monaco.editor.ScrollType.Immediate)
    sliding.current = false
    ed.render(true)
  }
  // What takes focus in the source – its input, its find box – the browser scrolls the sheet
  // to, before the cursor is there: the sheet stays where it stood when it was last drawn.
  const stood = useRef(0), held = useRef<number | null>(null)
  const stay = () => {
    const pane = sheet.current
    if (pane && held.current !== null) { pane.scrollTop = held.current }
    held.current = null
  }
  const hold = () => { held.current = stood.current; queueMicrotask(stay) }
  // The source scrolls nothing itself, so the sheet goes where the cursor does: to its
  // line when that is off the screen, and to the top with the first line.
  const reveal = (line: number) => {
    const pane = sheet.current, ed = source.current
    if (!pane || !ed) { return }
    stay()
    const top = line === 1 ? 0 : ed.getTopForLineNumber(line), bottom = ed.getBottomForLineNumber(line)
    if (top < pane.scrollTop) { pane.scrollTop = top } else if (bottom > pane.scrollTop + pane.clientHeight) { pane.scrollTop = bottom - pane.clientHeight }
  }

  // the row a line of the source is in: its cell's, or the cell's above a blank line
  const rowAt = (line: number) => now.current.cells.findLastIndex((cell) => cell.from <= line)

  // A tint across the row under the pointer, both sides and its gap, and a bar beside the
  // source of the cursor's row: laid over the sheet where the row stands, not into the editor,
  // which draws every line again when a decoration changes
  const place = (el: HTMLDivElement | null, row: number) => {
    const at = row < 0 || now.current.narrow ? null : drawn.current?.querySelector<HTMLElement>(`[data-cell="${row}"]`)
    if (!el) { return }
    el.hidden = !at
    if (at) { Object.assign(el.style, { top: `${at.offsetTop}px`, height: `${at.offsetHeight}px` }); el.dataset.row = String(row) }
  }
  const point = (row: number) => { pointed.current = row; place(tint.current, row) }
  const mark = () => {
    place(tint.current, pointed.current)
    place(bar.current, now.current.active)
    if (bar.current && source.current) { bar.current.style.left = `${source.current.getLayoutInfo().decorationsLeft + 3}px` }
  }

  // Each row as tall as its taller side. The source is measured line by line, each as tall as
  // it wraps to, so no gap is in the measure: an edit moves the gaps before this hears of
  // it. A side shown alone has no rows to keep: each is as tall as it is.
  // `atOnce` is for the gaps the editor's own frame would draw too late – it has drawn its
  // frame already, or the rows themselves have changed: it draws them now.
  const align = (atOnce = false) => {
    const pane = drawn.current, ed = source.current, model = ed?.getModel(), { cells, narrow } = now.current
    const rows = pane ? [...pane.querySelectorAll<HTMLElement>("[data-cell]")] : []
    if (!pane || !ed || !model || !lead.current || rows.length !== cells.length) { return }
    const want: { after: number, height: number, row: number }[] = []
    if (narrow) {
      for (const row of rows) { row.style.height = "" }
    } else if (cells.length) {
      // through[l]: how tall the first l lines are together
      const last = model.getLineCount(), through = [0]
      for (let line = 1; line <= last; line++) { through.push(through[line - 1]! + ed.getBottomForLineNumber(line) - ed.getTopForLineNumber(line)) }
      // the first cell's source stands where its drawing does, under the drawn side's header
      const inset = box.current!.getBoundingClientRect().top - pane.getBoundingClientRect().top
      const head = lead.current.offsetHeight - (inset + ed.getOption(monaco.editor.EditorOption.padding).top + through[cells[0]!.from]!)
      if (head > 0.5) { want.push({ after: 0, height: head, row: -1 }) }
      // every drawing's height, read before any row's is set: a read after a write lays the
      // page out again, once a row
      const drawings = rows.map((row) => (row.firstElementChild as HTMLElement).offsetHeight)
      cells.forEach((cell, i) => {
        const written = through[i < cells.length - 1 ? cells[i + 1]!.from : last]! - through[cell.from]!
        const row = rows[i]!, height = Math.ceil(Math.max(written, drawings[i]!))
        row.style.height = `${height}px`
        if (height - written > 0.5) { want.push({ after: i < cells.length - 1 ? cells[i + 1]!.from : last, height: height - written, row: i }) }
      })
    }
    // A row's gap stays the gap it is, moved and resized where it stands: a gap taken out and
    // put back is not there for a frame, and all under it jumps.
    // After an edit every gap is put where it belongs: the editor has moved some by its own rules.
    const had = new Map(gaps.current.map((gap) => [gap.row, gap])), edited = model.getVersionId() !== measured.current
    measured.current = model.getVersionId()
    const kept = (w: typeof want[number]) => { const gap = had.get(w.row); return gap && gap.zone.afterLineNumber === w.after && Math.abs((gap.zone.heightInPx ?? 0) - w.height) <= 0.5 }
    if (edited || want.length !== gaps.current.length || !want.every(kept)) {
      ed.changeViewZones((to) => {
        const now = want.map(({ after, height, row }) => {
          const gap = had.get(row)
          had.delete(row)
          if (!gap) {
            const zone = { afterLineNumber: after, heightInPx: height, domNode: document.createElement("div"), marginDomNode: document.createElement("div") }
            return { id: to.addZone(zone), zone, row }
          }
          Object.assign(gap.zone, { afterLineNumber: after, heightInPx: height })
          to.layoutZone(gap.id)
          return gap
        })
        for (const { id } of had.values()) { to.removeZone(id) }
        gaps.current = now
      })
      // left to the editor's next frame, the source would stand a frame behind the drawn side
      if (atOnce) { ed.render() }
    }
    mark()
    stand()
  }
  // The row at the top of the sheet stays where it stands when rows above it change height –
  // values arriving, a picture drawn: the sheet's own anchoring would move it, and a frame later
  const anchor = useRef({ row: 0, above: 0 })
  const rowsOf = () => drawn.current ? [...drawn.current.querySelectorAll<HTMLElement>("[data-cell]")] : []
  const note = () => {
    const pane = sheet.current, rows = rowsOf()
    if (!pane || now.current.narrow || !rows.length) { return }
    let lo = 0, hi = rows.length - 1
    while (lo < hi) { const mid = (lo + hi) >> 1; if (rows[mid]!.offsetTop + rows[mid]!.offsetHeight > pane.scrollTop) { hi = mid } else { lo = mid + 1 } }
    anchor.current = { row: lo, above: pane.scrollTop - rows[lo]!.offsetTop }
  }
  const stand = () => {
    const pane = sheet.current, row = rowsOf()[anchor.current.row]
    if (!pane || now.current.narrow || !row) { return }
    const top = row.offsetTop + anchor.current.above
    if (Math.abs(top - pane.scrollTop) > 0.5) { pane.scrollTop = top }
  }
  const realign = () => {
    if (queued.current) { return }
    queued.current = true
    requestAnimationFrame(() => { queued.current = false; align(true) })
  }
  // The rows are measured again when the source changes, in the task that changed it: the
  // editor draws its new line and the gap that makes room for it in one frame, so nothing
  // under a line typed or taken away moves. And when anything drawn changes size, before
  // that size is painted – which is after the editor's frame.
  useLayoutEffect(() => {
    const rows = keys.join()
    align(rows !== rowsMeasured.current)
    rowsMeasured.current = rows
  }, [text, narrow])
  useLayoutEffect(() => {
    const watch = new ResizeObserver(() => align(true))
    drawn.current?.querySelectorAll("[data-cell] > *").forEach((cell) => watch.observe(cell))
    if (drawn.current) { watch.observe(drawn.current) }
    return () => watch.disconnect()
  }, [cells, narrow])
  useEffect(mark, [cells, active])
  // a program opened is read from its top
  useEffect(() => { if (sheet.current) { sheet.current.scrollTop = 0 } }, [which])

  useEffect(() => {
    const onKeyDown = (e: KeyboardEvent) => {
      const shortcut = (e.metaKey || e.ctrlKey) && !e.altKey ? GLOBAL_SHORTCUTS[e.code] : undefined
      if (!shortcut || !mainEditor || (e.shiftKey && !shortcut.withShift)) { return }
      e.preventDefault()
      // Monaco would fire the same action again
      e.stopPropagation()
      mainEditor.focus()
      mainEditor.getAction(shortcut.action)?.run()
    }
    // back and forward restore the program from the URL; pushState (⌘S) fires nothing,
    // and the editor already holds that program. A program the editor already shows is
    // left as it is: nothing would be sent, and the link's version would wait for the
    // next edit.
    const onPopState = () => { const l = programInUrl(); if (l && l.source !== program.peek()) { batch(() => { opened.value++; program.value = l.source }) } }
    window.addEventListener("keydown", onKeyDown, true)
    window.addEventListener("popstate", onPopState)
    return () => {
      window.removeEventListener("keydown", onKeyDown, true)
      window.removeEventListener("popstate", onPopState)
    }
  }, [])

  // A finger on the source scrolls the sheet, as it does on the drawn side: the editor would
  // take the swipe for a scroll of its own, which the sheet holds still. A tap puts the
  // cursor where it touched – unless it only stopped the sheet from scrolling on.
  const sourceSide = useRef<HTMLDivElement>(null), scrolledAt = useRef(0)
  useEffect(() => {
    const side = sourceSide.current
    if (!side) { return }
    let tap: { x: number, y: number, at: number } | null = null
    const start = (e: TouchEvent) => {
      e.stopPropagation()
      const touch = e.touches.length === 1 ? e.touches[0] : undefined
      tap = touch && performance.now() - scrolledAt.current > 250 ? { x: touch.clientX, y: touch.clientY, at: performance.now() } : null
    }
    const move = (e: TouchEvent) => {
      e.stopPropagation()
      const touch = e.touches[0]
      if (tap && touch && Math.hypot(touch.clientX - tap.x, touch.clientY - tap.y) > 10) { tap = null }
    }
    const end = (e: TouchEvent) => {
      e.stopPropagation()
      const ed = source.current, touch = e.changedTouches[0], was = tap
      tap = null
      if (!ed || !touch || !was || performance.now() - was.at > 500) { return }
      const target = ed.getTargetAtClientPoint(touch.clientX, touch.clientY)
      if (target?.position) { ed.setPosition(target.position); ed.focus() }
    }
    const cancel = (e: TouchEvent) => { e.stopPropagation(); tap = null }
    const options = { capture: true, passive: true }
    const handlers = [["touchstart", start], ["touchmove", move], ["touchend", end], ["touchcancel", cancel]] as const
    for (const [type, handler] of handlers) { side.addEventListener(type, handler, options) }
    return () => { for (const [type, handler] of handlers) { side.removeEventListener(type, handler, options) } }
  }, [])

  // the page turned over: the row on top of the side that was shown is on top of the other
  const turn = () => {
    const pane = sheet.current, ed = source.current, to: Side = shown === "drawn" ? "source" : "drawn"
    if (!pane || !drawn.current || !ed) { return }
    const rows = [...drawn.current.querySelectorAll<HTMLElement>("[data-cell]")]
    const lineTop = (row: number) => ed.getTopForLineNumber(now.current.cells[row]!.from + 1)
    const row = shown === "drawn" ? rows.findIndex((r) => r.offsetTop + r.offsetHeight > pane.scrollTop) : now.current.cells.findLastIndex((_, i) => lineTop(i) <= pane.scrollTop + 1)
    setShown(to)
    // the side is laid out once it is on the page
    requestAnimationFrame(() => requestAnimationFrame(() => {
      // the source was not on the page: it wraps to its width, and is as tall as that makes it
      if (to === "source") { ed.layout(); fit() }
      pane.scrollTop = to === "drawn" ? rows[row]?.offsetTop ?? 0 : row < 0 ? 0 : lineTop(row)
    }))
  }
  const hidden = (side: Side) => narrow && shown !== side ? "hidden" : ""

  let n = 0
  return (
    // A phone's screen runs under its camera and its corners: the page stands inside its safe area
    <div className="absolute inset-0 z-50 bg-neutral-900 text-white grid pl-[env(safe-area-inset-left)] pr-[env(safe-area-inset-right)]" style={{ gridTemplateColumns: `${listed && !narrow ? "15rem " : ""}minmax(0, 1fr)` }} data-split data-low={low || undefined}>
      {/* in the corner, whatever is scrolled: every example, by name – the editor's ⌘O for a pointer, and for a phone; on a phone on its side, in the margin its camera leaves */}
      <button className="fixed left-[max(0.5rem,calc(env(safe-area-inset-left)-2.25rem))] top-[max(0.5rem,env(safe-area-inset-top))] z-40 w-7 h-7 rounded bg-neutral-900/80 text-neutral-400 hover:bg-neutral-800 hover:text-neutral-100 cursor-pointer" onClick={() => list(!listed)} aria-label="examples" aria-expanded={listed} data-testid="examples-toggle">☰</button>
      {listed && <Examples current={example} over={narrow} close={() => list(false)} />}
      <div ref={sheet} className="overflow-y-auto overscroll-none [overflow-anchor:none] min-h-0" onScroll={() => { stood.current = sheet.current!.scrollTop; scrolledAt.current = performance.now(); note(); slide() }} data-testid="split-sheet">
      <div className="grid relative" style={{ gridTemplateColumns: narrow ? "minmax(0, 1fr)" : "minmax(0, 1fr) minmax(0, 1fr)" }}>
      <div ref={tint} className="row-pointed absolute inset-x-0 z-10 pointer-events-none" hidden data-testid="row-tint" />
      {/* The pointer is heard as the editor hears it, by the mouse's events, and on every move:
          a browser sends the pointer's enter before the mouse's leave, and the editor's leave
          would take the tint from the row the pointer has come to. */}
      <div ref={drawn} className={`relative min-w-0 overflow-x-auto ${hidden("drawn")}`} onMouseLeave={() => point(-1)} data-testid="split-drawn">
        <div className="pb-[100vh]">
          {/* the room the examples' button stands over while the page is at its top; scrolled, a wide page's left margin is under it */}
          <div ref={lead} className="h-10" />
          {failed?.k === "error" && <div className={low ? "px-1" : "px-1 sm:pl-10 sm:pr-4"}><ErrorView d={failed} /></div>}
          <div key={which} data-testid="split-cells">{cells.map((cell, i) => (
            <div
              key={keys[i]}
              data-cell={i}
              className={`border-l-2 ${low ? "px-1" : "pl-1 pr-1 sm:pl-10 sm:pr-4"} ${i === active ? "border-[#3987e5]" : "border-transparent"}`}
              onMouseMove={() => point(i)}
            >
              <div className="flow-root"><DrawnCell kind={cell.kind} source={cell.source} n={cell.kind === "code" ? ++n : 0} coded={narrow} /></div>
            </div>
          ))}</div>
        </div>
      </div>
      {/* either side scrolls a screen past its end */}
      <div ref={sourceSide} className={`relative min-w-0 pb-[100vh] ${hidden("source")}`} onFocusCapture={hold} data-testid="split-source">
        <div ref={bar} className="row-active absolute z-10 w-[2px] pointer-events-none" hidden data-testid="row-bar" />
        <div ref={box} className="relative">
        <div ref={win} className="absolute inset-x-0 top-0 h-full">
        <CodeEditorView
          value={text}
          onChange={(next) => { program.value = next }}
          auto={false}
          options={low ? LOW_SOURCE_OPTIONS : SOURCE_OPTIONS}
          frame=""
          mounted={(ed) => {
            source.current = ed
            ed.createContextKey(PAGE_SOURCE, true)
            ed.onDidContentSizeChange(fit)
            fit()
            ed.onDidChangeCursorPosition((e) => { setActive(rowAt(e.position.lineNumber - 1)); reveal(e.position.lineNumber) })
            // over a gap the pointer is on the row the gap pads
            ed.onMouseMove(({ target }) => {
              const line = target.type === monaco.editor.MouseTargetType.CONTENT_VIEW_ZONE ? target.detail.afterLineNumber : target.position?.lineNumber
              point(line === undefined ? -1 : rowAt(line - 1))
            })
            ed.onMouseLeave(() => point(-1))
            ed.onDidLayoutChange(realign)
            // scrolled by itself – to the cursor, which takes the sheet along – it stands where the sheet is again
            ed.onDidScrollChange((e) => { if (!sliding.current && e.scrollTopChanged) { slide(true) } })
            realign()
          }}
        />
        </div>
        </div>
      </div>
      </div>
      </div>
      {narrow && (
        <button className="fixed right-[calc(0.75rem+env(safe-area-inset-right))] bottom-[calc(0.75rem+env(safe-area-inset-bottom))] z-10 px-3 py-1.5 rounded-full bg-neutral-800 text-neutral-200 text-xs font-mono shadow-lg cursor-pointer" onClick={turn} data-testid="turn">
          {shown === "drawn" ? "source" : "page"}
        </button>
      )}
    </div>
  )
}

// what a page of the pen needs of the playground: a value's view, the editor's colors, the worker to run and to parse, and the cells its values are of
const toPage = { View, colorsOf, run: (source: string) => { program.value = source }, parse: (source: string) => toWorker({ t: "parse", source }), ran: () => computedFor.value }
createRoot(document.getElementById("root")!).render(onCopybook ? <Copybook /> : onHand ? <Hand /> : onCanvas ? <Canvas {...toPage} /> : <Page />)
