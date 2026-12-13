// IDE tests: real Chromium and WebKit against the real dev server (playwright.config.ts
// boots it on :3210). Covers what tests.ts structurally can't – Monaco, the
// output panel, reactive islands, canvas renderers, media sources.
// Run with `bun run test:browser`; `bunx playwright install chromium webkit` once.
import { test, expect, type Locator, type Page } from "@playwright/test"

// The dev server injects a <bun-hmr> status overlay that sits above the page
// and swallows pointer events once it has rendered. It is harness chrome, not
// app UI, so tests take it out of the hit-testing path.
const hideDevOverlay = (page: Page) =>
  page.addStyleTag({ content: "bun-hmr { display: none !important; pointer-events: none !important }" })

// mirror of client.tsx's StringSerialize (js-base64 encodeURI = unpadded base64url), in
// today's version of Fluent
const open = async (page: Page, code: string) => {
  const response = await page.goto(`/?code=${Buffer.from(code).toString("base64url")}`)
  await hideDevOverlay(page)
  return response
}

// the drawn side – scoped so the source's text and line numbers never match
const panel = (page: Page) => page.getByTestId("split-cells")

// What the screen shows over an element, whoever painted it: its pixels' bytes, RGBA
const screenOf = async (element: Locator): Promise<{ width: number, data: number[] }> => {
  const png = (await element.screenshot()).toString("base64")
  return element.page().evaluate(async (b64) => {
    const img = new Image()
    img.src = `data:image/png;base64,${b64}`
    await img.decode()
    const copy = document.createElement("canvas")
    copy.width = img.width
    copy.height = img.height
    const ctx = copy.getContext("2d")!
    ctx.drawImage(img, 0, 0)
    return { width: img.width, data: [...ctx.getImageData(0, 0, copy.width, copy.height).data] }
  }, png)
}
// How far apart the darkest and the brightest red on screen are, over an element; a blank
// canvas is 0
const spreadOf = async (element: Locator): Promise<number> => {
  const { data } = await screenOf(element)
  let min = 255, max = 0
  for (let i = 0; i < data.length; i += 4) {
    min = Math.min(min, data[i]!)
    max = Math.max(max, data[i]!)
  }
  return max - min
}

test("evaluates a program and renders the result", async ({ page }) => {
  await open(page, "1 + 1")
  await expect(panel(page)).toContainText("2")
})

test("a program imports a file of the site by its address, and has the words it took", async ({ page }) => {
  // the address is the deployed site's; the worker reads the file from the site it runs on
  const read: string[] = []
  page.on("request", (request) => { if (request.url().endsWith(".fluent")) { read.push(new URL(request.url()).pathname) } })
  await open(page, `(:unit, :cross): import("https://mlajtos.github.io/fluent/examples/rays.fluent"),\nΣ(unit([3, 0, 4]) * 5 + cross([1, 0, 0], [0, 1, 0]))`)
  await expect(panel(page)).toHaveText("8")
  expect(read).toEqual(["/examples/rays.fluent"])
})

test("typing re-renders the editor, not the output", async ({ page }) => {
  // regression: the page read the program, so every keystroke re-rendered the whole
  // output (12 keystrokes redrew 4 plots 52 times). React reports each commit to a
  // devtools hook; a cell's value got new props exactly when its parent re-rendered it.
  await page.addInitScript(() => {
    const w = window as unknown as { __outputRenders: number, __outputSeen: boolean, __REACT_DEVTOOLS_GLOBAL_HOOK__: unknown }
    w.__outputRenders = 0
    let props: unknown
    type Fiber = { type?: { name?: string }, memoizedProps: unknown, child: Fiber | null, sibling: Fiber | null }
    const find = (f: Fiber | null): Fiber | null => {
      for (; f; f = f.sibling) {
        // the bundler may number the name
        if (/^CellValue\d*$/.test(f.type?.name ?? "")) { return f }
        const inner = find(f.child)
        if (inner) { return inner }
      }
      return null
    }
    w.__REACT_DEVTOOLS_GLOBAL_HOOK__ = {
      supportsFiber: true, renderers: new Map(), inject: () => 1, onCommitFiberUnmount() { }, onPostCommitFiberRoot() { },
      onCommitFiberRoot(_: number, root: { current: Fiber }) {
        const panel = find(root.current)
        if (panel) { w.__outputSeen = true }
        if (panel && props !== undefined && panel.memoizedProps !== props) { w.__outputRenders++ }
        props = panel?.memoizedProps
      },
    }
  })
  await open(page, "1 + 1")
  await expect(panel(page)).toContainText("2")
  await page.locator(".monaco-editor .view-line").first().click()
  await page.keyboard.press("End")
  const before = await page.evaluate(() => (window as unknown as { __outputRenders: number }).__outputRenders)
  await page.keyboard.type(" ; abcdef", { delay: 30 })
  await page.waitForTimeout(500)
  expect(await page.evaluate(() => (window as unknown as { __outputRenders: number }).__outputRenders)).toBe(before)
  expect(await page.evaluate(() => (window as unknown as { __outputSeen: boolean }).__outputSeen)).toBe(true)
})

test("the worker parses, its errors mark the editor, and the page bundles no parser", async ({ page }) => {
  // regression: the page imported language.ts – ohm, the grammar, the engine – to parse
  // every keystroke itself (29 ms a key on error-diffusion)
  await open(page, "1 + (")
  await expect(page.locator(".monaco-editor .squiggly-error").first()).toBeAttached()
  const src = await page.locator("script[type=module][src]").first().getAttribute("src")
  expect(await (await page.request.get(src!)).text()).not.toContain("ListOf<Expr")
})

test("an escaped quote doesn't end a string's highlighting", async ({ page }) => {
  await open(page, '"a \\" b" + 1')
  // the `1` after the string is a number, not more string
  const tokens = page.locator(".monaco-editor .view-line span span")
  await expect.poll(() => tokens.evaluateAll((spans) => spans.map((s) => [s.textContent?.trim(), getComputedStyle(s).color])))
    .toContainEqual(["1", "rgb(10, 129, 239)"])
})

test("a - glued after a value is colored as the operator it is", async ({ page }) => {
  await open(page, "t: 5, (t-0.01, t - -0.01)")
  const tokens = page.locator(".monaco-editor .view-line span span")
  const colored = () => tokens.evaluateAll((spans) => spans.map((s) => [s.textContent?.trim(), getComputedStyle(s).color]))
  // t-0.01 subtracts: the number is 0.01; a spaced -0.01 is a negative number
  await expect.poll(colored).toContainEqual(["0.01", "rgb(10, 129, 239)"])
  await expect.poll(colored).toContainEqual(["-0.01", "rgb(10, 129, 239)"])
})

test("a function is drawn as its doc card, and one with no card as its source – when another cell wrote that", async ({ page }) => {
  await open(page, 'f: { a | a + 1 },\n\ndouble: { x | x * 2 } doc ("x twice", "double(2) = 4"),\n\nf\n\nsoftmax')
  const values = page.getByTestId("cell-value")
  // the first cell wrote its function, and there is nothing more to say of it
  await expect(values).toHaveCount(3)
  // the second wrote its function too: the card is what the page adds
  await expect(values.nth(0)).toContainText("x twice")
  await expect(values.nth(0)).not.toContainText(/x\s*\*\s*2/)
  // a function another cell wrote is drawn as it was written
  await expect(values.nth(1)).toContainText(/a\s*\+\s*1/)
  // one of the Prelude's: its card says what it does, and its source is not added to that
  await expect(values.nth(2)).toContainText("softmax(x, axis?)")
  await expect(values.nth(2)).not.toContainText("cond(")
})

test("F12 on a name goes to the place the text binds it, and pointing at a name shows how it is called and its card", async ({ page }) => {
  await open(page, 'double: { x | x * 2 } doc ("Twice the number.", "double(2) = 4"),\n\nlimit: 16,\n\ndouble(limit)')
  await expect(panel(page)).toContainText("32")
  type Editor = {
    getModel(): { findMatches(text: string, ...rest: unknown[]): { range: { startLineNumber: number, startColumn: number } }[] }
    getPosition(): { lineNumber: number, column: number }
    setPosition(position: { lineNumber: number, column: number }): void
    getScrolledVisiblePosition(position: { lineNumber: number, column: number }): { left: number, top: number, height: number }
    getDomNode(): HTMLElement
    focus(): void
  }
  // the cursor goes to a text of the source, and the pointer's place over it is given back
  const at = (use: string) => page.evaluate((use) => {
    const ed = (globalThis as unknown as { __fluentEditor: () => Editor }).__fluentEditor()
    const { startLineNumber: lineNumber, startColumn: column } = ed.getModel().findMatches(use, false, false, true, null, false)[0]!.range
    ed.setPosition({ lineNumber, column })
    ed.focus()
    const seen = ed.getScrolledVisiblePosition({ lineNumber, column }), box = ed.getDomNode().getBoundingClientRect()
    return { x: box.left + seen.left + 4, y: box.top + seen.top + seen.height / 2 }
  }, use)
  const cursor = () => page.evaluate(() => { const p = (globalThis as unknown as { __fluentEditor: () => Editor }).__fluentEditor().getPosition(); return [p.lineNumber, p.column] })
  // the names come with the text's parse, a moment after the page opens
  const goes = (use: string, to: number[]) => expect(async () => {
    await at(use)
    await page.keyboard.press("F12")
    await expect.poll(cursor, { timeout: 1000 }).toEqual(to)
  }).toPass()
  await goes("double(limit)", [1, 1])
  await goes("limit)", [3, 1])
  // a name the text does not bind stays where it is
  await at("* 2")
  await page.keyboard.press("F12")
  await expect.poll(cursor).toEqual([1, 17])
  const { x, y } = await at("double(limit)")
  await page.mouse.move(x - 100, y + 100)
  await page.mouse.move(x, y, { steps: 6 })
  const card = page.locator(".monaco-hover:not(.hidden)")
  await expect(card).toContainText("double(x)")
  await expect(card).toContainText("Twice the number.")
  await expect(card).toContainText("double(2) = 4")
})

test("a cell that defines a function draws nothing, and a cell's Error marks its own text in the source", async ({ page }) => {
  await open(page, "f: { a | a + 1 },\n\nnope + 1,\n\nf(2)")
  const values = page.getByTestId("cell-value"), source = page.getByTestId("split-source")
  await expect(values).toHaveCount(2)
  await expect(values.nth(1)).toContainText("3")
  // hovering the Error highlights nope, on the line of the source that wrote it
  await values.nth(0).locator("li").hover()
  await expect(source.locator(".ast-hover-highlight")).toBeVisible()
  const top = (of: Locator) => of.evaluate((e) => Math.round(e.getBoundingClientRect().top))
  // the editor draws its overlays anew when a mark changes: measured until both stand
  await expect.poll(async () => await top(source.locator(".ast-hover-highlight")) - await top(source.locator(".view-line", { hasText: "nope" }))).toBe(0)
})

test("the examples' side opens any example, and prose shows Python in an editor's colors", async ({ page }) => {
  await open(page, "; A text cell\n; ```python\n; for i in range(3): np.sum(a)\n; ```\n\n1 + 1")
  const drawn = page.getByTestId("split-drawn")
  // a keyword, a called name and a variable each in its own color, whichever theme an editor has set
  const colored = () => drawn.locator("[data-cell] [data-code] span span").evaluateAll((spans) => spans.map((s) => [s.textContent, getComputedStyle(s).color]))
  await expect.poll(colored).toContainEqual(["for", "rgb(197, 134, 192)"])
  await expect.poll(colored).toContainEqual(["range", "rgb(220, 220, 170)"])
  await expect.poll(colored).toContainEqual(["np", "rgb(156, 220, 254)"])
  // the examples' side opens an example and marks it, and back returns
  const examples = page.getByTestId("examples"), toggle = page.getByTestId("examples-toggle")
  await expect(examples).toHaveCount(0)
  await toggle.click()
  expect(await examples.locator("[data-example]").count()).toBeGreaterThan(100)
  await examples.locator('[data-example="REPL"]').click()
  await expect(page).toHaveURL(/\?example=REPL$/)
  await expect(drawn.locator("[data-cell]").first()).toContainText("Multi-cell REPL")
  await expect(examples.locator("[aria-current]")).toHaveAttribute("data-example", "REPL")
  // beside the page it takes its width from both sides alike, and the source wraps to what is left
  const widths = () => page.evaluate(() => ["examples", "split-drawn", "split-source"].map((id) => Math.round(document.querySelector(`[data-testid="${id}"]`)!.getBoundingClientRect().width)))
  const [side, left, right] = await widths()
  expect(side).toBe(240)
  expect(left).toBe(right)
  expect(side! + left! + right!).toBe(page.viewportSize()!.width)
  await expect.poll(() => page.getByTestId("split-source").locator(".monaco-editor").first().evaluate((e) => Math.round(e.getBoundingClientRect().width))).toBe(right)
  // its button stays in the corner when the page is scrolled
  await page.getByTestId("split-sheet").evaluate((pane) => { pane.scrollTop = 300 })
  const corner = (await toggle.boundingBox())!
  expect(corner.x).toBeLessThan(16)
  expect(corner.y).toBeLessThan(16)
  // it stays open over a reload, and closes by its button
  await page.reload()
  await expect(examples.locator("[aria-current]")).toHaveAttribute("data-example", "REPL")
  await toggle.click()
  await expect(examples).toHaveCount(0)
  await page.goBack()
  await expect(drawn.locator("[data-cell]").first()).toContainText("A text cell")
})

test("a program opened is not an edit of the one before: it has none of its values, and is read from its top", async ({ page }) => {
  // `between` is a statement the second program has: a second of work before it has a value
  const program = (words: string, between = "") => `n: $0,\n${between}(Button("more", { n← n + 5 }), n)\n\n${Array.from({ length: 40 }, (_, i) => `; ${words} ${i}`).join("\n\n")}`
  await open(page, program("line"))
  const drawn = page.getByTestId("split-drawn"), values = page.getByTestId("cell-value")
  await drawn.getByRole("button", { name: "more" }).click()
  await expect(values.first()).toContainText("5")
  await page.getByTestId("split-sheet").evaluate((pane) => { pane.scrollTop = 500 })
  // another program, with the cell written the same, comes by the browser's back
  const other = `/?code=${Buffer.from(program("other", "slow: #(0 ..< (Σ(rand([700, 700]) · rand([700, 700])) > 0 + 2)),\n")).toString("base64url")}`
  await page.evaluate((url) => { history.pushState({}, "", url); history.pushState({}, "", "/?example=REPL"); history.back() }, other)
  await expect(drawn).toContainText("other 3")
  // while it runs the page draws no value: the last program's are not its own
  await expect(values).toHaveCount(0)
  await expect(values.first()).toContainText("0")
  await expect(values.first()).not.toContainText("5")
  await expect.poll(() => page.getByTestId("split-sheet").evaluate((pane) => pane.scrollTop)).toBe(0)
})

test("on a narrow screen the examples' side lies over the page, and closes when an example is chosen", async ({ page }) => {
  await page.setViewportSize({ width: 400, height: 700 })
  await open(page, "1 + 1")
  await page.getByTestId("examples-toggle").click()
  const examples = page.getByTestId("examples")
  await expect(examples).toBeVisible()
  expect(await page.getByTestId("split-drawn").evaluate((e) => Math.round(e.getBoundingClientRect().width))).toBe(400)
  await examples.locator('[data-example="REPL"]').click()
  await expect(page).toHaveURL(/\?example=REPL$/)
  await expect(examples).toHaveCount(0)
})

test("the page shows a program's prose and values beside its source, row by row, and the source is what is edited", async ({ page }) => {
  // thirty cells, a text and a code in turns
  await open(page, Array.from({ length: 15 }, (_, i) => `; ## Part ${i}\n; words\n\nx${i}: ${i} + 100,`).join("\n\n"))
  const drawn = page.getByTestId("split-drawn"), source = page.getByTestId("split-source")
  await expect(drawn.locator("[data-cell]")).toHaveCount(30)
  // the drawn side holds no source: prose, and each code cell's value
  await expect(drawn.getByTestId("cell-value")).toHaveCount(15)
  await expect(drawn.locator(".monaco-editor")).toHaveCount(0)
  // how far a cell's drawing stands from the source line it starts with, in pixels
  const apart = (cell: number, line: string) => page.evaluate(([cell, line]) => {
    const row = document.querySelector(`[data-testid="split-drawn"] [data-cell="${cell}"]`)!.getBoundingClientRect().top
    const lines = [...document.querySelectorAll('[data-testid="split-source"] .view-line')]
    const written = lines.find((l) => (l.textContent ?? "").replace(/\u00a0/g, " ") === line)
    return written ? Math.abs(written.getBoundingClientRect().top - row) : Infinity
  }, [cell, line] as const)
  await expect.poll(() => apart(0, "; ## Part 0")).toBeLessThan(2)
  await expect.poll(() => apart(3, "x1: 1 + 100,")).toBeLessThan(2)
  // Both sides stand on one sheet, which is all that scrolls: scrolled, a row's two sides are
  // together at once – measured in the task that scrolled, before any script could follow
  const sheet = page.getByTestId("split-sheet")
  expect(await sheet.evaluate((pane) => {
    pane.scrollTop = (pane.querySelector('[data-cell="20"]') as HTMLElement).offsetTop - 40
    const line = [...document.querySelectorAll('[data-testid="split-source"] .view-line')].find((l) => (l.textContent ?? "").replace(/\u00a0/g, " ") === "; ## Part 10")!
    return [pane.scrollTop > 0, Math.abs(line.getBoundingClientRect().top - pane.querySelector('[data-cell="20"]')!.getBoundingClientRect().top) < 2]
  })).toEqual([true, true])
  await expect.poll(() => apart(23, "x11: 11 + 100,")).toBeLessThan(2)
  // the wheel scrolls the sheet from either side, over a value too
  for (const side of [drawn.getByTestId("cell-value").nth(11), source.locator(".view-line", { hasText: "x11: 11 + 100," })]) {
    const from = await sheet.evaluate((pane) => pane.scrollTop)
    await side.hover()
    await page.mouse.wheel(0, 100)
    await expect.poll(() => sheet.evaluate((pane) => pane.scrollTop)).toBe(from + 100)
  }
  // the source takes the cursor where it is pressed, and the sheet stays where it stands
  const stood = await sheet.evaluate((pane) => pane.scrollTop)
  await source.locator(".view-line", { hasText: "x11: 11 + 100," }).click()
  await page.waitForTimeout(100)
  expect(await sheet.evaluate((pane) => pane.scrollTop)).toBe(stood)
  // the source back at its top, by the cursor: the sheet goes there
  await source.locator(".view-line").nth(5).click()
  // Monaco reads a Macintosh user agent as macOS, and Playwright's WebKit reports one on every OS
  await page.keyboard.press(await page.evaluate(() => navigator.userAgent.includes("Macintosh")) ? "Meta+ArrowUp" : "Control+Home")
  await expect.poll(() => page.getByTestId("split-sheet").evaluate((pane) => pane.scrollTop)).toBe(0)
  // an edit of the source redraws its cell, and the cursor's row is marked on both sides
  await source.locator(".view-line", { hasText: "x0: 0 + 100," }).click()
  await page.keyboard.press("End")
  await page.keyboard.press("Backspace")
  await page.keyboard.type("0 + 1,")
  await expect(drawn.getByTestId("cell-value").first()).toContainText("1001")
  await expect(drawn.locator('[data-cell="1"]')).toHaveCSS("border-left-color", "rgb(57, 135, 229)")
  await expect(page.getByTestId("row-bar")).toBeVisible()
  await expect.poll(() => apart(3, "x1: 1 + 100,")).toBeLessThan(2)
})

test("far down a page longer than the editor's window, a row's two sides stand together, scrolled and edited", async ({ page }) => {
  // 120 cells, each a text and a picture taller than its source
  await open(page, Array.from({ length: 120 }, (_, i) => `; part ${i}\nfill([4, 4], ${i}),`).join("\n\n"))
  const sheet = page.getByTestId("split-sheet"), drawn = page.getByTestId("split-drawn"), source = page.getByTestId("split-source")
  await expect(drawn.locator("[data-cell]")).toHaveCount(120)
  const apart = (cell: number, line: string) => page.evaluate(([cell, line]) => {
    const row = document.querySelector(`[data-testid="split-drawn"] [data-cell="${cell}"]`)!.getBoundingClientRect().top
    const written = [...document.querySelectorAll('[data-testid="split-source"] .view-line')].find((l) => (l.textContent ?? "").replace(/ /g, " ") === line)
    return written ? Math.abs(written.getBoundingClientRect().top - row) : Infinity
  }, [cell, line] as const)
  await sheet.evaluate((pane) => { pane.scrollTop = (pane.querySelector('[data-cell="90"]') as HTMLElement).offsetTop })
  await expect.poll(() => apart(90, "; part 90")).toBeLessThan(2)
  // an edit there: every row on the screen keeps its two sides together
  await source.locator(".view-line", { hasText: "fill([4, 4], 90)," }).click()
  await page.keyboard.press("End")
  await page.keyboard.press("Enter")
  await page.keyboard.type("2 + 2,")
  await expect.poll(() => apart(90, "; part 90")).toBeLessThan(2)
  await expect.poll(() => apart(92, "; part 92")).toBeLessThan(2)
})

test("back at the top of a long page, the source's first lines stand beside the first row", async ({ page }) => {
  await open(page, Array.from({ length: 120 }, (_, i) => `; part ${i}\ncanvas(200, 120),`).join("\n\n"))
  const sheet = page.getByTestId("split-sheet"), drawn = page.getByTestId("split-drawn")
  await expect(drawn.locator("[data-cell]")).toHaveCount(120)
  const apart = (cell: number, line: string) => page.evaluate(([cell, line]) => {
    const row = document.querySelector(`[data-testid="split-drawn"] [data-cell="${cell}"]`)!.getBoundingClientRect().top
    const written = [...document.querySelectorAll('[data-testid="split-source"] .view-line')].find((l) => (l.textContent ?? "").replace(/ /g, " ") === line)
    return written ? Math.abs(written.getBoundingClientRect().top - row) : Infinity
  }, [cell, line] as const)
  // far down; then a screen and a bit from the top, where the editor's window starts under
  // the page's top; then the top – less than half a screen for the window, more than a
  // screen for the sheet
  await sheet.evaluate((pane) => { pane.scrollTop = (pane.querySelector('[data-cell="90"]') as HTMLElement).offsetTop })
  await expect.poll(() => apart(90, "; part 90")).toBeLessThan(2)
  await sheet.evaluate((pane) => { pane.scrollTop = pane.clientHeight * 1.4 })
  await page.waitForTimeout(300)
  await sheet.evaluate((pane) => { pane.scrollTop = 0 })
  await page.waitForTimeout(300)
  expect(await apart(0, "; part 0")).toBeLessThan(2)
})

test("a line added to the source beside a taller drawing, or taken from it, moves nothing under it in any frame painted", async ({ page }) => {
  // each code cell draws a picture taller than its one line: the source has room under it
  await open(page, Array.from({ length: 15 }, (_, i) => `; ## Part ${i}\n; words\n\nx${i}: [[${i}, 2], [3, 4]],`).join("\n\n"))
  const drawn = page.getByTestId("split-drawn"), source = page.getByTestId("split-source"), sheet = page.getByTestId("split-sheet")
  await expect(drawn.getByTestId("cell-value")).toHaveCount(15)
  await page.waitForTimeout(500)
  // the cell that is edited stands in the middle of the screen: the cursor's new line needs no scroll
  await sheet.evaluate((pane) => { pane.scrollTop = (pane.querySelector('[data-cell="5"]') as HTMLElement).offsetTop - 200 })
  // after each frame is painted: where a row under the edit stands, and how far from the line it starts with
  await page.evaluate(() => {
    const seen: [top: number, apart: number][] = []
    ;(window as unknown as { seen: typeof seen }).seen = seen
    const painted = new MessageChannel()
    painted.port1.onmessage = () => {
      const row = document.querySelector('[data-testid="split-drawn"] [data-cell="6"]')
      const line = [...document.querySelectorAll('[data-testid="split-source"] .view-line')].find((l) => (l.textContent ?? "").replace(/\u00a0/g, " ") === "; ## Part 3")
      if (row && line) { seen.push([row.getBoundingClientRect().top, Math.abs(line.getBoundingClientRect().top - row.getBoundingClientRect().top)]) }
    }
    const frame = () => { painted.port2.postMessage(0); requestAnimationFrame(frame) }
    requestAnimationFrame(frame)
  })
  await source.locator(".view-line", { hasText: "x2: [[2, 2], [3, 4]]," }).click()
  await page.keyboard.press("End")
  await page.evaluate(() => { (window as unknown as { seen: unknown[] }).seen.length = 0 })
  for (const key of ["Enter", "Enter", "Backspace", "Backspace"]) {
    await page.keyboard.press(key)
    await page.waitForTimeout(250)
  }
  const seen = await page.evaluate(() => (window as unknown as { seen: [number, number][] }).seen)
  expect(seen.length).toBeGreaterThan(20)
  const tops = seen.map(([top]) => top)
  expect([Math.max(...tops) - Math.min(...tops) < 2, Math.max(...seen.map(([, apart]) => apart)) < 2]).toEqual([true, true])
})

test("a blank line taken from the source, and put back, shows no value under a cell it was not computed for", async ({ page }) => {
  await open(page, "; draggable a\na: $23, Scrubber(a),\n\n; draggable b\nb: $47, Scrubber(b),\n\na + b")
  const drawn = page.getByTestId("split-drawn"), source = page.getByTestId("split-source")
  await expect(drawn.getByTestId("cell-value")).toHaveText(["23", "47", "70"])
  // after each frame is painted: every cell's value, in the page's order, and how far the last
  // cell's row stands from its line
  await page.evaluate(() => {
    const seen = new Set<string>(), apart: number[] = []
    Object.assign(window, { seen, apart })
    const painted = new MessageChannel()
    painted.port1.onmessage = () => {
      const rows = [...document.querySelectorAll('[data-testid="split-drawn"] [data-cell]')]
      seen.add(rows.map((row) => row.querySelector('[data-testid="cell-value"]')?.textContent ?? "").join(" | "))
      const line = [...document.querySelectorAll('[data-testid="split-source"] .view-line')].find((l) => (l.textContent ?? "").replace(/\u00a0/g, " ") === "a + b")
      if (line) { apart.push(Math.abs(line.getBoundingClientRect().top - rows.at(-1)!.getBoundingClientRect().top)) }
    }
    const frame = () => { painted.port2.postMessage(0); requestAnimationFrame(frame) }
    requestAnimationFrame(frame)
  })
  // the two cells become one, whose value is its last line's, and two again
  await source.locator(".view-line", { hasText: "draggable b" }).click()
  await page.keyboard.press("Home")
  for (const key of ["Backspace", "Enter", "Backspace", "Enter"]) {
    await page.keyboard.press(key)
    await page.waitForTimeout(300)
  }
  await expect(drawn.getByTestId("cell-value")).toHaveText(["23", "47", "70"])
  const { seen, apart } = await page.evaluate(() => { const w = window as unknown as { seen: Set<string>, apart: number[] }; return { seen: [...w.seen], apart: w.apart } })
  // a cell whose value is not computed yet shows none: never another cell's
  expect(seen.filter((values) => !["23 | 47 | 70", "47 | 70", " | 47 | 70"].includes(values))).toEqual([])
  expect(Math.max(...apart)).toBeLessThan(2)
})

test("an edit keeps what the page has drawn for the cells it did not touch: a picture is painted over, not taken away", async ({ page }) => {
  await open(page, "; a table\nGrid(1)([[1, 2], [3, 4]]),\n\n; a picture\n[[4, 3], [2, 1]],\n\nn: 1,\nn + 1")
  const drawn = page.getByTestId("split-drawn"), source = page.getByTestId("split-source")
  await expect(drawn.locator("canvas")).toHaveCount(2)
  const kept = () => drawn.locator("canvas").evaluateAll((all) => { const n = all.filter((c) => (c as HTMLElement).dataset.seen).length; all.forEach((c) => { (c as HTMLElement).dataset.seen = "1" }); return n })
  expect(await kept()).toBe(0)
  // a cell under the pictures is edited: the program runs again, and the canvases are the ones that were there
  await source.locator(".view-line", { hasText: "n + 1" }).click()
  await page.keyboard.press("End")
  await page.keyboard.type("0")
  await expect(drawn.getByTestId("cell-value").last()).toHaveText("11")
  expect(await kept()).toBe(2)
  // a cell put in above them: they are still the ones
  await source.locator(".view-line", { hasText: "; a table" }).click()
  await page.keyboard.press("Home")
  await page.keyboard.press("Enter")
  await page.keyboard.press("Enter")
  await page.keyboard.press("ArrowUp")
  await page.keyboard.press("ArrowUp")
  await page.keyboard.type("7,")
  await expect(drawn.getByTestId("cell-value").first()).toHaveText("7")
  expect(await kept()).toBe(2)
})

test("a key typed over text selected backwards, by the keyboard, replaces it at the first press", async ({ page }) => {
  await open(page, "; a number\nabc: 12345,\n\nabc + 1")
  const source = page.getByTestId("split-source"), line = source.locator(".view-line").nth(1)
  await expect(page.getByTestId("cell-value").first()).toHaveText("12345")
  await line.click()
  await page.keyboard.press("End")
  await page.keyboard.press("ArrowLeft")
  // ⇧← three times selects 345 from its end, and ⇧ is still down for the key – a digit on a Slovak keyboard
  await page.keyboard.down("Shift")
  for (let i = 0; i < 3; i++) { await page.keyboard.press("ArrowLeft") }
  await page.keyboard.press("KeyA")
  await page.keyboard.up("Shift")
  await expect(line).toHaveText("abc: 12A,")
})

test("the row under the pointer is tinted on both sides, from either side", async ({ page }) => {
  await open(page, "; ## One\n\ncanvas(200, 120) . draw(dots([[50, 50]]), [1, 0.8, 0.2], 20),\n\n; ## Two\n\n2 + 2")
  const drawn = page.getByTestId("split-drawn"), source = page.getByTestId("split-source")
  await expect(drawn.locator("canvas")).toBeVisible()
  // one tint, laid across both sides of the row
  const tint = page.getByTestId("row-tint")
  const tinted = () => tint.evaluate((t) => (t as HTMLElement).hidden ? [] : [(t as HTMLElement).dataset.row])
  // over the picture: its row, and the lines that drew it
  await drawn.locator("canvas").hover()
  expect(await tinted()).toEqual(["1"])
  const top = (of: Locator) => of.evaluate((e) => Math.round(e.getBoundingClientRect().top))
  expect(await top(tint)).toBe(await top(drawn.locator('[data-cell="1"]')))
  expect(Math.abs(await top(tint) - await top(source.locator(".view-line", { hasText: "canvas" })))).toBeLessThan(2)
  // over the source – its lines, or the gap that pads them to the picture's height: the same row
  await source.locator(".view-line", { hasText: "2 + 2" }).hover()
  await expect.poll(tinted).toEqual(["3"])
  const picture = (await drawn.locator("canvas").boundingBox())!, lines = (await source.boundingBox())!
  await page.mouse.move(lines.x + lines.width / 2, picture.y + picture.height - 10)
  await expect.poll(tinted).toEqual(["1"])
  // straight across, from the source to the drawing and back, a row stays tinted
  await page.mouse.move(picture.x + picture.width / 2, picture.y + picture.height - 10, { steps: 8 })
  await expect.poll(tinted).toEqual(["1"])
  await expect(tint).toBeVisible()
  await page.mouse.move(lines.x + lines.width / 2, picture.y + picture.height - 10, { steps: 8 })
  await expect.poll(tinted).toEqual(["1"])
  // off the page's rows nothing is tinted
  await page.mouse.move(0, 0)
  await page.getByTestId("examples-toggle").hover()
  await expect.poll(tinted).toEqual([])
  // the line the cursor is in has no frame around it: its row has the bar
  await source.locator(".view-line", { hasText: "2 + 2" }).click()
  expect(await source.locator(".current-line").evaluateAll((lines) => lines.filter((l) => parseFloat(getComputedStyle(l).borderTopWidth) > 0).length)).toBe(0)
  await expect(page.getByTestId("row-bar")).toHaveAttribute("data-row", "3")
  expect(Math.abs(await top(page.getByTestId("row-bar")) - await top(source.locator(".view-line", { hasText: "2 + 2" })))).toBeLessThan(2)
})

test("a source shown on the page leaves the page's source its ground: the editor's own input stays behind it", async ({ page }) => {
  await open(page, "; a source\n\nCode(\"1 + 1\")")
  const drawn = page.getByTestId("split-drawn"), source = page.getByTestId("split-source")
  await expect(drawn.locator(".monaco-editor .view-line").first()).toBeVisible()
  const ground = (of: Locator) => of.locator(".monaco-editor .lines-content").first().evaluate((e) => getComputedStyle(e).backgroundColor)
  // the source shown has the panel's ground, the page's source the editor's
  expect(await ground(drawn)).toMatch(/, 0\)$/)
  expect(await ground(source)).toBe("rgb(28, 28, 28)")
  // with no ground to hide it, the shown one's input has no caret of the browser's
  expect(await drawn.locator(".native-edit-context, .inputarea").first().evaluate((e) => getComputedStyle(e).caretColor)).toMatch(/, 0\)$/)
  // and keeps it when the shown one is gone: CodesToString is typed through Code
  await source.locator(".view-line").last().click()
  // the editor's select-all: Monaco reads a Macintosh user agent as macOS, and Playwright's WebKit reports one on every OS
  await page.keyboard.press(await page.evaluate(() => navigator.userAgent.includes("Macintosh")) ? "Meta+A" : "Control+A")
  await page.keyboard.type("[104, 105] . CodesToString")
  await expect(drawn.getByTestId("cell-value").last()).toHaveText("\"hi\"")
  await expect(drawn.locator(".monaco-editor")).toHaveCount(0)
  expect(await ground(source)).toBe("rgb(28, 28, 28)")
})

test("a table shows its numbers one by one under their headings, each whole on hover, and a cell's table follows the cell", async ({ page }) => {
  await open(page, 'a: 0 ... 2, Table(a (⊗ +) a, a, a)\n\nt: $([1 ÷ 3, 123456789]), (Table(t, "t"), Button("more", { t:= [2, 0.0001] }))\n\nTable((("a", 1), ("b", "c")))')
  const tables = page.getByTestId("table"), cells = (i: number) => tables.nth(i).locator("> div")
  await expect(cells(0)).toHaveText(["", "0", "1", "2", "0", "0", "1", "2", "1", "1", "2", "3", "2", "2", "3", "4"])
  await expect(cells(1)).toHaveText(["t", "0.333333", "1.23457e8"])
  await expect(cells(1).nth(1)).toHaveAttribute("title", "0.33333334")
  await expect(cells(2)).toHaveText(["a", "1", "b", "c"])
  await page.getByRole("button", { name: "more" }).click()
  await expect(cells(1)).toHaveText(["t", "2", "0.0001"])
})

test("a scrubber given its ends does not take its value past them, by the hand or by the keys", async ({ page }) => {
  await open(page, "n: $(5), Scrubber(n, 1, [2, 8]),\n\nn")
  const knob = page.getByRole("slider", { name: "Scrubber" }), shown = page.getByTestId("cell-value").nth(1)
  await expect(shown).toHaveText("5")
  // 10 pixels are a step: 200 to the right would be 25
  const at = (await knob.boundingBox())!
  await page.mouse.move(at.x + at.width / 2, at.y + at.height / 2)
  await page.mouse.down()
  await page.mouse.move(at.x + at.width / 2 + 200, at.y + at.height / 2, { steps: 5 })
  await expect(shown).toHaveText("8")
  await page.mouse.move(at.x + at.width / 2 - 400, at.y + at.height / 2, { steps: 5 })
  await expect(shown).toHaveText("2")
  await page.mouse.up()
  await knob.focus()
  for (let i = 0; i < 3; i++) { await page.keyboard.press("ArrowLeft") }
  await expect(shown).toHaveText("2")
  await page.keyboard.press("ArrowRight")
  await expect(shown).toHaveText("3")
})

test("a narrow screen shows one side at a time, and turns the page over at the row on top", async ({ page }) => {
  await page.setViewportSize({ width: 400, height: 700 })
  await open(page, Array.from({ length: 15 }, (_, i) => `; ## Part ${i}\n; words\n\nx${i}: ${i} + 100,`).join("\n\n"))
  const drawn = page.getByTestId("split-drawn"), source = page.getByTestId("split-source")
  await expect(drawn.getByTestId("cell-value")).toHaveCount(15)
  await expect(source).toBeHidden()
  // no row is padded for a side that is not there
  expect(await drawn.locator('[data-cell="1"]').evaluate((row) => row.style.height)).toBe("")
  await page.getByTestId("split-sheet").evaluate((pane) => { pane.scrollTop = (pane.querySelector('[data-cell="20"]') as HTMLElement).offsetTop })
  await page.getByTestId("turn").click()
  await expect(drawn).toBeHidden()
  const first = () => source.locator(".view-line").evaluateAll((lines) => lines.map((l) => [l.getBoundingClientRect().top, l.textContent] as const).sort((a, b) => a[0] - b[0]).find(([top]) => top >= 0)?.[1]?.replace(/\u00a0/g, " "))
  await expect.poll(first).toBe("; ## Part 10")
  await page.getByTestId("turn").click()
  await expect(source).toBeHidden()
  await expect.poll(() => page.getByTestId("split-sheet").evaluate((pane) => Math.abs(pane.scrollTop - (pane.querySelector('[data-cell="20"]') as HTMLElement).offsetTop))).toBeLessThan(2)
})

test("a narrow screen draws a cell's code between its notes and its value, and a wide one does not", async ({ page }) => {
  await page.setViewportSize({ width: 400, height: 700 })
  await open(page, "; # Sums\n\n; three numbers added\ns: 1 + 2 + 3, ; six")
  const drawn = page.getByTestId("split-drawn"), code = drawn.getByTestId("cell-code")
  await expect(code).toHaveCount(1)
  // the note is prose, the comment at the end of the line is code
  await expect(code).toHaveText("s: 1 + 2 + 3 ; six")
  const top = async (l: Locator) => (await l.boundingBox())!.y
  const note = drawn.getByText("three numbers added"), value = drawn.getByTestId("cell-value")
  expect(await top(note)).toBeLessThan(await top(code))
  expect(await top(code)).toBeLessThan(await top(value))
  await page.setViewportSize({ width: 1200, height: 700 })
  await expect(code).toHaveCount(0)
})

test.describe("on a phone on its side", () => {
  test.use({ viewport: { width: 874, height: 402 }, isMobile: true, hasTouch: true })
  test("a finger on the source scrolls the page, and a tap puts the cursor where it touched", async ({ page, context, browserName }) => {
    test.skip(browserName !== "chromium", "only Chrome's DevTools protocol synthesizes a swipe")
    test.fixme(process.platform === "linux", "in CI's Linux Chromium the synthesized swipe leaves the sheet where it stood; on a Mac it scrolls it, and why they differ is not known")
    await open(page, Array.from({ length: 15 }, (_, i) => `; ## Part ${i}\n; words\n\nx${i}: ${i} + 100,`).join("\n\n"))
    const sheet = page.getByTestId("split-sheet"), source = page.getByTestId("split-source")
    await expect(page.getByTestId("split-drawn").getByTestId("cell-value")).toHaveCount(15)
    await expect(source).toBeVisible()
    const box = (await source.boundingBox())!, cdp = await context.newCDPSession(page)
    await cdp.send("Input.synthesizeScrollGesture", { x: Math.round(box.x + box.width / 2), y: 300, yDistance: -200, gestureSourceType: "touch", speed: 800 })
    await expect.poll(() => sheet.evaluate((pane) => pane.scrollTop)).toBeGreaterThan(100)
    // a tap once the page stands still
    await page.waitForTimeout(300)
    const line = source.locator(".view-line", { hasText: "x5: 5 + 100" }), at = (await line.boundingBox())!
    await page.touchscreen.tap(at.x + 20, at.y + at.height / 2)
    await expect(page.getByTestId("row-bar")).toHaveAttribute("data-row", "11")
  })
})

test("the minimal TODO keeps each task's text as it was when added", async ({ page }) => {
  await page.goto("/?example=tasks-mini")
  await hideDevOverlay(page)
  const value = page.getByTestId("cell-value").first(), box = value.locator("textarea")
  for (const task of ["milk", "bread"]) {
    await box.click()
    await page.keyboard.type(task)
    await value.getByRole("button", { name: "Add" }).click()
    // the box empties, and the tasks already listed keep their text
    await expect(box).toHaveValue("")
  }
  await expect(value).toContainText('"milk"')
  await expect(value).toContainText('"bread"')
})

test("Fetch of a missing file shows an Error, not the server's 404 page", async ({ page }) => {
  await open(page, 'Fetch("does-not-exist.txt")')
  await expect(panel(page)).toContainText("404")
})

test("a lost GPU starts another worker, which runs the program again", async ({ page }) => {
  await open(page, "1 + 41")
  await expect(panel(page)).toContainText("42")
  // what the worker posts when its device is lost
  const replaced = await page.evaluate(() => {
    const scope = globalThis as unknown as { __fluentWorker: Worker }, lost = scope.__fluentWorker
    lost.dispatchEvent(new MessageEvent("message", { data: { t: "lost", message: "test" } }))
    return scope.__fluentWorker !== lost
  })
  expect(replaced).toBe(true)
  await expect(panel(page)).not.toContainText("lost")
  await expect(panel(page)).toContainText("42")
})

test("a picture wider than the GPU's textures still paints", async ({ page }) => {
  // regression: a canvas past maxTextureDimension2D paints nothing
  await open(page, "[0..<10000] ÷ 10000")
  await expect.poll(() => spreadOf(panel(page).locator("canvas").first())).toBeGreaterThan(10)
})

test.describe("on a screen with 2 pixels a unit", () => {
  test.use({ deviceScaleFactor: 2 })
  test("a drawing has the display's pixels", async ({ page }) => {
    await open(page, "canvas(200, 100) . draw(dots([[50, 50]]), [1, 0.8, 0.2], 20)")
    const canvas = panel(page).locator("canvas").first()
    await expect.poll(() => canvas.evaluate((c: HTMLCanvasElement) => [c.width, c.height])).toEqual([400, 200])
    expect((await canvas.boundingBox())!.width).toBeCloseTo(200, 0)
  })
})

test("a drawing follows a change of density", async ({ page, context, browserName }) => {
  test.skip(browserName !== "chromium", "only Chrome's DevTools protocol changes an open page's density")
  await open(page, "canvas(200, 100) . draw(dots([[50, 50]]), [1, 0.8, 0.2], 20)")
  const canvas = panel(page).locator("canvas").first()
  const pixels = () => canvas.evaluate((c: HTMLCanvasElement) => [c.width, c.height])
  await expect.poll(pixels).toEqual([200, 100])
  // Chrome looks at its media queries again when the viewport changes: a new density with it
  const cdp = await context.newCDPSession(page)
  await cdp.send("Emulation.setDeviceMetricsOverride", { width: 1281, height: 720, deviceScaleFactor: 2, mobile: false })
  await expect.poll(pixels).toEqual([400, 200])
  expect((await canvas.boundingBox())!.width).toBeCloseTo(200, 0)
})

test("a small image is magnified as a heatmap is, sharp", async ({ page }) => {
  // a 30 × 30 raster of data shows at the size of a 30 × 30 heatmap, too wide for numbers, each pixel a block
  await open(page, "x: (0 ..< 900 ⍴ [30, 30]) % 2, (broadcast(x ⍴ [30, 30, 1], [30, 30, 3]), x)")
  await expect(panel(page).locator("canvas")).toHaveCount(2)
  const [image, heat] = await panel(page).locator("canvas").all()
  expect((await image!.boundingBox())!.width).toBeCloseTo((await heat!.boundingBox())!.width, 0)
  await expect(image!).toHaveCSS("image-rendering", "pixelated")
})

test("a NaN is a hole in a painted heatmap, not the smallest value's color", async ({ page }) => {
  // regression: the painter gave NaN the minimum's color; every other cell here is the
  // minimum, so without a hole the picture is one flat color
  await open(page, "x: 0 ..< 25, where(x = 12, 0 ÷ 0, 1) ⍴ [5, 5]")
  await expect.poll(() => spreadOf(panel(page).locator("canvas").first())).toBeGreaterThan(10)
})

test("a number shows as Fluent writes it", async ({ page }) => {
  // regression: the page grouped digits with _, Fluent's subscript, and showed 1e-7 as 0
  await open(page, "(1234567, 1e-7)")
  await expect(panel(page)).toContainText("1234567")
  await expect(panel(page)).toContainText("1e-7")
  await expect(panel(page)).not.toContainText("_")
})

test("a view that fails to draw says why", async ({ page }) => {
  // regression: the fallback said "Something went wrong" and hid the error. A tree node
  // without a label is what a broken description would send.
  await open(page, "1 + 1")
  await expect(panel(page)).toContainText("2")
  await page.evaluate(() => {
    const desc = { k: "list", items: [{ k: "tree", roots: [{ label: null, o: { s: [1, 1], e: [1, 2], d: 0 }, children: [] }] }] }
    ;(globalThis as unknown as { __fluentWorker: Worker }).__fluentWorker.dispatchEvent(new MessageEvent("message", { data: { t: "lives", lives: [{ id: 0, desc, ack: 0 }], opened: 0 } }))
  })
  await expect(panel(page)).toContainText("This view failed")
  await expect(page.getByText("Something went wrong")).toHaveCount(0)
})

test("controls are named and reachable from the keyboard", async ({ page }) => {
  await open(page, "x: $(0.5), c: $(1), (Slider(x), Checkbox(c), Scrubber(x, 0.1), ImageUpload($(0)), x)")
  await expect(page.getByRole("slider", { name: "Slider" })).toBeVisible()
  await expect(page.getByRole("checkbox", { name: "Checkbox" })).toBeVisible()
  await expect(page.getByRole("button", { name: /drop an image/ })).toBeVisible()
  await page.getByRole("slider", { name: "Scrubber" }).focus()
  await page.keyboard.press("ArrowRight")
  await expect(panel(page)).toContainText("0.6")
  expect(await page.locator("html").getAttribute("lang")).toBe("en")
})

test("a typo'd axis renders an Error, not a silently wrong number", async ({ page }) => {
  await open(page, "sum([[1, 2], [3, 4]], axs)")
  await expect(panel(page)).toContainText("unknown name: axs")
})

test("unparseable code inside backticks shows the parse error, panel stays alive", async ({ page }) => {
  // regression: this threw inside the AST viz and stuck the output panel on
  // the error-boundary fallback until reload
  await open(page, "`}`")
  await expect(panel(page)).toContainText(/expected/i)
  await expect(page.getByText("Something went wrong")).toHaveCount(0)
})

test("backtick literals render as an AST tree", async ({ page }) => {
  await open(page, "`1 + 2`")
  await expect(panel(page).locator("svg").first()).toBeVisible()
})

test("hovering a grid cell's empty space highlights the cell's source, not the whole grid", async ({ page }) => {
  await open(page, `Grid(3)(\n    ("a", \`9 - 5\`, 1 + 1),\n    ("b", \`8 ÷ 2\`, 20 + 22),\n)`)
  await expect(panel(page)).toContainText("42")
  const expectHighlightOnLineWith = async (lineText: string) => {
    // the decoration renders as one empty overlay div per affected line – the
    // whole-grid bug painted every line, a cell's own source paints only its
    // row's line, vertically level with it
    const highlighted = page.locator(".ast-hover-highlight")
    await expect(highlighted).toHaveCount(1)
    // the editor redraws its overlays when the pointed row changes: measured until both stand
    await expect.poll(async () => {
      const hl = await highlighted.first().boundingBox(), line = await page.locator(".view-line", { hasText: lineText }).first().boundingBox()
      return hl && line ? Math.abs(hl.y - line.y) : Infinity
    }).toBeLessThan(3)
  }
  // a value cell: hover its bottom edge, away from the value text, where only
  // the origin wrapper can catch it (16px in from the right: rounded-xl clips
  // hit-testing inside the 12px corner arc)
  const cell = page.getByTestId("print-panel").filter({ hasText: "42" }).last()
  const box = (await cell.boundingBox())!
  await page.mouse.move(box.x + box.width - 16, box.y + box.height - 4)
  await expectHighlightOnLineWith("20 + 22")
  // an AST-viz cell: hover the framed panel's padding, OUTSIDE the svg – the
  // quoted cell's backtick source should highlight from the whole cell extent
  const treePanel = panel(page).locator("svg.ast-tree").last().locator("..")
  const tbox = (await treePanel.boundingBox())!
  await page.mouse.move(tbox.x + tbox.width - 16, tbox.y + tbox.height - 4)
  await expectHighlightOnLineWith("8 ÷ 2")
})

test("hovering one AST graph doesn't tint the others", async ({ page }) => {
  // regression: hoverSubtree keys were bare grid coordinates, shared across
  // every tree on the page – hovering one graph lit the same cells everywhere
  await open(page, "(`1 + 2`, `3 + 4`)")
  const svgs = panel(page).locator("svg")
  await expect(svgs).toHaveCount(2)
  await svgs.first().locator("rect").first().hover()
  const lit = 'rect[stroke="rgba(255,255,255, 0.55)"]'
  await expect(svgs.first().locator(lit).first()).toBeVisible()
  await expect(svgs.nth(1).locator(lit)).toHaveCount(0)
})

test("a control bound to a computed value goes back to its value, and the editor says why", async ({ page }) => {
  // regression: the write threw before it was answered – the slider kept its own value,
  // and the uncaught error replaced the output with "The evaluator stopped"
  await open(page, "x: $(0.25), (Slider(x × 2), x)")
  await expect(panel(page)).toContainText("0.25")
  const slider = page.locator("input[type=range]")
  await slider.fill("0.9")
  await expect(page.locator(".monaco-editor .squiggly-warning").first()).toBeAttached()
  await expect(slider).toHaveValue("0.5")
  await expect(panel(page)).not.toContainText("stopped")
  await expect(panel(page)).toContainText("0.25")
})

test("an exception in the worker leaves the output as it is, and the worker running", async ({ page }) => {
  await open(page, "x: $(0.5), (Slider(x), x ^ 2)")
  await expect(panel(page)).toContainText("0.25")
  // a message the worker fails on
  await page.evaluate(() => { (globalThis as unknown as { __fluentWorker: Worker }).__fluentWorker.postMessage({ t: "parse" }) })
  await page.locator("input[type=range]").fill("0.8")
  await expect(panel(page)).toContainText("0.64")
  await expect(panel(page)).not.toContainText("stopped")
})

test("an Error of a statement before the last is a warning where it is", async ({ page }) => {
  await open(page, "f(x): x^2, 1 + 1")
  await expect(panel(page)).toContainText("2")
  await expect(page.locator(".monaco-editor .squiggly-warning").first()).toBeAttached()
})

test("the playground opens on the Tour", async ({ page }) => {
  await page.goto("/")
  await hideDevOverlay(page)
  await expect(page.getByText("Reading order is meaning")).toBeVisible()
})

test("slider drives a reactive recompute", async ({ page }) => {
  await open(page, "x: $(0.5), (Slider(x), x ^ 2)")
  await expect(panel(page)).toContainText("0.25")
  await page.locator("input[type=range]").fill("0.8")
  await expect(panel(page)).toContainText("0.64")
})

test("a control bound to a ~ variable actually writes to it", async ({ page }) => {
  // regression: SignalUpdate returns an Error for a non-signal and
  // updateWithFresh discarded it, so Slider/Scrubber/Checkbox over a `~`
  // variable rendered fully interactive controls whose every write vanished.
  // Point2D and Trail already accepted both.
  await open(page, "θ: ~(0.25), (Slider(θ), ${ θ × 100 })")
  await expect(panel(page)).toContainText("25")
  await page.locator("input[type=range]").fill("0.75")
  await expect(panel(page)).toContainText("75")
})

test("a checkbox bound to a ~ variable writes to it", async ({ page }) => {
  await open(page, "on: ~(0), (Checkbox(on), ${ on + 10 })")
  await expect(panel(page)).toContainText("10")
  await page.locator("input[type=checkbox]").check()
  await expect(panel(page)).toContainText("11")
})

test("a rank-4 tensor shows as small multiples on one scale, with its shape", async ({ page }) => {
  // never flattened to a chart of something the tensor is not: its last two axes are maps,
  // laid out by the axes before them
  await open(page, "reshape(0 ..< 16, [2, 2, 2, 2])")
  await expect(panel(page)).toContainText("[2, 2, 2, 2]")
  await expect(panel(page)).toContainText("15")
  await expect.poll(() => spreadOf(panel(page).locator("canvas").first())).toBeGreaterThan(10)
})

test("a 2-channel image renders instead of reading past its buffer", async ({ page }) => {
  // the GPU shader reads base+1/base+2 for anything not 1-channel, so [h,w,2]
  // crossed into the next pixel and off the end of the buffer on the last one
  await open(page, "fill([8, 8, 2], 0.5)")
  await expect(panel(page).locator("canvas").first()).toBeVisible()
  await expect(page.getByText("Something went wrong")).toHaveCount(0)
})

test("text decoded on the GPU from a value that changes every frame still shows", async ({ page }) => {
  // a value too large for the host lives on the GPU, so its text is read back: each frame
  // asks for a new read, and the page keeps the last finished text, never a blank
  await open(page, "θ: ~fill([70000], 104), { θ:= θ × 1 } ⟳ 100000, Text(${ StringConcat(\"## \", CodesToString(slice(θ, [0], [2]))) })")
  await expect(panel(page)).toContainText("hh")
  for (let i = 0; i < 10; i++) {
    await page.waitForTimeout(100)
    expect(await panel(page).innerText()).toContain("hh")
  }
})

test("the last change shows, also one made while the last value was read from the GPU", async ({ page }) => {
  // x, the long way round: a value that takes the GPU a while is read back from it, and
  // presses made while it is read are shown once it lands
  await open(page, 'x: $(0), n: 2048, (Button("go", { x← x + 1 }), ${ Σ(matmul(fill([n, n], x), fill([n, n], 1))) ÷ n^3 })')
  const go = page.getByRole("button", { name: "go" })
  const press = (times: number) => go.evaluate(async (button, times) => {
    for (let i = 0; i < times; i++) {
      (button as HTMLButtonElement).click()
      await new Promise((r) => setTimeout(r, 2))
    }
  }, times)
  // once the page has settled, eleven presses come while the GPU reads
  await press(1)
  await expect(panel(page)).toContainText("1")
  await page.waitForTimeout(2000)
  await press(11)
  await expect(panel(page)).toContainText("12")
})

test("button click updates a reactive value", async ({ page }) => {
  await open(page, 'x: $(0), (Button("increment", { x← x + 41 }), x)')
  await expect(panel(page)).toContainText("0")
  await page.getByRole("button", { name: "increment" }).click()
  await expect(panel(page)).toContainText("41")
})

test("camera (fake device) streams into a canvas", async ({ page, browserName }) => {
  test.skip(browserName === "webkit", "WebKit has no fake camera")
  // --use-fake-device-for-media-stream feeds a synthetic video – no hardware
  await open(page, "Camera(64, 48)")
  await expect(panel(page).locator("canvas").first()).toBeVisible({ timeout: 20_000 })
})

test("an image enters as light and shows as it was, every byte", async ({ page }) => {
  // a picture holds light: a byte of 128 is light(128 ÷ 255), and the painter shows it
  // through screen as 128 again. A 256 × 1 image: column i is i, 255 - i, 7i mod 256
  const url = "data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAQAAAAABCAIAAAC+O+cgAAADDElEQVR4nAEBA/78AAD/AAH+BwL9DgP8FQT7HAX6Iwb5Kgf4MQj3OAn2Pwr1Rgv0TQzzVA3yWw7xYg/waRDvcBHudxLtfhPshRTrjBXqkxbpmhfooRjnqBnmrxrlthvkvRzjxB3iyx7h0h/g2SDf4CHe5yLd7iPc9STb/CXaAybZCifYESjXGCnWHyrVJivULSzTNC3SOy7RQi/QSTDPUDHOVzLNXjPMZTTLbDXKczbJejfIgTjHiDnGjzrFljvEnTzDpD3Cqz7Bsj/AuUC/wEG+x0K9zkO81US73EW640a56ke48Ui3+Em2/0q1Bku0DUyzFE2yG06xIk+wKVCvMFGuN1KtPlOsRVSrTFWqU1apWleoYVinaFmmb1qldlukfVyjhF2ii16hkl+gmWCfoGGep2KdrmOctWSbvGWaw2aZymeY0WiX2GmW32qV5muU7WyT9G2S+26RAm+QCXCPEHGOF3KNHnOMJXSLLHWKM3aJOneIQXiHSHmGT3qFVnuEXXyDZH2Ca36Bcn+AeYB/gIF+h4J9joN8lYR7nIV6o4Z5qod4sYh3uIl2v4p1xot0zYxz1I1y245x4o9w6ZBv8JFu95Jt/pNsBZRrDJVqE5ZpGpdoIZhnKJlmL5plNptkPZxjRJ1iS55hUp9gWaBfYKFeZ6JdbqNcdaRbfKVag6ZZiqdYkahXmKlWn6pVpqtUraxTtK1Su65Rwq9QybBP0LFO17JN3rNM5bRL7LVK87ZJ+rdIAbhHCLlGD7pFFrtEHbxDJL1CK75BMr9AOcA/QME+R8I9TsM8VcQ7XMU6Y8Y5asc4ccg3eMk2f8o1hss0jcwzlM0ym84xos8wqdAvsNEut9ItvtMsxdQrzNUq09Yp2tco4dgn6Nkm79ol9tsk/dwjBN0iC94hEt8gGeAfIOEeJ+IdLuMcNeQbPOUaQ+YZSucYUegXWOkWX+oVZusUbewTdO0Se+4Rgu8QifAPkPEOl/INnvMMpfQLrPUKs/YJuvcIwfgHyPkGz/oF1vsE3fwD5P0C6/4B8v8A+bScfpBEdGQWAAAAAElFTkSuQmCC"
  await open(page, `img: LoadTensorFromImageUrl("${url}"),\n(img, \${ round(img_0_128_0 × 10000) })`)
  await expect(panel(page)).toContainText("2159", { timeout: 20_000 })
  const canvas = panel(page).locator("canvas").first()
  const row = async () => {
    const { width, data } = await screenOf(canvas), y = Math.floor(data.length / 4 / width / 2)
    return Array.from({ length: width }, (_, x) => data.slice(4 * (y * width + x), 4 * (y * width + x) + 3).join(" "))
  }
  const bytes = Array.from({ length: 256 }, (_, i) => `${i} ${255 - i} ${(7 * i) % 256}`)
  await expect.poll(row, { timeout: 15_000 }).toEqual(bytes)
})

test("a busy worker gets the newest pointer position, not a queue of them", async ({ page }) => {
  // regression: the page sent a frame every display frame whatever the worker did – a
  // worker busy for 3 s had 420 frames (21 MB of camera pictures) waiting for it
  type Scope = { frames: number, busy: boolean }
  await page.addInitScript(() => {
    const scope = globalThis as unknown as Scope
    scope.frames = 0
    scope.busy = false
    const post = Worker.prototype.postMessage
    Worker.prototype.postMessage = function (this: Worker, message: { t?: string }, transfer: Transferable[]) {
      if (message?.t === "frame") { scope.frames++ }
      return post.call(this, message, { transfer })
    } as typeof post
    // a busy worker takes no frame: while busy, the page hears no "took"
    const listen = Object.getOwnPropertyDescriptor(Worker.prototype, "onmessage")!.set!
    Object.defineProperty(Worker.prototype, "onmessage", {
      set(this: Worker, receive: (e: MessageEvent) => void) { listen.call(this, (e: MessageEvent) => { if (!(scope.busy && e.data?.t === "took")) { receive(e) } }) },
    })
  })
  await open(page, "MousePosition()")
  let x = 10
  await expect.poll(async () => {
    await page.mouse.move(x++, 10)
    return page.evaluate(() => (globalThis as unknown as Scope).frames)
  }).toBeGreaterThan(0)
  const before = await page.evaluate(() => { (globalThis as unknown as Scope).busy = true; return (globalThis as unknown as Scope).frames })
  for (let i = 0; i < 30; i++) {
    await page.mouse.move(100 + i * 5, 100)
    await page.waitForTimeout(16)
  }
  const sent = await page.evaluate(() => (globalThis as unknown as Scope).frames) - before
  expect(sent).toBeLessThanOrEqual(1)
})

test("typing while a demo trains keeps the page at frame rate", async ({ page }) => {
  // the program runs in a worker: training, and re-evaluating on every keystroke,
  // never hold the page's frames (on the main thread this drew 29–52 frames in 6 s)
  await page.goto("/?example=looped-dreamer")
  await hideDevOverlay(page)
  await expect(panel(page)).toContainText("it dreams", { timeout: 20_000 })
  await page.waitForTimeout(3000)
  await page.evaluate(() => {
    const w = window as unknown as { frames_: number[] }
    w.frames_ = []
    const tick = (t: number) => { w.frames_.push(t); requestAnimationFrame(tick) }
    requestAnimationFrame(tick)
  })
  await page.locator(".monaco-editor").last().click({ position: { x: 300, y: 600 } })
  const end = Date.now() + 6000
  while (Date.now() < end) {
    await page.keyboard.type("x")
    await page.waitForTimeout(100)
    await page.keyboard.press("Backspace")
    await page.waitForTimeout(100)
  }
  const gaps = await page.evaluate(() => {
    const f = (window as unknown as { frames_: number[] }).frames_
    return f.slice(1).map((t, i) => t - f[i]!).sort((a, b) => a - b)
  })
  expect(gaps.length).toBeGreaterThan(200)
  // a frame the main thread holds is 115–200 ms; a runner that draws in software takes 60
  expect(gaps[Math.floor(gaps.length * 0.95)]!).toBeLessThan(100)
})

test("Ctrl/Cmd+O opens the example gallery without editor focus", async ({ page }) => {
  // regression: the binding lived only inside Monaco, so with focus anywhere
  // else the browser dialog won (Safari's file picker) instead of the gallery
  await open(page, "1 + 1")
  await expect(panel(page)).toContainText("2")
  // the result can render before Monaco finishes mounting (slow CI) and the
  // shortcut is a no-op until then – keep pressing until the gallery appears
  await expect(async () => {
    await page.keyboard.press("ControlOrMeta+KeyO")
    await expect(page.getByPlaceholder("Select an example to load")).toBeVisible({ timeout: 2_000 })
  }).toPass({ timeout: 20_000 })
  // the ⇧ variant must work too – Safari reserves plain ⌘O in its menu,
  // so ⌘⇧O is the only chord Safari users have
  await page.keyboard.press("Escape")
  await expect(page.getByPlaceholder("Select an example to load")).not.toBeVisible()
  await page.keyboard.press("ControlOrMeta+Shift+KeyO")
  await expect(page.getByPlaceholder("Select an example to load")).toBeVisible()
})

test("?example= loads a gallery example by name; ⌘S switches to a ?code= URL", async ({ page }) => {
  await page.goto("/?example=combinators")
  await expect(panel(page)).toContainText("Queer bird")
  // saving replaces the example reference with a self-contained code URL
  await expect(async () => {
    await page.keyboard.press("ControlOrMeta+KeyS")
    expect(page.url()).toContain("code=")
  }).toPass({ timeout: 20_000 })
  expect(page.url()).not.toContain("example=")
})

test("?example= with an unknown name spells 404 in a binary tensor", async ({ page }) => {
  await page.goto("/?example=no-such-bird")
  await expect(panel(page).getByText('example "no-such-bird" not found')).toBeVisible()
  // the 5×11 bit matrix renders as a heatmap in the output panel
  await expect(panel(page).locator("canvas").first()).toBeVisible()
})

test("fft2, ifft2 and ∇ through them on the GPU agree with the DFT", async ({ page }) => {
  // a 6×10 picture takes fft's DFT matrices, a 4×128 one its fast path
  const sizes = [[6, 10], [4, 128]] as const
  const pictures = sizes.map(([h, w]) => Array.from({ length: h }, (_, i) => Array.from({ length: w }, (_, j) => Math.fround(Math.sin((i * w + j) * 0.37)))))
  const sources = sizes.map(([h, w]) => `sin(0..<(${h}*${w}) × 0.37) ⍴ [${h}, ${w}]`)
  // ∇ of Σ(ifft2(fft2(v))) is 1 everywhere: the round trip is the identity
  await open(page, `Text(String((${sources.map((s) => `fft2(${s}), ifft2(fft2(${s}), ${s.match(/(\d+)\]$/)![1]})`).join(", ")}, (∇{ v | Σ(ifft2(fft2(v))) })(${sources[1]}))))`)
  await expect(panel(page)).toContainText("[[[", { timeout: 30_000 })
  const numbers = (await panel(page).innerText()).match(/-?\d+(\.\d+)?(e-?\d+)?/g)!.map(Number)
  let at = 0, worst = 0
  const next = () => numbers[at++]!
  for (const x of pictures) {
    const h = x.length, w = x[0]!.length, m = w / 2 + 1, spectrum = [[] as number[], [] as number[]]
    for (let u = 0; u < h; u++) {
      for (let v = 0; v < m; v++) {
        let re = 0, im = 0
        for (let i = 0; i < h; i++) { for (let j = 0; j < w; j++) { const t = 2 * Math.PI * (u * i / h + v * j / w); re += x[i]![j]! * Math.cos(t); im -= x[i]![j]! * Math.sin(t) } }
        spectrum[0]!.push(re); spectrum[1]!.push(im)
      }
    }
    for (const part of spectrum) { for (const v of part) { worst = Math.max(worst, Math.abs(next() - v) / (h * w)) } }
    for (const row of x) { for (const v of row) { worst = Math.max(worst, Math.abs(next() - v)) } }
  }
  for (let k = 0; k < 4 * 128; k++) { worst = Math.max(worst, Math.abs(next() - 1)) }
  expect(at).toBe(numbers.length)
  expect(worst).toBeLessThan(1e-5)
})

test("an array applied on the GPU gives what the CPU gives, and what matmul gives", async ({ page, browserName }) => {
  test.skip(browserName === "webkit", "Playwright's WebKit has no WebGPU")
  // W(X)'s 98,304 products are past the host's share, so the GPU computes them; whole
  // numbers whose sums float32 holds exactly, in any order – tests.ts runs this case on the CPU
  const W = Array.from({ length: 64 }, (_, o) => Array.from({ length: 48 }, (_, k) => (o * 48 + k) % 7 - 3))
  const X = Array.from({ length: 32 }, (_, b) => Array.from({ length: 48 }, (_, k) => (b * 48 + k) % 5 - 2))
  const reference = X.flatMap((x) => W.map((w) => w.reduce((s, v, k) => s + v * x[k]!, 0)))
  await open(page, `W: (0..<3072 % 7 - 3) ⍴ [64, 48], X: (0..<1536 % 5 - 2) ⍴ [32, 48],
Text(String((Σ(abs(W(X) - matmul(X, transpose(W)))), W(X))))`)
  await expect(panel(page)).toContainText("[[", { timeout: 30_000 })
  expect(await page.evaluate(() => "gpu" in navigator)).toBe(true)
  const numbers = (await panel(page).innerText()).match(/-?\d+(\.\d+)?(e-?\d+)?/g)!.map(Number)
  expect(numbers).toEqual([0, ...reference])
})

test("softmax and crossEntropy keep their gradient on the GPU where float32 rounds Σ exp to 1", async ({ page, browserName }) => {
  test.skip(browserName === "webkit", "Playwright's WebKit has no WebGPU")
  // 30,000 rows [m, 0, 0], m from 0 to 30, are past the host's share, so the GPU computes
  // them; each row's gradient has a closed form – tests.ts runs the same rows on the CPU
  await open(page, `B: 30000, m: 0..<B × (30 ÷ B), z: m (⊗ ×) [1, 0, 0], e: exp(0 - m) ⍴ [B, 1],
g: (∇{ v | Σ(logSoftmax(v) × [-1, 0, 0]) })(z), h: (∇{ v | Σ(softmax(v) × [1, 2, 3]) })(z),
Text(String((max(abs(g - (e × [-2, 1, 1] ÷ (1 + 2×e))) ÷ e), max(abs(h - (e × [-3, 1, 2] + (e^2 × [0, -1, 1]) ÷ (1 + 2×e)^2)) ÷ e))))`)
  await expect(panel(page)).toContainText("(", { timeout: 30_000 })
  expect(await page.evaluate(() => "gpu" in navigator)).toBe(true)
  const errors = (await panel(page).innerText()).match(/-?\d+(\.\d+)?(e-?\d+)?/g)!.map(Number)
  expect(errors).toHaveLength(2)
  for (const error of errors) { expect(error).toBeLessThan(1e-4) }
})

test("the GPU adds as the program writes it: (x + 10⁸) - 10⁸ - x keeps float32's rounding", async ({ page }) => {
  // x + 10⁸ rounds to a multiple of 8, so the difference reaches 4, as on the CPU; a compiler
  // that regroups the sum folds 0.5 + 10⁸ to 10⁸ and gives 0.5
  await open(page, "x: 0..<100000 × 0.001 + 0.5, Text(String((max(abs(x + 100000000 - 100000000 - x)),)))")
  await expect(panel(page)).toContainText("(", { timeout: 30_000 })
  expect(Number((await panel(page).innerText()).match(/-?\d+(\.\d+)?/)![0])).toBe(4)
})

test("printing a documented built-in shows its doc card, never JS internals", async ({ page }) => {
  await open(page, "sum")
  await expect(panel(page)).toContainText("Sum of the elements")
  await expect(panel(page)).toContainText("Σ(x, axis?)")
  await expect(panel(page)).not.toContainText("=>")   // no minified JS source
})

test("printing a Fluent lambda still shows its source", async ({ page }) => {
  await open(page, "double: { x | x × 2 },\n(double,)")
  await expect(panel(page)).toContainText("x × 2")
})

test("a ⟳ training loop converges and stays responsive", async ({ page }) => {
  // training in a ⟳ loop must stay fluid, with converged values rendered well
  // within the timeout
  await open(page, `
θ: ~([0, 0]),
𝓛: { Σ((θ - [0.23, 0.47])^2) },
opt: sgd(0.1),
{ opt(𝓛) } ⟳ 100,
θ
`.trim())
  await expect(panel(page)).toContainText("0.23", { timeout: 30_000 })
  await expect(panel(page)).toContainText("0.47")
})

test("camera edge-detection demo produces non-flat output", async ({ page, browserName }) => {
  test.skip(browserName === "webkit", "WebKit has no fake camera")
  // camera pixels are float32 in 0–1: integer pixels would truncate the edge
  // response to zeros and render a flat heatmap
  await open(page, `
cam: Camera(320, 240),
k: [[0, 1, 0], [1, -4, 1], [0, 1, 0]],
edges: $({ abs(conv(mean(cam, 2), k)) }),
edges
`.trim())
  const canvas = panel(page).locator("canvas").first()
  await expect(canvas).toBeVisible({ timeout: 20_000 })
  // the fake feed has structure, so the heatmap must span the colormap
  await expect.poll(() => spreadOf(canvas), { timeout: 15_000 }).toBeGreaterThan(10)
})

test("a point and a slider on a live value write the cell it holds now, and a drag never rebuilds the point", async ({ page }) => {
  // at and k are live values holding cells: a write goes to the cell each holds now. The
  // picture under the point follows a as it is dragged; the point stays the one element
  await open(page, "a: $([0.25, 0.25]), b: $(0.5), r: [[0, 1], [0, 1]], at: ${ a }, k: ${ b }, (Layers(${ fill([40, 40], a_0) }, Point2D(at, r)), Slider(k), [a_0, b])")
  const box = panel(page).locator("[data-layers]").first()
  await expect(box).toBeVisible({ timeout: 20_000 })
  const point = box.locator(":scope > *").last()
  const before = await point.elementHandle()
  const bb = (await box.boundingBox())!
  await page.mouse.move(bb.x + bb.width * 0.25, bb.y + bb.height * 0.25)
  await page.mouse.down()
  for (let i = 1; i <= 8; i++) {
    await page.mouse.move(bb.x + bb.width * (0.25 + i * 0.05), bb.y + bb.height * 0.25)
    await page.waitForTimeout(30)
    expect(await before!.evaluate((e) => e.isConnected)).toBe(true)
  }
  await page.mouse.up()
  await expect(panel(page)).toContainText(/0\.6/)
  expect(await before!.evaluate((e) => e.isConnected)).toBe(true)
  await page.locator("input[type=range]").fill("0.8")
  await expect(panel(page)).toContainText("0.8")
})

test("Layers: a lower Point2D is draggable, not just the top one", async ({ page }) => {
  // regression: overlay wrappers were pointer-events-auto, so the topmost layer
  // swallowed every click and only its Point2D could be dragged. `a` is the
  // LOWER layer (b is on top); dragging a's dot must still move a.
  await open(page, "a: $([0.25, 0.25]), b: $([0.75, 0.75]), r: [[0, 1], [0, 1]], (Layers(fill([40, 40], 0), Point2D(a, r), Point2D(b, r)), a)")
  const box = panel(page).locator('[data-layers]').first()
  await expect(box).toBeVisible({ timeout: 20_000 })
  const bb = (await box.boundingBox())!
  await page.mouse.move(bb.x + bb.width * 0.25, bb.y + bb.height * 0.25)  // over a's dot
  await page.mouse.down()
  await page.mouse.move(bb.x + bb.width * 0.55, bb.y + bb.height * 0.55, { steps: 8 })
  await page.mouse.up()
  await expect(panel(page)).toContainText(/0\.5/)  // a moved off 0.25 toward the centre
})

test("Pointer writes where the pointer is over the picture, and runs press and release", async ({ page }) => {
  // the layer maps onto the picture alone: a picture with no legend has no row under it
  await open(page, `pointer: $[0, 0], n: $0, (
  Layers(canvas(200, 100), Pointer(pointer, [[0, 200], [0, 100]], { n:= n + 1 }, { n:= n + 10 })),
  Text(String(pointer)),
  Text(String(n)),
)`)
  const canvas = panel(page).locator("canvas").first()
  await expect(canvas).toBeVisible({ timeout: 20_000 })
  const bb = (await canvas.boundingBox())!
  const shown = async () => (await panel(page).innerText()).replace(/\s+/g, " ")
  await page.mouse.move(bb.x + bb.width * 0.25, bb.y + bb.height * 0.5)
  await page.mouse.down()
  await expect.poll(shown).toContain("[50, 50] 1")
  await page.mouse.move(bb.x + bb.width * 0.75, bb.y + bb.height * 0.2, { steps: 5 })
  await expect.poll(shown).toContain("[150, 20] 1")
  await page.mouse.up()
  await expect.poll(shown).toContain("[150, 20] 11")
})

// ————————————————————————————————————————————————————————————————————
// Embedded editors, reactive cells, and the Tour – the IDE surface the
// tour build flushed out. Each test pins a bug that shipped once.

// type into the Monaco cell whose visible text contains `anchor`:
// select-all + Backspace first (insert-over-selection trips auto-surround),
// insertText (keystrokes trip auto-closing brackets), Escape (a lingering
// suggest widget swallows the next click). Cells live in the output panel –
// the main editor's source can contain the same text, and it mounts first.
const typeInCell = async (page: Page, anchor: string, code: string) => {
  await panel(page).locator(".view-line", { hasText: anchor }).first().click()
  // the editor's select-all: Monaco reads a Macintosh user agent as macOS, and
  // Playwright's WebKit reports one on every OS
  const mac = await page.evaluate(() => navigator.userAgent.includes("Macintosh"))
  await page.keyboard.press(mac ? "Meta+KeyA" : "Control+KeyA")
  await page.keyboard.press("Backspace")
  await page.keyboard.insertText(code)
  await page.keyboard.press("Escape")
}

test("a reactive cell: lifts inside CodeEvaluate survive slider drags", async ({ page }) => {
  // constants captured by a lift created inside another computed survive replay,
  // and nested lifts evaluate
  await open(page, `x: $(0.5),\ncode: $("(Slider(x), 0 ... 100*x)"),\nCodeEvaluate(code)`)
  await expect(panel(page).locator("canvas").first()).toBeVisible()
  await page.locator('input[type="range"]').first().fill("0.9")
  await expect(page.getByText(/disposed|freed|expected a tensor/)).toHaveCount(0)
  await expect(panel(page).locator("canvas").first()).toBeVisible()
})

test("CodeEditor auto mode sizes to its content", async ({ page }) => {
  await open(page, `code: $("a: 1,\nb: 2,\nc: 3,\nd: 4,\na + b + c + d"),\n(CodeEditor(code, "auto"), CodeEvaluate(code))`)
  await expect(panel(page)).toContainText("10")
  const cell = page.locator("section", { hasText: "a: 1" }).first()
  // the fit is measured a frame after mount – poll rather than snapshot
  await expect.poll(async () => (await cell.boundingBox())!.height).toBeGreaterThan(90)
})

test("hover on a value highlights its source in the cell that produced it", async ({ page }) => {
  await open(page, `code: $("1 + 2*3"),\n(CodeEditor(code, "auto"), CodeEvaluate(code))`)
  await expect(panel(page)).toContainText("7")
  await page.getByText("7", { exact: true }).last().hover()
  const hl = page.locator(".ast-hover-highlight").first()
  await expect(hl).toBeVisible()
  expect(await hl.evaluate(el => (el.closest(".monaco-editor")?.textContent ?? "").includes("2*3"))).toBe(true)
})

test("hover docs show exactly one card no matter how many editors mounted", async ({ page }) => {
  // regression: providers registered per editor mount, stacking one more
  // identical doc card onto every hover
  await open(page, `a: $("sum([1, 2, 3])"), b: $("1 + 1"), c: $("2 + 2"),\n(CodeEditor(a, "auto"), CodeEditor(b, "auto"), CodeEditor(c, "auto"), CodeEvaluate(a))`)
  await expect(panel(page)).toContainText("6")
  await page.locator(".view-line", { hasText: "sum([1, 2, 3])" }).first()
    .locator("span", { hasText: /^sum$/ }).first().hover()
  await page.waitForTimeout(800)
  const cards = ((await page.evaluate(() => document.body.innerText)).match(/Sum of the elements/g) ?? []).length
  expect(cards).toBe(1)
})

test("swapping views does not recycle another view's mounted editor", async ({ page }) => {
  // regression: Grid cells keyed by index alone let React reconcile one
  // view's Monaco instance into the other's cell (stale onMount, height
  // signal cross-wired to the old cell)
  await open(page, [
    `step: $(0),`,
    `one: $("1 + 1"), many: $("v: [1, 2, 3],\nw: [4, 5, 6],\nv + w"),`,
    `roomA: Grid(1)(Text("room a"), CodeEditor(one, "auto"), Button("go", { step← 1 })),`,
    `roomB: Grid(1)(Text("room b"), CodeEditor(many, "auto")),`,
    `$({ ListGet((roomA, roomB), step()) })`,
  ].join("\n"))
  await expect(panel(page).getByText("room a")).toBeVisible()
  await page.getByRole("button", { name: "go" }).click()
  await expect(panel(page).getByText("room b")).toBeVisible()
  const cell = panel(page).locator(".monaco-editor", { hasText: "v: [1, 2, 3]" }).first()
  await expect(cell).toBeVisible()
  await expect.poll(async () => (await cell.boundingBox())!.height).toBeGreaterThan(55)  // three lines, not room a's one
})

test("an overflowing panel scrolls instead of crushing its plots", async ({ page }) => {
  // regression: auto rows fell back to min-content on overflow, and a
  // scroll container's min-content height is ~zero – plots and button rows
  // were squeezed to 28px slivers
  await open(page, `(\nText("one"), 0 ... 8,\nText("two"), (1 ... 6) ⊗(×) (1 ... 6),\nText("three"), [0, 1, 4, 9, 16, 25],\nText("four"), [25, 16, 9, 4, 1, 0],\nText("five"), 8 ... 0\n)`)
  await expect(panel(page).locator("canvas").first()).toBeVisible()
  for (const plot of await panel(page).locator("canvas, svg").all()) {
    const panelBox = await plot.evaluate(el => el.closest(".rounded-xl")!.getBoundingClientRect().height)
    expect(panelBox).toBeGreaterThan(100)
  }
})

test("prose links can navigate the playground", async ({ page }) => {
  await open(page, `Text("[open lenia](?example=lenia)")`)
  await page.getByRole("link", { name: "open lenia" }).click()
  await page.waitForURL(/example=lenia/)
  expect(page.url()).toContain("example=lenia")
})

test("REPL example: cells evaluate independently and size to content", async ({ page }) => {
  await page.goto("/?example=REPL")
  await expect(page.getByText("2", { exact: true }).first()).toBeVisible()
  await typeInCell(page, "1 + 1", "6 * 7")
  await expect(page.getByText("42", { exact: true })).toBeVisible()
  await expect(page.getByText("2", { exact: true }).first()).toBeVisible()  // siblings untouched
})

test("the Tour opens, checks a challenge, and rejects a cheat", async ({ page }) => {
  await open(page, "Tour")
  await expect(page.getByText("Reading order is meaning")).toBeVisible()
  await typeInCell(page, "make this say 7", "7")
  await expect(page.getByText("Seven.")).toHaveCount(0)   // literal answer must not pass
  await typeInCell(page, "7", "1 + 2*3")
  await expect(page.getByText("Seven.")).toBeVisible()
  // navigation reaches the tree room
  await page.keyboard.press("Escape")
  await page.getByRole("button", { name: "next ▸" }).click()
  await expect(page.locator(".ast-tree").first()).toBeVisible()
})

// A learner doing the whole Tour, room by room: solve every challenge, drive
// every control, and only ever advance with the header button. The per-room
// tests above pin one mechanism each; this one is the only thing that runs
// rooms 2-16 at all, and it is what catches a language change quietly
// breaking a room (a hyphenated binding froze navigation on room 1 with no
// console error, and 211/211 unit tests stayed green).
test("a learner walks the whole Tour, solving every room", async ({ page }) => {
  test.setTimeout(240_000)   // 16 rooms, two of them wall-clock training loops

  const next = async () => {
    await page.keyboard.press("Escape")   // a lingering suggest widget eats the click
    await page.getByRole("button", { name: "next ▸" }).click()
  }
  const room = (heading: string) => expect(page.getByText(heading)).toBeVisible()
  const solved = (done: string) => expect(page.getByText(done)).toBeVisible()
  // a cheat shows the answer without doing the work: give the light time to
  // turn, and it stays off
  const rejected = async (anchor: string, cheat: string, done: string) => {
    await typeInCell(page, anchor, cheat)
    await page.waitForTimeout(1000)
    await expect(page.getByText(done)).toHaveCount(0)
  }

  await open(page, "Tour")

  // 1 · reading order – glue the * so it binds tighter than the spaced +
  await room("Reading order is meaning")
  await typeInCell(page, "make this say 7", "1 + 2*3")
  await solved("You just changed what a program means with a")
  await next()

  // 2 · see the shape – no challenge, the backtick literal must draw a tree
  await room("When in doubt, draw it")
  await expect(page.locator(".ast-tree").first()).toBeVisible()
  await next()

  // 3 · indexing
  await room("A list acts like one number")
  await typeInCell(page, "fish out the 30", "[10, 20, 30] _ 2")
  await solved("Third item, index 2")
  await next()

  // 4 · a run, doubled
  await room("Runs of numbers")
  await typeInCell(page, "turn this into", "1 ... 5 * 2")
  await solved("A run, times two")
  await next()

  // 5 · naming – the check insists on three bananas, not a typed 49
  await room("Name anything with")
  await typeInCell(page, "waste of good bananas", "🍌: 7, 🍌 * 🍌")
  await solved("One name, three bananas")
  await next()

  // 6 · three names for everything
  await room("Every built-in has three names")
  await rejected("now sum 1 through 100", "(5050)", "Gauss needed a clever trick")
  await typeInCell(page, "(5050)", "sum(1 ... 100)")
  await solved("Gauss needed a clever trick")
  await next()

  // 7 · operators are functions – a name in operator position, no parens, no +
  await room("Operators aren")
  await rejected("now put plus in the middle", "plus: add, 42", "You taught the language a word")
  await typeInCell(page, "plus: add, 42", "plus: add, 40 plus 2")
  await solved("You taught the language a word")
  await next()

  // 8 · your own function
  await room("Make your own function")
  await rejected("almost. a cube is", "cube: { x | x^2 }, 27", "You fixed a function")
  await typeInCell(page, "cube: { x | x^2 }, 27", "cube: { x | x^3 }, cube(3)")
  await solved("You fixed a function")
  await next()

  // 9 · reactivity – drag the slider past 0.9, no typing; then keep the number x holds
  await room("Make it move")
  await page.locator("input[type=range]").first().fill("0.95")
  await solved("You changed a running program mid-flight")
  await rejected("make start keep the number", "start: x + 0, start", "stays where")
  await typeInCell(page, "start: x + 0, start", "same: x, held: (x,), start: $x, (same, held, start)")
  await solved("stays where")
  await next()

  // 10 · draw it – one number turns the dot into a ring
  await room("Draw it")
  const ring = (body: string) => `distance: dots([[80, 60]]),\nring: { p | ${body} },\ncanvas(160, 120) . draw(ring, [1, 0.8, 0.2], 4)`
  await rejected("a ring: 40 away", ring("0"), "You didn’t draw a circle")
  await typeInCell(page, "ring: { p | 0 }", ring("distance(p) - 40"))
  await solved("You didn’t draw a circle")
  await next()

  // 11 · grad reads a function
  await room("The slope machine")
  await rejected("the slope of x·x·x, at 2", "f: { x | x^2 }, df: grad(f), 12", "You differentiated a program")
  await typeInCell(page, "df: grad(f), 12", "f: { x | x^3 }, df: grad(f), df(2)")
  await solved("You differentiated a program by editing a program")
  await next()

  // 12 · the slope, drawn – no challenge, both curves must plot
  await room("The slope, drawn")
  await expect(panel(page).locator("canvas").first()).toBeVisible()
  await next()

  // 13 · find the bottom by feel – scrub the guess from 10 to 42.
  // Scrubber maps 0.1 of a unit per pixel of pointer travel, and it listens on
  // window, so the drag has to be real pointer events rather than a fill().
  await room("Find the bottom by feel")
  const scrubber = page.locator('span[style*="ew-resize"]').first()
  for (let i = 0; i < 8; i++) {
    const shown = Number(await scrubber.innerText())
    if (Math.abs(shown - 42) < 0.5) break
    // each press captures the value it started from, so a drag that runs out
    // of viewport just gets picked up by the next one
    const grip = (await scrubber.boundingBox())!
    const startX = grip.x + grip.width / 2, y = grip.y + grip.height / 2
    const headroom = page.viewportSize()!.width - startX - 8
    const dx = Math.max(-(startX - 8), Math.min(headroom, (42 - shown) * 10))
    await page.mouse.move(startX, y)
    await page.mouse.down()
    await page.mouse.move(startX + dx, y, { steps: 12 })
    await page.mouse.up()
  }
  await solved("Score 0, slope 0, guess 42")
  await next()

  // 14 · walk downhill – each press is one gradient step, g ← 0.4g + 25.2,
  // so from 0 it lands inside 1 of 42 in five presses; press a few extra and
  // stop as soon as the light turns.
  await room("Walk downhill")
  const arrived = page.getByText("That graph is gradient descent")
  for (let i = 0; i < 14 && !(await arrived.isVisible()); i++) {
    await page.getByRole("button", { name: "Step", exact: true }).click()
  }
  await expect(arrived).toBeVisible()
  await next()

  // 15 · let it run – nothing to press, iter presses the step and finds √42
  await room("Let it run")
  await expect(page.getByText("That is the square root of 42")).toBeVisible({ timeout: 120_000 })
  await next()

  // 16 · the door out – the final header swaps next ▸ for start over ↺
  await room("It keeps going")
  await expect(page.getByRole("button", { name: "start over ↺" })).toBeVisible()
  await expect(page.getByRole("button", { name: "next ▸" })).toHaveCount(0)
  await page.getByRole("button", { name: "start over ↺" }).click()
  await room("Reading order is meaning")
})

test("Center centers its child in the cell", async ({ page }) => {
  await open(page, `Grid([1, 2, 1])(Button("l"), Center(Text("mid")), Button("r"))`)
  const label = panel(page).getByText("mid")
  await expect(label).toBeVisible()
  const box = (await label.boundingBox())!
  const cell = (await panel(page).locator(".place-items-center").first().boundingBox())!
  const labelCenter = box.x + box.width / 2
  const cellCenter = cell.x + cell.width / 2
  expect(Math.abs(labelCenter - cellCenter)).toBeLessThan(8)
})

test("global shortcuts survive transient cell editors", async ({ page }) => {
  // regression: the first-mounted editor claimed the global-shortcut target;
  // in the Tour that is a room's cell editor, which unmounts on navigation –
  // ⌘O and ⌘S then pointed at a disposed editor
  await open(page, "Tour")
  await expect(page.getByText("Reading order is meaning")).toBeVisible()
  await page.keyboard.press("Escape")
  await page.getByRole("button", { name: "next ▸" }).click()
  await expect(page.locator(".ast-tree").first()).toBeVisible()   // room 1 cells are gone now
  await page.keyboard.press("ControlOrMeta+KeyO")
  await expect(page.locator(".quick-input-widget")).toBeVisible() // the gallery picker
})

test("quoted-code trees are not clipped at their edges", async ({ page }) => {
  // regression: the boundary nodes' rect strokes are centered on the svg
  // viewport edge, and the default overflow:hidden ate the outer half – the
  // rightmost node rendered with its border chopped off
  await open(page, "`(f ∘ g) ⍨ x`")
  const svg = page.locator("svg.ast-tree").first()
  await expect(svg).toBeVisible()
  const verdict = await svg.evaluate((el) => {
    if (getComputedStyle(el).overflow !== "visible") { return "svg clips its drawing" }
    const box = el.getBoundingClientRect()
    for (const r of el.querySelectorAll("rect")) {
      const rr = r.getBoundingClientRect()
      if (rr.right > box.right - 1) { return "a node sits on the viewport edge" }
    }
    return "ok"
  })
  expect(verdict).toBe("ok")
})

// The pen's canvas with its server stood in for: a canvas of lines of ink, and readers that
// say what each line's ink reads as – here by how many strokes the line has
const penCanvas = async (page: Page, texts: string[]) => {
  const stroke = (i: number) => ({ at: i, points: [[10 + 20 * i, 30, 0.5, 0], [20 + 20 * i, 50, 0.5, 10], [30 + 20 * i, 30, 0.5, 20]] })
  const lines = texts.map((_, n) => ({ id: n + 1, x: 200, y: 120 + 150 * n, k: 1, strokes: Array.from({ length: n + 1 }, (_, i) => stroke(i)) }))
  await page.route("**/canvas/t", (route) => route.request().method() === "GET" ? route.fulfill({ json: { lines }, headers: { ETag: "1" } }) : route.fulfill({ headers: { ETag: "2" }, body: "" }))
  await page.route("**/heard", (route) => route.fulfill({ body: "heard" }))
  await page.route("**/reading", (route) => {
    const ink = JSON.parse(route.request().postData() ?? "[]") as unknown[]
    return route.fulfill({ json: ink.length ? { text: texts[ink.length - 1], of: ink.map(() => 0), sure: [1], to: ink.map(() => null) } : {} })
  })
  await page.goto("/?canvas=t")
  await hideDevOverlay(page)
}

test("the pen's lines are the cells of one program, read from its top: each shows its own value, knows the names bound above it, and one that does not parse stays out", async ({ page }) => {
  await page.setViewportSize({ width: 1200, height: 1250 })
  await penCanvas(page, ["a: 2", "a + 1", "f: 1,", "f + 1", "(1 +", "[1, 2, 3] . Σ", "late + 1", "late: 5"])
  // a line's value under it, in the order of the lines; the fifth has none, and says why;
  // the seventh reads a name bound under it, which it does not know
  await expect(page.locator("[data-value]")).toHaveText(["2", "3", "1", "2", "6", /unknown name: late/, "5"])
  await expect(page.locator(".text-red-500")).toHaveCount(1)
})

