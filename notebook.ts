// A notebook is a program seen cell by cell. The blocks of its source that a blank line
// parts are its cells: a block of comment lines is text, any other is code. Joined again
// they are the program the editor shows, and nothing about a notebook is stored but that.
//
// Its code cells run in order in one scope (host.ts), so a name a cell defines is known to
// the cells after it – and the notebook's value is the list of its cells' values, one to
// show under each.

export type NotebookCell = { kind: "code" | "text", source: string }
// a cell where the program has it: its first line and its last, counted from 0
export type NotebookBlock = NotebookCell & { from: number, to: number }

// Where a source's lines stand: inside a string, a quoted program or brackets a blank line
// parts nothing. And where its last character that is not a comment is: a cell's closing
// comma, if that is one.
const scan = (source: string): { open: boolean[], last: number } => {
  const open: boolean[] = []
  let depth = 0, string = false, quote = false, last = -1, at = 0
  for (const line of source.split("\n")) {
    open.push(string || quote || depth > 0)
    for (let i = 0; i < line.length; i++) {
      const ch = line[i]!
      if (string) {
        if (ch === "\\") { i++ } else if (ch === '"') { string = false }
        last = at + Math.min(i, line.length - 1)
        continue
      }
      if (ch === ";") { break }
      if (ch === '"') { string = true } else if (ch === "`") { quote = !quote } else if ("([{".includes(ch)) { depth++ } else if (")]}".includes(ch)) { depth-- }
      if (ch.trim()) { last = at + i }
    }
    at += line.length + 1
  }
  return { open, last }
}

export const blocksOf = (program: string): NotebookBlock[] => {
  const lines = program.split("\n"), { open } = scan(program)
  const blocks: { from: number, lines: string[] }[] = []
  let parted = true
  lines.forEach((line, i) => {
    if (line.trim() === "" && !open[i]) { parted = true; return }
    if (parted) { blocks.push({ from: i, lines: [] }) }
    parted = false
    blocks.at(-1)!.lines.push(line)
  })
  return blocks.map(({ from, lines: block }): NotebookBlock => {
    const to = from + block.length - 1
    if (block.every((line) => line.trimStart().startsWith(";"))) {
      return { kind: "text", source: block.map((line) => line.trimStart().replace(/^; ?/, "")).join("\n"), from, to }
    }
    // a cell shows no comma after its last line: that comma parts it from the next cell
    const source = block.join("\n"), { last } = scan(source)
    return { kind: "code", source: source[last] === "," ? source.slice(0, last) + source.slice(last + 1) : source, from, to }
  })
}
// The comments a code cell carries on lines of their own, outside any brackets, as prose:
// what its source says to a reader, for a view that draws the cell without its source. Those
// before the cell's last line of code stand above its value, those after it below, as written.
export const notesOf = (source: string): { above: string, below: string } => {
  const { open, last } = scan(source), lines = source.split("\n")
  let end = -1
  for (let i = 0, at = 0; i < lines.length; at += lines[i]!.length + 1, i++) { if (at <= last) { end = i } }
  const prose = (from: number, to: number): string => {
    const notes: string[][] = []
    let running = false
    for (let i = from; i < to; i++) {
      const note = !open[i] && lines[i]!.trimStart().startsWith(";")
      if (note && !running) { notes.push([]) }
      if (note) { notes.at(-1)!.push(lines[i]!.trimStart().replace(/^; ?/, "")) }
      running = note
    }
    return notes.map((note) => note.join("\n")).join("\n\n")
  }
  return { above: prose(0, end + 1), below: prose(end + 1, lines.length) }
}
export const cellsOf = (program: string): NotebookCell[] => blocksOf(program).map(({ kind, source }) => ({ kind, source }))

export const programOf = (cells: NotebookCell[]): string => {
  const written = cells.filter((cell) => cell.source.trim() !== "")
  const lastCode = written.findLast((cell) => cell.kind === "code")
  return written.map((cell) => {
    if (cell.kind === "text") { return cell.source.split("\n").map((line) => line === "" ? ";" : `; ${line}`).join("\n") }
    const { last } = scan(cell.source)
    return cell === lastCode || last < 0 || cell.source[last] === "," ? cell.source : `${cell.source.slice(0, last + 1)},${cell.source.slice(last + 1)}`
  }).join("\n\n")
}

// what a notebook runs: its code cells, in order
export const sourcesOf = (cells: NotebookCell[]): string[] => cells.filter((cell) => cell.kind === "code").map((cell) => cell.source)
