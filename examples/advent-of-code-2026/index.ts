// Advent of Code 2026 in Fluent: ?example=advent-of-code-2026 lists the days, and
// ?example=advent-of-code-2026-1 opens the first. Each day is a Fluent file beside this one;
// the examples' side lists only the days' list.

import contents from "./contents.fluent" with { type: "text" }
import day1 from "./day-01.fluent" with { type: "text" }
import day2 from "./day-02.fluent" with { type: "text" }
import day3 from "./day-03.fluent" with { type: "text" }
import day4 from "./day-04.fluent" with { type: "text" }
import day5 from "./day-05.fluent" with { type: "text" }
import day6 from "./day-06.fluent" with { type: "text" }
import day7 from "./day-07.fluent" with { type: "text" }
import day8 from "./day-08.fluent" with { type: "text" }
import day9 from "./day-09.fluent" with { type: "text" }
import day10 from "./day-10.fluent" with { type: "text" }
import day11 from "./day-11.fluent" with { type: "text" }
import day12 from "./day-12.fluent" with { type: "text" }

// a gallery example opens with a line break, as a template literal does
const example = (source: string) => "\n" + source

export const ADVENT = {
  "advent-of-code-2026": example(contents),
}

// the pages that open by their links alone
export const ADVENT_DAYS = {
  "advent-of-code-2026-1": example(day1),
  "advent-of-code-2026-2": example(day2),
  "advent-of-code-2026-3": example(day3),
  "advent-of-code-2026-4": example(day4),
  "advent-of-code-2026-5": example(day5),
  "advent-of-code-2026-6": example(day6),
  "advent-of-code-2026-7": example(day7),
  "advent-of-code-2026-8": example(day8),
  "advent-of-code-2026-9": example(day9),
  "advent-of-code-2026-10": example(day10),
  "advent-of-code-2026-11": example(day11),
  "advent-of-code-2026-12": example(day12),
}
