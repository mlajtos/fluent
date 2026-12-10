# Changelog

## Next

### Language

- A `( … )` list keeps the names its elements were bound to, so `(x: 3, y: 4)` is a record – and a list as any other, of two elements, the first at `_0`. A later element reads an earlier one, `(wide: 4, tall: 3, area: wide * tall)`; one name twice in a list is an Error, and a parenthesis that holds one binding is a list of one. The names go where the elements go, through `'`, `reverse`, `take`, `drop` and a gather; `++` joins by name, the later value in the earlier place and a new name at the end; `≡` compares the names and their order along with the values. The page Records has each rule as it runs.
- `:x` is the name x, and a name is a text: `:x ≡ "x"`, and `:` of a text is that text, so `:("col" ++ format(2))` is a name made from parts. `point_(:y)` reads the element of that name, `point_(:y, :x)` a smaller list that keeps the names, and a name the list lacks is an Error that says which it has. A word nothing is bound to is an Error, unknown name. It was a value of a kind of its own, and a word bound to one looked that name up in turn: `a: b, b: 3, a` was 3.
- A pattern takes a list apart, and the pattern says how: words take by place, `(first, second): (10, 20)`, and names take by name, `(:area, :wide): room`, in any order and only those asked for. Words on a list that has names are an Error that says how to take it. A list in a cell is taken as it is now, and each word follows its element.
- A call that names its arguments hands the function one list with those names, `pet(name: "Rex", breed: "Setter")`, which the function takes apart by name; a call names every argument or none. The values a function works on stand before it and the named list after it, `xs trace (hue: :crimson)`. A binding among arguments was read in order and its name dropped: `f(n: 2, n * 10)` was f(2, 20).
- `list put (key, value)` is the list with one element changed, by its name or its place, and the list has to have it: `(x: 3, y: 4) put (:y, 40)`. `ListUpdate(list, changes)` changes the elements a list has and adds none – over a list of defaults it fills in what a call left out, and a misspelt name is an Error. `ListNames`, `ListValues` and `ListNamed` cross between names and data.
- A file gives another file its words. `export(a, b)` names what a file gives, once, of the names it bound, and `import` gives the module: a list of those words under their names, taken apart by name as any such list – `(:camera, :shot): import("https://mlajtos.github.io/fluent/examples/rays.fluent")`, in any order, an operator's name as a text, `"∪"`, and a name the file did not export is an Error that lists what it has. A file is named by its whole address, written out; it is read before the program runs, and it runs once, in a scope of its own under the Prelude, so its cells are the same cells for every run until another program is opened. `ModuleExport` and `ModuleImport` are the canonical names. Fluent source lives in `*.fluent` files.
- A symbol glued to what follows is its prefix, and it takes only its neighbour – a name, a number, a call or a parenthesis – wherever a value stands: `1 + #k` and `0 ..< #xs` need no parentheses, and `-x^2` is −x squared, as `-x ^ 2` is. An operator spaced on its left and glued on its right is the prefix of what follows: `f -y` is `f(-y)`, as `f -1` was, while `x - y` and `x-y` subtract. A number has no sign of its own: `-1` is `-` applied to 1, and subtraction is the engine's, `TensorSubtract`. A prefix before an index takes the whole: `#xs_0` is the count of xs, picked – the count of its first item is `#(xs_0)`. A name glued between two operands is their operator, as a glyph is: `(x)mul(2)` is `mul(x, 2)`, as `(x)*(2)` is `x * 2`. A spaced operator is any operand, a prefix too: `3 ⍨sub 10` is 7, as `3 (⍨ sub) 10` is.
- `chunk` works on the items of every kind – a tensor's rows, a list's elements, a string's characters – and so does `sort` with a key. `chunk(x, f)` cuts x into runs where f says two neighbours part: `"mississippi" chunk =` is ("m", "i", "ss", "i", "ss", "i", "pp", "i"). `x cut lengths` gives x in pieces of the lengths given – `[1, 2, 3, 4, 5] cut [2, 3]` is ([1, 2], [3, 4, 5]) – reading the lengths at once, so the pieces of a long x cost one read from the GPU, not one a piece; chunk and split are made of it. `x split sep` cuts x at every item equal to sep and leaves the separators out – `[1, 0, 2, 3, 0, 4] split 0` is ([1], [2, 3], [4]) – and a string at every separator text, as `StringSplit` does. `x sort key` orders the items by their keys and keeps equal keys in order. A chain reads one step a line: `ids . sort chunk = sort # take -3 each (_ ⟜ 0) reduce *` multiplies the three IDs seen most often.
- `⌿`, `¨` and `⍀` – reduce, each and scan – no longer make a function when given only f: a function is written out, `{ x | x ⌿ ⌊ }` is the minimum.
- In a string `\n` is a line break and `\t` a tab; any other character after `\` stands for itself, as before. `format` writes them back, so `⍎(⍕s)` is s again: `StringSplit(input, "\n")` cuts a text into its lines.
- `/` only divides, as `÷` does. Reduce and scan type in ASCII as `//` and `\\`: `[1, 2, 3, 4] // +` is 10, `[1, 2, 3, 4] \\ +` is [1, 3, 6, 10].
- `⟜` and `⊸` type in ASCII as `._` and `_.`, each drawn as its glyph is. A function they bind is a constant function: `⌿ ⟜ { + }` sums, while `(÷ ⟜ √)(16)` is 16 ÷ √16.
- `identity(…)` gives its arguments as they are – one is itself, more of them a list: `identity(2, 3)` is (2, 3), and `x . identity` is x. What folding nothing with f gives is `neutral(f, v)`, as `add` is `neutral(TensorAdd, 0)`.
- `x . f` hands x on whole, a list too: `("ab", "cde", "f") . #` is 3, where it was the length of "ab". A list spreads as arguments only when written out, `apply(f, (a, b))`; the larger of two is `(a, b) ⌿ ⌈` or `a ⌈ b`.
- Given one argument, `<` and `>` grade it, up and down, as in K: `<[3, 1, 2]` is [1, 2, 0], `>[3, 1, 2]` is [0, 2, 1], and `x_(<x)` sorts x. `trim(text)` cuts the white space off both ends: `trim("  57\n")` is "57".
- `grade` is `⍋`, and `argsort` stays its other name. `↑` and `↓` are `take` and `drop`: `"hello" ↑ 3` is "hel".
- `Φ` is gone: a fork is `f (∘ g) h`. `∘` given one function lifts it from numbers to functions, as `⊗` lifts one to tables – `f (∘ +) g` is f plus g, `Σ (∘ ÷) #` the mean – and given two it composes them, as before. `fork` is the name of the lift: `f (fork +) g`.
- Text is a row of characters, as in J. `sort`, `⍋`, `=`, `<`, `shape`, `⍴` and `permute` take a string – and so do `transpose`, `⊗`, `≠`, `>`, `≤` and `≥`, which are made of them: `sort("REVEL")` is "EELRV", `"REVEL" = "LEVER"` is [0, 1, 1, 1, 0], `"aeiou" (⊗ =) s` finds the vowels of s. A ( … ) list of strings of one length is the table of them, a string a row: `transpose(("ab", "cd"))` is ("ac", "bd"). Each verb is the cascade of its Tensor member and its String one – `StringSort`, `StringArgSort`, `StringEqual`, `StringLess`, `StringShape`, `StringReshape`, `StringPermute`, each the Tensor one on the codes – and `StringOnly(f)` keeps a member for text as `TensorOnly(f)` keeps one for numbers. `StringToCodes` takes a table of words to the table of their codes, and `CodesToString` gives it back.
- `⍤` takes two ranks, the left argument's and the right's, as J does: `a (@ ⍤ [2, 1]) vs` is the matrix a times each vector of vs. One argument takes the right rank.
- A count below 0 in a path steps backwards through the inverse: `(f ⍣ (-3 ... 3))(x)`.
- The slope of `x ^ 0` is 0 at x = 0 too: a polynomial written with powers has a slope there.
- The slope of a product holds where a factor is 0, and so does its second slope: `∇({ x | Π(x) })([2, 0, 3])` is [0, 6, 0], where it was [0, 0, 0].
- `StringReplace(s, part, by)` writes every part of s as by.
- `table` is a name of `⊗`: `a table(f) b`.

### IDE

- The page's source draws only the lines near the screen: its editor is a window three screens tall that moves with the sheet, each line where it stands, so both sides still move together in every frame. In the 3 894 lines of the one-file book a change of a decoration took 149 ms, and 2.6 ms now; scrolling over the values no longer drops frames, and a key typed waits 72 ms for its frame in a development build, from 280, and 48 ms in a production one.
- The tint over the row under the pointer, and the bar beside the cursor's row, are laid over the sheet; they are no decorations in the editor.
- A matrix of up to 24 columns and 600 numbers shows each number in its cell; the numbers size to the cell, and the whole number shows on hover. It was 19 numbers.
- A saved link no longer carries the version it was written in, and links from before 2026-10-24 are no longer rewritten as they load: `migrate.ts` is gone.
- `Table(values, rows?, columns?)` shows a table: a matrix number by number, right-aligned, each number whole on hover – or a list of rows of any values. Its rows and columns are headed by the values listed. A cell's table follows the cell.
- A newer text stops the run of an older one at its next cell, so the keys typed while a program runs cost one run more, not two. In the one-file book the values show 1.46 s after the last of ten keys typed, from 2.18.
- A cell is parsed once for its text: an edit parses the cells it changed. In the one-file book parsing took about a second of every run.
- A picture off the screen is not drawn, so Safari scrolls a page of many pictures without compositing each one, and the page no longer jumps after an evaluation in Chrome.
- A function under `⍤` or `⍣` that fails gives its Error after one run. `({ v | Σ(v) + nope } ⍤ 1)(rows)` ran once for every row before it answered – for a picture's look with a name half typed, once for each of 83,200 rays, and the page stood still. What a function does to a cell that has no numbers yet it does to every cell, so `⍤` runs it cell by cell only when it reads its cell's numbers – a branch on them – or writes a cell. A pick at a computed place, `v_argmax(v)`, is no such read: its bounds are checked for every cell at once, with the same Error, and a list a function gives is stacked as `[ … ]` stacks one.

### Engine

- A reduction over a join reduces the pieces. `stack` and `++` are a sum of pads, each piece with zeros around it, so one loop over the joined axis computed every piece at every step – n pieces, n² values – and past a kernel's size the plan stored the whole stack. Now a maximum, a minimum and their winner over a join fold its pieces, a sum and a product do while every piece after the first is one term, and a slice that lies in one piece reads that piece: through maps, broadcasts, reshapes that add or drop an axis of 1, permutes and slices along other axes. The numbers are the loop's, bit for bit. Toys on a floor, as it is written, shows 65, 61, 63 and 61 pictures a second with 3, 4, 5 and 6 toys where it showed 18, 11, 6 and 3; at 8 toys the normal's kernel alone took 10.8 ms of a picture, for the winner of 8.
- A count loop whose step makes each number of its state from that number alone – a ray's walk – takes its turns in the thread on the GPU: one run of the kernel for 64 steps where each step was a run, and a thread stops when the step gives back the bits it was given, since every step after would. On the host a count loop ends when its whole state stops changing. The walk of a picture of 100,800 rays takes 0.34 ms where it took 1.86, 0.84 for 3.7 with 8 toys.
- A step that makes each cell of its state from that cell alone takes its turns in the thread too, a cell the numbers along the state's last axis: a thread carries its cell's numbers, steps them together and stops when all of them come back as they were. The shadow of Rays is such a loop – how far it has gone toward the light and the least share of light it has seen, each made from the other – and its 24 steps were 24 runs. What a cell's numbers share is computed once a step. The shadows of a picture of 100,800 rays take 1.0 ms where they took 2.1, 1.4 for 3.1 with 8 toys; at 720 × 560 Toys on a floor shows 41, 36, 32, 29, 24 and 22 pictures a second with 3 to 8 toys where it showed 32, 28, 27, 25, 22 and 20.
- A pick at a place known as the plan is made, `s_0` of a cell under `⍤`, is read at that place: the kernel computed the place from the number 0 each time, and its index was no index a rule could read.
- On the GPU `-0 + 0` is 0, as on the CPU, and so is a sum of -0s: Metal's compiler dropped a 0 it could see from a sum, and gave -0.
- On the GPU, a loop inside a loop no longer fails with `unbound leaf`. A loop that a second loop starts from, or closes over, runs before the second one's first step, so its result is not given back with that step while the step around both still reads it. And a value an inner step computed on the device and gave back is computed again where it is read next. It showed where `⍣` ran inside `⍣` under ∇ – `vary` over three hops of a ball; on the CPU the same program ran.
- A count loop over a state small enough for the host runs its steps after the first as one order of nodes, each computed again from the step before: no graph is built for a step, nor cut, nor sorted. The host computes a node in a plain loop an op, and a view by its strides. The cloth's 16 ticks a frame take 4.8 ms where they took 10.4, with the same numbers bit for bit, and its picture is shown 34 times a second where it was 20.

### Gallery

- Motion is a library for a ball that flies and bounces off the solids of Solids as values: `flight`, `meets`, `hop`, `trail`, `strobe`, `gravity`. Time is not cut into steps – a flight is one curve and a meeting one moment of it, made exact by a step of Newton's – so where a ball lands has a ∇ by how it was thrown. In A throw found by ∇ the landing is dragged over the floor, and `vary` finds the throw that lands there, through three flights, the floor and a wall.
- Glass is a library for clear things: `bend` is Snell's law, `crossing` a ray's way through any solid, and `glazed` a look of a look, as `mirrored` of Rays is. In A lens ground by ∇ the focus of a lens is dragged along its line, `vary` finds the radii of the two faces that gather the light there, and the lens lies over a floor of tiles.
- Sight is a library for reading a picture back: `sight` is what a camera of Rays sees as numbers, `apart` how far two pictures are, `large` shows a small one. In Where does the lamp hang? a lamp is dragged over a scene, and a second one finds its place from the picture of 40 by 32 rays alone, by ∇ sixty times a second.
- Differentiable cloth is a cloth in space: 6 × 6 knots hang from two corners over a ball, and their energy counts the ball and the ground by their distance alone. A frame is 16 ticks of a 960th of a second in one `⍣`, a knot's way losing a little and gaining the slope a tick, so the cloth falls as fast as a thing does and holds however fast a handle is dragged. The ball rolls to and fro, 50 mm either way in 4 seconds: its middle is a cell the frame's number sets, and the cloth it comes to is pushed aside. Its picture is a ray a unit, 480 by 360: each triangle of the cloth has a measure of its own – its two sides and the way from the eye, undone – and a ray meets a triangle by three sums. It was a flat sheet, whose meshes turned inside out and stayed so when its corners were brought together – a mesh inside out has every thread at its length.
- Rays exports `heaven`, the color of its sky.
- A picture of Rays has its outlines mixed with what lies beyond them, at one ray a unit as before. A ray landed once the surface was nearer than its unit is wide, so an outline was a stair. `covers` says how much of its unit the surface a ray found covers, from a parabola of the scene's distance along the ray; `see` brings that back as a sixth row, and `shot` mixes each ray with the one two units out along the normal, where that one went clearly farther: `edged`. A crease, a line where a thing stands on the ground, the rim of a bite cut by `∖` and the outline of glass stay as they were. A look brings back six rows; the cloth's look gives its unit covered whole. The two balls' picture takes 13.5 ms for 12 on the GPU, the cloth's 22.5 for 22.
- A picture that settles shows the mirror on tiles of Rays with its stairs gone – a tile's edge, an outline, and all of it once more in the mirror. A ray goes through the middle of its unit, so a unit shows one place. The camera looks a hair `aside` each frame, less than a unit – `moved` says how far – and the picture is the mean of the frames so far: 32 of them settle in about half a second, and a frame costs what it did.
- Toys on a floor is a scene to play with: a button makes a ball, a box or a rod where there is most room, a press sends one ray to find the toy under the pointer, a drag carries it over the floor, and a drag that starts on the floor turns the camera. A toy is a row of three numbers in a cell. While the button is held each frame is the picture as it is; once the hand lets go it settles.
- A camera of Rays can look along the ground. A ray that skims a plane is near it at every step, so its 56 steps ended in the air: the ground was cut short of the horizon, with notches beside whatever stood near a ray's way. `walk(things, plane)` is the walk past things and over a plane – the things as far as they are near, the plane as far as it lies along the ray, which one division says – and `see` takes the two apart: `see(things, ground, lights, made)`, where it was `see(things ∪ ground, lights, made)`. Every page over Rays calls it so. In Toys on a floor the camera comes down to 15 mm over the floor, and a press finds its toy by the same walk.
- An outline of Rays stays soft down to the ground. `edged` mixes an outline with its neighbour whenever that one went no nearer; it asked for four units' width farther, so the last rows of an outline over the ground stayed hard, dark and a unit wider. A thing's share of its unit is asked of the things alone – the ground just behind an outline passed for the thing.
- Two things of Rays that stand close leave no pale arc where the outline of the front one crosses the one behind. A ray landed within a whole unit of a surface, so one that passed an outline more than half a unit off, where it covers nothing of its unit, landed on it and left it to `covers` to say so; and `covers` took its second distance four units on, where the scene was already nearer to the thing behind, and said the ray went in. A ray lands within half a unit, as far as its unit reaches, and `covers` looks one unit on.
- Rays exports `walk`, and `aside` and `moved`, which the two pages that settle wrote each for itself. `moved` names `plastic`, the number its steps are measured by.
- In Toys on a floor a button makes a toy by its name: `make(:ball)`.
- In Toys on a floor the toys are one solid, each joined to the next by `∪`: the walk and the light ask that one solid, and `gaps`, a distance a toy, says which toy a place belongs to.

## 2026-11-27 – A program reads as a document, and a course is written in it

From 2026-11-06 to 2026-11-27. The commit messages say each change in detail; this is the map.

### Changes that touch existing programs

- `·` and `@` are the matrix product: `A @ B`. `·` was a third name of `×`, and `@` applied a function, which is `apply(f, x)` now.
- A blank line ends a cell. The line before it is the cell's value, and the page shows it.
- Each – `x ' f` – gives f the item alone: its place in the list is no longer handed to f as a second argument, where `xs ' round` and `xs ' Σ` took it for their places and their axis. `ListMap(list, { item, i | … })` gives the place.
- Reading order is meaning: a line reads the names bound above it, in a program, a list and a function alike, and a name bound further down is unknown there. A function's body is read when it is called, so functions still name each other in any order. From 2026-11-19 to 2026-11-27 a line that read a name bound further down waited for it.
- `${ … }` draws the same random numbers each time it runs. A draw is named by the definitions around it, and the cell `seed` moves them all.
- Twelve examples of one line each are one page, `?example=fluent`; their own links are gone.
- In the page's source ⌘F is the browser's, and finds in the prose and the source alike.

### Language

- A line of a program is an instant: what it worked out is computed once, for every later line that reads it. No `${ $… }` is needed to hold a value.
- `∇` at a list of arrays gives the gradients as a list of the same shape.
- An array runs backwards exactly: `(A ⍣ -1)(b)` is the x with `A @ x = b`, by elimination, for one right side or a table of them. Newton's method, element by element, could not solve these.
- `round(x, places)` keeps that many decimal places.
- `x ≈ y` is 1 when two values are the same numbers on the scale of the whole – what a solved system gives back is near its right side, where `≡` holds every element to its own size. The doc cards' `≈` examples run as they are written.
- `⍣` with a list of counts gives the value after each of them – the path of an iteration: `(step ⍣ (0 ... 60))(start)`. It is written in the Prelude.
- `...` of one number counts from 0, as `..<` does; `through` is its name.
- `⍴` of one argument is `shape`.
- Figures draw data in the data's own units: `figure`, `mark`, `contour` and `axes`.

### IDE

- One page: the program as it draws, beside its source. Each cell's prose and value stand at the height of its lines, and both sides scroll as one sheet.
- An edit keeps what the page has drawn for the cells it did not touch – their values, their pictures and their rows – and a line typed or taken away moves nothing under it.
- The row under the pointer is tinted on both sides, and stays tinted when the pointer crosses from one side to the other.
- Safari: a picture no longer shows another canvas's picture for a frame while the page scrolls, and a key typed over text selected backwards by the keyboard replaces it at the first press.
- A function a cell gives is drawn: its doc card, and its source when another cell or the Prelude wrote it.
- `Scrubber(x, step, [lo, hi])` takes the ends its value stays within.
- The examples open from a side beside the page.
- A program opened is not an edit of the one before: it keeps none of its cells and is read from its top.
- Pages for a pen: a copybook, a canvas and the hand's forms (`?copybook`, `?canvas`, `?hand`). The ink is read by readers of one hand, written in Fluent in [ink/reader.fluent](ink/reader.fluent).

### Engine

- ∇ through steps that stack and unstack is planned in tens of ms, where it took seconds.
- Safari: two synchronous reads in one task no longer give the first one's numbers twice, and a loop of a thousand steps no longer loses the device.

### Course, gallery

- A machine-learning course, 73 lessons in Slovak over 13 weeks, in [course/](course/): each lesson is a program that reads as a document.
- Each example is a file in [examples/](examples/), and every one reads as a document: an introduction, a caption over each cell, and each cell ends in what it shows.
- `?example=fluent` walks the whole language on one page, and `?example=style` is the style guide with every line computed: [examples/style.fluent](examples/style.fluent) replaces Style.md.
- The gallery and the course write `*`, `@`, `'` and `:=`.
- The tacit Game of Life wraps around its edges, as the plain one does.

### Documents

- The design documents – the engine, time, the arity plan – are in [docs/](docs/).

### Deploy

- The build runs in Playwright's own image, with both browsers in it; a run on another branch tests and builds, and deploys nothing.

## 2026-11-05 – Fluent runs on its own engine

324 commits, from 2026-10-15 to 2026-11-05. The commit messages say each change in detail; this is the map.

### Changes that touch existing programs

- `Describe` and `Tensor` are gone.
- `window` replaces `windows` and `chunks`.
- `scan` runs along the leading axis, as `reduce` does, and is always a left-to-right fold; `associativeScan` is the fast one, for an f you vouch is associative.
- `←` and `:=` are one write; `$( )` makes a place.
- Every array is 32-bit float; the dtype tags are gone.
- A program binds under the Prelude, not over it.
- A range is the whole numbers between its ends.
- A saved link carries the version it was written in, and an older link is migrated as it loads.

### Engine

- Fluent computes on its own engine, in `engine/`, on the CPU and on WebGPU; jax-js is gone. [OwnEngine.md](docs/OwnEngine.md) describes it.
- Kernels are fused and planned: a value read twice is computed once, contractions are tiled, a reduction to few outputs splits over workgroups, and small inputs share a binding.
- `⍣` runs as one engine loop step, and as one loop over a `⍤` frame.
- `∇` grows linearly through `⍢`, `⍣` and gathers under `⍤`. A maximum's derivative is its winner's, and 0 × ∞ is 0, so higher derivatives hold at 0.
- A value nothing reads frees its device buffer at once. A plan that needs more than 2 GB at once is an Error.
- The same program draws the same random numbers on every run.
- The CPU and the GPU agree on −0, on NaN and on a maximum; tanh is ±1 far from 0 on Metal.

### Language

- The Prelude is Fluent, in [prelude.fluent](prelude.fluent): arithmetic, comparisons, shape functions, `⊗`, `⍤`, `∙`, the tacit combinators, optimizers, drawing, `plot`, `einsum` and the FFT. `language.ts` is 41% smaller.
- One vocabulary for arrays, lists and strings: `length`, `take`, `drop`, `reverse`, `concat`, `x_i`.
- Each, reduce and scan walk the items, data first: `x ¨ f`, `x ⌿ f`, `x ⍀ f`. They also type as ASCII, as in K: `x ' f`, `x / f`, `x \ f`. `/` divides by anything but a function.
- `++` is `concat`, `⍕` is `format` and `⍎` is `execute`; `⍎(⍕x)` is x for data.
- `÷` and `^` have one-argument forms; `⌺` is an operator.
- `⍣ -1` inverts a function by Newton's method, per element; `⍢` is Under.
- An array applied is its linear map.
- Errors are values. `◌` is an argument not given; an unknown name fails with its name; a failing statement fails its block; `cascade`, `cond` and `try` choose between candidates that answer or decline.
- An optimizer is a value, `optimizer(init, rule)`, and it trains what its loss reads. sgd, adam, adamw, adagrad, rmsprop, adadelta, adamax, nadam, radam, amsgrad, adabelief, yogi, lion, lamb and muon are built on it. `opt()` is its memory, so a checkpoint can hold it.
- Cells, computeds and occurrences make one model of state; [Time.md](docs/Time.md) describes it. `Storage(key)` keeps a value in the browser across reloads.
- `memo` keeps a function's answers; a function carries its identity element, and folding nothing gives it.
- `StringFind` and `StringSplit`.

### Pictures

- A picture is a Fluent value: `draw`, `dots`, `line`, `polygon`, `bezier`, `arc` and `letters`, lit with inks. They are drawn in units, at the display's own pixels.
- Fonts are values, in [fonts.fluent](fonts.fluent): BQN386 and Hyperlegible.
- `plot`, `viridis`, `heat` and `bars` are in the Prelude; Plotly is gone.
- `drag(model, spots, move, view)` lets a hand move a state.

### IDE

- The program runs in a worker, which paints every picture and parses for the editor. A lost GPU starts another worker.
- The page opens on the Tour.
- Typing a glyph's name offers the glyph: `each` gives `¨`.
- An Error is marked where it happens, in the editor and in the view.

### Gallery and Tour

- New examples: Caustics, Differentiable Bézier, Moiré secrets, Learning in frequencies, The Looped Sudoku Solver, makemore, The Descent Path, Around, Drawing as values, and eleven where you drag a state by hand.
- The Looped Dreamer learns makemore's 32,033 names.
- `?example=gallery` lists every example in a table.
- The Tour has a Draw it room, and its checks test what the code does.
- `Style.md` says how to lay out Fluent so the notation does the work, and the gallery follows it.
