// Gallery examples: Fluent source, a file each in examples/, by name. The page and the test
// suite import the same corpus (tests.ts runs them headless as a smoke suite). The gallery
// itself is one of them: a program that reads every example from Examples, the host's
// (name, source) pairs, itself among them.

import { COURSE } from "./course/index"
import { LAIK } from "./examples/math-for-layman-iverson-sk/index"
import { ADVENT, ADVENT_DAYS } from "./examples/advent-of-code-2026/index"
import xgallery from "./examples/gallery.fluent" with { type: "text" }
import xfluent from "./examples/fluent.fluent" with { type: "text" }
import xstyle from "./examples/style.fluent" with { type: "text" }
import xcombinators from "./examples/combinators.fluent" with { type: "text" }
import xrank from "./examples/rank.fluent" with { type: "text" }
import xinner_product from "./examples/inner-product.fluent" with { type: "text" }
import xunder from "./examples/under.fluent" with { type: "text" }
import xreactive_function_plot from "./examples/reactive-function-plot.fluent" with { type: "text" }
import xdrawing from "./examples/drawing.fluent" with { type: "text" }
import xturbulence from "./examples/turbulence.fluent" with { type: "text" }
import xtasks from "./examples/tasks.fluent" with { type: "text" }
import xtasks_compressed from "./examples/tasks-compressed.fluent" with { type: "text" }
import xtasks_mini from "./examples/tasks-mini.fluent" with { type: "text" }
import xcalculator from "./examples/calculator.fluent" with { type: "text" }
import xlinear_regression from "./examples/linear-regression.fluent" with { type: "text" }
import xlinear_regression_compressed from "./examples/linear-regression-compressed.fluent" with { type: "text" }
import xREPL from "./examples/REPL.fluent" with { type: "text" }
import xexponential_decay from "./examples/exponential-decay.fluent" with { type: "text" }
import xbox_cox from "./examples/box-cox.fluent" with { type: "text" }
import xhalf_exp from "./examples/half-exp.fluent" with { type: "text" }
import xdeep_delta_learning from "./examples/deep-delta-learning.fluent" with { type: "text" }
import xdraw_and_slope from "./examples/draw-and-slope.fluent" with { type: "text" }
import xfit_a_circle from "./examples/fit-a-circle.fluent" with { type: "text" }
import xdrag_list from "./examples/drag-list.fluent" with { type: "text" }
import xdrag_knob from "./examples/drag-knob.fluent" with { type: "text" }
import xdrag_range from "./examples/drag-range.fluent" with { type: "text" }
import xdrag_crop from "./examples/drag-crop.fluent" with { type: "text" }
import xdrag_graph from "./examples/drag-graph.fluent" with { type: "text" }
import xdrag_tiles from "./examples/drag-tiles.fluent" with { type: "text" }
import xdrag_curve from "./examples/drag-curve.fluent" with { type: "text" }
import xdrag_face from "./examples/drag-face.fluent" with { type: "text" }
import xdrag_beads from "./examples/drag-beads.fluent" with { type: "text" }
import xmanifold3d from "./examples/manifold3d.fluent" with { type: "text" }
import xmanifold3d_top from "./examples/manifold3d-top.fluent" with { type: "text" }
import xmanifold3d_bird from "./examples/manifold3d-bird.fluent" with { type: "text" }
import xmanifold3d_duck from "./examples/manifold3d-duck.fluent" with { type: "text" }
import xmanifold3d_orbit from "./examples/manifold3d-orbit.fluent" with { type: "text" }
import xmanifold3d_toys from "./examples/manifold3d-toys.fluent" with { type: "text" }
import xrays_settled from "./examples/rays-settled.fluent" with { type: "text" }
import xmanifold3d_lamp from "./examples/manifold3d-lamp.fluent" with { type: "text" }
import xmanifold3d_clay from "./examples/manifold3d-clay.fluent" with { type: "text" }
import xmanifold3d_flange from "./examples/manifold3d-flange.fluent" with { type: "text" }
import xrays from "./examples/rays.fluent" with { type: "text" }
import xmemory from "./examples/memory.fluent" with { type: "text" }
import xmind from "./examples/mind.fluent" with { type: "text" }
import xletters from "./examples/letters.fluent" with { type: "text" }
import xparentheses from "./examples/parentheses.fluent" with { type: "text" }
import xease from "./examples/ease.fluent" with { type: "text" }
import xease_use from "./examples/ease-use.fluent" with { type: "text" }
import xglass from "./examples/glass.fluent" with { type: "text" }
import xglass_lens from "./examples/glass-lens.fluent" with { type: "text" }
import xsight from "./examples/sight.fluent" with { type: "text" }
import xsight_lamp from "./examples/sight-lamp.fluent" with { type: "text" }
import xmotion from "./examples/motion.fluent" with { type: "text" }
import xmotion_throw from "./examples/motion-throw.fluent" with { type: "text" }
import xrecords from "./examples/records.fluent" with { type: "text" }
import xnames from "./examples/names.fluent" with { type: "text" }
import xnameistext from "./examples/name-is-text.fluent" with { type: "text" }
import xloss_landscape from "./examples/loss-landscape.fluent" with { type: "text" }
import xdescent_path from "./examples/descent-path.fluent" with { type: "text" }
import xgeometric_median from "./examples/geometric-median.fluent" with { type: "text" }
import xdifferentiable_reach from "./examples/differentiable-reach.fluent" with { type: "text" }
import xdifferentiable_aim from "./examples/differentiable-aim.fluent" with { type: "text" }
import xdifferentiable_bezier from "./examples/differentiable-bezier.fluent" with { type: "text" }
import xgradient_paint from "./examples/gradient-paint.fluent" with { type: "text" }
import xdifferentiable_cloth from "./examples/differentiable-cloth.fluent" with { type: "text" }
import xcaustics from "./examples/caustics.fluent" with { type: "text" }
import xmoire_secret from "./examples/moire-secret.fluent" with { type: "text" }
import xfrequency_space from "./examples/frequency-space.fluent" with { type: "text" }
import xgrowing_automata from "./examples/growing-automata.fluent" with { type: "text" }
import xoptimizer_race from "./examples/optimizer-race.fluent" with { type: "text" }
import xmagnets_simulation from "./examples/magnets-simulation.fluent" with { type: "text" }
import xmagnets_minimal from "./examples/magnets-minimal.fluent" with { type: "text" }
import xmandelbrot from "./examples/mandelbrot.fluent" with { type: "text" }
import xgame_of_life from "./examples/game-of-life.fluent" with { type: "text" }
import xgame_of_life_tacit from "./examples/game-of-life-tacit.fluent" with { type: "text" }
import xreaction_diffusion from "./examples/reaction-diffusion.fluent" with { type: "text" }
import xlenia from "./examples/lenia.fluent" with { type: "text" }
import xattention from "./examples/attention.fluent" with { type: "text" }
import xb_type from "./examples/b-type.fluent" with { type: "text" }
import xmnist from "./examples/mnist.fluent" with { type: "text" }
import xerror_diffusion from "./examples/error-diffusion.fluent" with { type: "text" }
import xdreamer from "./examples/dreamer.fluent" with { type: "text" }
import xlooped_dreamer from "./examples/looped-dreamer.fluent" with { type: "text" }
import xlooped_sudoku from "./examples/looped-sudoku.fluent" with { type: "text" }
import xmakemore from "./examples/makemore.fluent" with { type: "text" }
import xcamera_edges from "./examples/camera-edges.fluent" with { type: "text" }
import xspectrum from "./examples/spectrum.fluent" with { type: "text" }
import xpitch_detector from "./examples/pitch-detector.fluent" with { type: "text" }

// a gallery example opens with a line break, as a template literal does
const example = (source: string) => "\n" + source

export const EXAMPLES = {
  "gallery": example(xgallery),
  "fluent": example(xfluent),
  "style": example(xstyle),
  "combinators": example(xcombinators),
  "rank": example(xrank),
  "inner-product": example(xinner_product),
  "under": example(xunder),
  "reactive-function-plot": example(xreactive_function_plot),
  "drawing": example(xdrawing),
  "turbulence": example(xturbulence),
  "tasks": example(xtasks),
  "tasks-compressed": example(xtasks_compressed),
  "tasks-mini": example(xtasks_mini),
  "calculator": example(xcalculator),
  "linear-regression": example(xlinear_regression),
  "linear-regression-compressed": example(xlinear_regression_compressed),
  "REPL": example(xREPL),
  "exponential-decay": example(xexponential_decay),
  "box-cox": example(xbox_cox),
  "half-exp": example(xhalf_exp),
  "deep-delta-learning": example(xdeep_delta_learning),
  "draw-and-slope": example(xdraw_and_slope),
  "fit-a-circle": example(xfit_a_circle),
  "drag-list": example(xdrag_list),
  "drag-knob": example(xdrag_knob),
  "drag-range": example(xdrag_range),
  "drag-crop": example(xdrag_crop),
  "drag-graph": example(xdrag_graph),
  "drag-tiles": example(xdrag_tiles),
  "drag-curve": example(xdrag_curve),
  "drag-face": example(xdrag_face),
  "drag-beads": example(xdrag_beads),
  "manifold3d": example(xmanifold3d),
  "manifold3d-bird": example(xmanifold3d_bird),
  "manifold3d-top": example(xmanifold3d_top),
  "manifold3d-duck": example(xmanifold3d_duck),
  "manifold3d-orbit": example(xmanifold3d_orbit),
  "manifold3d-toys": example(xmanifold3d_toys),
  "rays-settled": example(xrays_settled),
  "manifold3d-lamp": example(xmanifold3d_lamp),
  "manifold3d-clay": example(xmanifold3d_clay),
  "manifold3d-flange": example(xmanifold3d_flange),
  rays: example(xrays),
  memory: example(xmemory),
  mind: example(xmind),
  letters: example(xletters),
  parentheses: example(xparentheses),
  ease: example(xease),
  "ease-use": example(xease_use),
  glass: example(xglass),
  "glass-lens": example(xglass_lens),
  sight: example(xsight),
  "sight-lamp": example(xsight_lamp),
  motion: example(xmotion),
  "motion-throw": example(xmotion_throw),
  records: example(xrecords),
  names: example(xnames),
  "name-is-text": example(xnameistext),
  "loss-landscape": example(xloss_landscape),
  "descent-path": example(xdescent_path),
  "geometric-median": example(xgeometric_median),
  "differentiable-reach": example(xdifferentiable_reach),
  "differentiable-aim": example(xdifferentiable_aim),
  "differentiable-bezier": example(xdifferentiable_bezier),
  "gradient-paint": example(xgradient_paint),
  "differentiable-cloth": example(xdifferentiable_cloth),
  "caustics": example(xcaustics),
  "moire-secret": example(xmoire_secret),
  "frequency-space": example(xfrequency_space),
  "growing-automata": example(xgrowing_automata),
  "optimizer-race": example(xoptimizer_race),
  "magnets-simulation": example(xmagnets_simulation),
  "magnets-minimal": example(xmagnets_minimal),
  "mandelbrot": example(xmandelbrot),
  "game-of-life": example(xgame_of_life),
  "game-of-life-tacit": example(xgame_of_life_tacit),
  "reaction-diffusion": example(xreaction_diffusion),
  "lenia": example(xlenia),
  "attention": example(xattention),
  "b-type": example(xb_type),
  "mnist": example(xmnist),
  "error-diffusion": example(xerror_diffusion),
  "dreamer": example(xdreamer),
  "looped-dreamer": example(xlooped_dreamer),
  "looped-sudoku": example(xlooped_sudoku),
  "makemore": example(xmakemore),
  "camera-edges": example(xcamera_edges),
  "spectrum": example(xspectrum),
  "pitch-detector": example(xpitch_detector),
  ...ADVENT,
  ...COURSE,
  ...LAIK,
  ...ADVENT_DAYS,
}
