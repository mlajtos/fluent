// Gallery examples: Fluent source, a file each in examples/, by name. The page and the test
// suite import the same corpus (tests.ts runs them headless as a smoke suite). The gallery
// itself is one of them: a program that reads every example from Examples, the host's
// (name, source) pairs, itself among them.

import { COURSE } from "./course/index"
import xgallery from "./examples/gallery.fl" with { type: "text" }
import xno_precedence from "./examples/no-precedence.fl" with { type: "text" }
import xwhitespace_precedence from "./examples/whitespace-precedence.fl" with { type: "text" }
import xinfix_lambda from "./examples/infix-lambda.fl" with { type: "text" }
import xbroadcasting from "./examples/broadcasting.fl" with { type: "text" }
import xvector_addition from "./examples/vector-addition.fl" with { type: "text" }
import xcalling_conventions from "./examples/calling-conventions.fl" with { type: "text" }
import xmax_variations from "./examples/max-variations.fl" with { type: "text" }
import xgradient from "./examples/gradient.fl" with { type: "text" }
import xad_hoc_operators from "./examples/ad-hoc-operators.fl" with { type: "text" }
import xcombinators from "./examples/combinators.fl" with { type: "text" }
import xrank from "./examples/rank.fl" with { type: "text" }
import xinner_product from "./examples/inner-product.fl" with { type: "text" }
import xunder from "./examples/under.fl" with { type: "text" }
import xlerp from "./examples/lerp.fl" with { type: "text" }
import xreactive_slider from "./examples/reactive-slider.fl" with { type: "text" }
import xreactive_function_plot from "./examples/reactive-function-plot.fl" with { type: "text" }
import xdrawing from "./examples/drawing.fl" with { type: "text" }
import xtasks from "./examples/tasks.fl" with { type: "text" }
import xtasks_compressed from "./examples/tasks-compressed.fl" with { type: "text" }
import xtasks_mini from "./examples/tasks-mini.fl" with { type: "text" }
import xcalculator from "./examples/calculator.fl" with { type: "text" }
import xlinear_regression from "./examples/linear-regression.fl" with { type: "text" }
import xlinear_regression_compressed from "./examples/linear-regression-compressed.fl" with { type: "text" }
import xREPL from "./examples/REPL.fl" with { type: "text" }
import xexponential_decay from "./examples/exponential-decay.fl" with { type: "text" }
import xbox_cox from "./examples/box-cox.fl" with { type: "text" }
import xhalf_exp from "./examples/half-exp.fl" with { type: "text" }
import xdeep_delta_learning from "./examples/deep-delta-learning.fl" with { type: "text" }
import xdraw_and_slope from "./examples/draw-and-slope.fl" with { type: "text" }
import xfit_a_circle from "./examples/fit-a-circle.fl" with { type: "text" }
import xdrag_list from "./examples/drag-list.fl" with { type: "text" }
import xdrag_knob from "./examples/drag-knob.fl" with { type: "text" }
import xdrag_range from "./examples/drag-range.fl" with { type: "text" }
import xdrag_crop from "./examples/drag-crop.fl" with { type: "text" }
import xdrag_graph from "./examples/drag-graph.fl" with { type: "text" }
import xdrag_tiles from "./examples/drag-tiles.fl" with { type: "text" }
import xdrag_curve from "./examples/drag-curve.fl" with { type: "text" }
import xdrag_face from "./examples/drag-face.fl" with { type: "text" }
import xdrag_beads from "./examples/drag-beads.fl" with { type: "text" }
import xloss_landscape from "./examples/loss-landscape.fl" with { type: "text" }
import xdescent_path from "./examples/descent-path.fl" with { type: "text" }
import xgeometric_median from "./examples/geometric-median.fl" with { type: "text" }
import xdifferentiable_reach from "./examples/differentiable-reach.fl" with { type: "text" }
import xdifferentiable_aim from "./examples/differentiable-aim.fl" with { type: "text" }
import xdifferentiable_bezier from "./examples/differentiable-bezier.fl" with { type: "text" }
import xgradient_paint from "./examples/gradient-paint.fl" with { type: "text" }
import xdifferentiable_cloth from "./examples/differentiable-cloth.fl" with { type: "text" }
import xcaustics from "./examples/caustics.fl" with { type: "text" }
import xmoire_secret from "./examples/moire-secret.fl" with { type: "text" }
import xfrequency_space from "./examples/frequency-space.fl" with { type: "text" }
import xgrowing_automata from "./examples/growing-automata.fl" with { type: "text" }
import xoptimizer_race from "./examples/optimizer-race.fl" with { type: "text" }
import xmagnets_simulation from "./examples/magnets-simulation.fl" with { type: "text" }
import xmagnets_minimal from "./examples/magnets-minimal.fl" with { type: "text" }
import xmandelbrot from "./examples/mandelbrot.fl" with { type: "text" }
import xgame_of_life from "./examples/game-of-life.fl" with { type: "text" }
import xgame_of_life_tacit from "./examples/game-of-life-tacit.fl" with { type: "text" }
import xreaction_diffusion from "./examples/reaction-diffusion.fl" with { type: "text" }
import xlenia from "./examples/lenia.fl" with { type: "text" }
import xattention from "./examples/attention.fl" with { type: "text" }
import xb_type from "./examples/b-type.fl" with { type: "text" }
import xmnist from "./examples/mnist.fl" with { type: "text" }
import xerror_diffusion from "./examples/error-diffusion.fl" with { type: "text" }
import xdreamer from "./examples/dreamer.fl" with { type: "text" }
import xlooped_dreamer from "./examples/looped-dreamer.fl" with { type: "text" }
import xlooped_sudoku from "./examples/looped-sudoku.fl" with { type: "text" }
import xmakemore from "./examples/makemore.fl" with { type: "text" }
import xcamera_edges from "./examples/camera-edges.fl" with { type: "text" }
import xspectrum from "./examples/spectrum.fl" with { type: "text" }
import xpitch_detector from "./examples/pitch-detector.fl" with { type: "text" }
import xrecursion from "./examples/recursion.fl" with { type: "text" }

// a gallery example opens with a line break, as a template literal does
const example = (source: string) => "\n" + source

export const EXAMPLES = {
  "gallery": example(xgallery),
  "no-precedence": example(xno_precedence),
  "whitespace-precedence": example(xwhitespace_precedence),
  "infix-lambda": example(xinfix_lambda),
  "broadcasting": example(xbroadcasting),
  "vector-addition": example(xvector_addition),
  "calling-conventions": example(xcalling_conventions),
  "max-variations": example(xmax_variations),
  "gradient": example(xgradient),
  "ad-hoc-operators": example(xad_hoc_operators),
  "combinators": example(xcombinators),
  "rank": example(xrank),
  "inner-product": example(xinner_product),
  "under": example(xunder),
  "lerp": example(xlerp),
  "reactive-slider": example(xreactive_slider),
  "reactive-function-plot": example(xreactive_function_plot),
  "drawing": example(xdrawing),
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
  "recursion": example(xrecursion),
  ...COURSE,
}
