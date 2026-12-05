// The machine-learning course's programs, one per lecture topic, as gallery examples:
// ?example=ml opens their table of contents, ?example=ml-1-1 the first. Each is a Fluent
// file beside this one.

import obsah from "./0-obsah.fluent" with { type: "text" }
import ml11 from "./1-1-linearna-regresia.fluent" with { type: "text" }
import ml12 from "./1-2-parcialne-derivacie.fluent" with { type: "text" }
import ml13 from "./1-3-uzavrete-riesenie.fluent" with { type: "text" }
import ml14 from "./1-4-numpy.fluent" with { type: "text" }
import ml21 from "./2-1-maticovy-pocet.fluent" with { type: "text" }
import ml22 from "./2-2-normalne-rovnice.fluent" with { type: "text" }
import ml23 from "./2-3-chybove-funkcie.fluent" with { type: "text" }
import ml24 from "./2-4-gradientova-metoda.fluent" with { type: "text" }
import ml25 from "./2-5-stochasticka-gradientova-metoda.fluent" with { type: "text" }
import ml26 from "./2-6-linearne-programovanie.fluent" with { type: "text" }
import ml27 from "./2-7-generalizovana-regresia.fluent" with { type: "text" }
import ml28 from "./2-8-stredna-hodnota.fluent" with { type: "text" }
import ml29 from "./2-9-model-ucenia.fluent" with { type: "text" }
import ml31 from "./3-1-vychylka-a-rozptyl.fluent" with { type: "text" }
import ml32 from "./3-2-krivky-ucenia.fluent" with { type: "text" }
import ml33 from "./3-3-ridge-regresia.fluent" with { type: "text" }
import ml34 from "./3-4-lasso.fluent" with { type: "text" }
import ml35 from "./3-5-holdout-testing.fluent" with { type: "text" }
import ml41 from "./4-1-z-regresie-klasifikacia.fluent" with { type: "text" }
import ml42 from "./4-2-maximalna-vierohodnost.fluent" with { type: "text" }
import ml43 from "./4-3-logisticka-regresia.fluent" with { type: "text" }
import ml44 from "./4-4-neuronova-siet.fluent" with { type: "text" }
import ml45 from "./4-5-spatna-propagacia.fluent" with { type: "text" }
import ml46 from "./4-6-automaticke-derivovanie.fluent" with { type: "text" }
import ml51 from "./5-1-linearny-klasifikator-a-odstup.fluent" with { type: "text" }
import ml52 from "./5-2-najvacsi-odstup.fluent" with { type: "text" }
import ml53 from "./5-3-podporne-vektory.fluent" with { type: "text" }
import ml54 from "./5-4-logisticka-regresia-a-najvacsi-odstup.fluent" with { type: "text" }
import ml55 from "./5-5-konvolucia.fluent" with { type: "text" }
import ml61 from "./6-1-lagrangeove-multiplikatory.fluent" with { type: "text" }
import ml62 from "./6-2-dualita.fluent" with { type: "text" }
import ml63 from "./6-3-dualna-uloha-svm.fluent" with { type: "text" }
import ml64 from "./6-4-kernelovy-trik.fluent" with { type: "text" }
import ml65 from "./6-5-jadra.fluent" with { type: "text" }
import ml66 from "./6-6-makky-odstup.fluent" with { type: "text" }
import ml71 from "./7-1-entropia-a-informacny-zisk.fluent" with { type: "text" }
import ml72 from "./7-2-algoritmus-id3.fluent" with { type: "text" }
import ml73 from "./7-3-ciselne-atributy.fluent" with { type: "text" }
import ml74 from "./7-4-regresny-strom.fluent" with { type: "text" }
import ml75 from "./7-5-bagging.fluent" with { type: "text" }
import ml76 from "./7-6-nahodny-les.fluent" with { type: "text" }
import ml81 from "./8-1-adaboost.fluent" with { type: "text" }
import ml82 from "./8-2-preco-adaboost-funguje.fluent" with { type: "text" }
import ml83 from "./8-3-gradient-boosting.fluent" with { type: "text" }
import ml84 from "./8-4-pac-ucenie.fluent" with { type: "text" }
import ml85 from "./8-5-konecna-mnozina-hypotez.fluent" with { type: "text" }
import ml86 from "./8-6-ked-ciel-nie-je-medzi-hypotezami.fluent" with { type: "text" }
import ml91 from "./9-1-obdlzniky-pre-kazde-rozdelenie.fluent" with { type: "text" }
import ml92 from "./9-2-rozbitie-mnoziny.fluent" with { type: "text" }
import ml93 from "./9-3-vc-dimenzia-v-rovine.fluent" with { type: "text" }
import ml94 from "./9-4-rastova-funkcia-a-sauerova-lema.fluent" with { type: "text" }
import ml95 from "./9-5-pac-odhad-cez-vc-dimenziu.fluent" with { type: "text" }
import ml101 from "./10-1-hlavne-komponenty.fluent" with { type: "text" }
import ml102 from "./10-2-pca-ako-kompresia.fluent" with { type: "text" }
import ml103 from "./10-3-k-means.fluent" with { type: "text" }
import ml104 from "./10-4-k-medoids.fluent" with { type: "text" }
import ml105 from "./10-5-hierarchicke-zhlukovanie.fluent" with { type: "text" }
import ml111 from "./11-1-kde-pca-nestaci.fluent" with { type: "text" }
import ml112 from "./11-2-pca-cez-gramovu-maticu.fluent" with { type: "text" }
import ml113 from "./11-3-kernel-pca.fluent" with { type: "text" }
import ml114 from "./11-4-sne-podobnosti.fluent" with { type: "text" }
import ml115 from "./11-5-t-sne.fluent" with { type: "text" }
import ml116 from "./11-6-citanie-mapy-t-sne.fluent" with { type: "text" }
import ml121 from "./12-1-markovovsky-rozhodovaci-proces.fluent" with { type: "text" }
import ml122 from "./12-2-hodnota-strategie.fluent" with { type: "text" }
import ml123 from "./12-3-value-iteration.fluent" with { type: "text" }
import ml124 from "./12-4-spojite-stavy.fluent" with { type: "text" }
import ml125 from "./12-5-fitted-value-iteration.fluent" with { type: "text" }
import ml131 from "./13-1-on-line-ucenie.fluent" with { type: "text" }
import ml132 from "./13-2-halving-algoritmus.fluent" with { type: "text" }
import ml133 from "./13-3-vahovana-vacsina.fluent" with { type: "text" }
import ml134 from "./13-4-nahodna-vahovana-vacsina.fluent" with { type: "text" }
import ml135 from "./13-5-zhrnutie-semestra.fluent" with { type: "text" }
import kreslenie from "./x-kreslenie.fluent" with { type: "text" }

// a gallery example opens with a line break, as a template literal does
const example = (source: string) => "\n" + source

export const COURSE = {
  "ml": example(obsah),
  "ml-1-1": example(ml11),
  "ml-1-2": example(ml12),
  "ml-1-3": example(ml13),
  "ml-1-4": example(ml14),
  "ml-2-1": example(ml21),
  "ml-2-2": example(ml22),
  "ml-2-3": example(ml23),
  "ml-2-4": example(ml24),
  "ml-2-5": example(ml25),
  "ml-2-6": example(ml26),
  "ml-2-7": example(ml27),
  "ml-2-8": example(ml28),
  "ml-2-9": example(ml29),
  "ml-3-1": example(ml31),
  "ml-3-2": example(ml32),
  "ml-3-3": example(ml33),
  "ml-3-4": example(ml34),
  "ml-3-5": example(ml35),
  "ml-4-1": example(ml41),
  "ml-4-2": example(ml42),
  "ml-4-3": example(ml43),
  "ml-4-4": example(ml44),
  "ml-4-5": example(ml45),
  "ml-4-6": example(ml46),
  "ml-5-1": example(ml51),
  "ml-5-2": example(ml52),
  "ml-5-3": example(ml53),
  "ml-5-4": example(ml54),
  "ml-5-5": example(ml55),
  "ml-6-1": example(ml61),
  "ml-6-2": example(ml62),
  "ml-6-3": example(ml63),
  "ml-6-4": example(ml64),
  "ml-6-5": example(ml65),
  "ml-6-6": example(ml66),
  "ml-7-1": example(ml71),
  "ml-7-2": example(ml72),
  "ml-7-3": example(ml73),
  "ml-7-4": example(ml74),
  "ml-7-5": example(ml75),
  "ml-7-6": example(ml76),
  "ml-8-1": example(ml81),
  "ml-8-2": example(ml82),
  "ml-8-3": example(ml83),
  "ml-8-4": example(ml84),
  "ml-8-5": example(ml85),
  "ml-8-6": example(ml86),
  "ml-9-1": example(ml91),
  "ml-9-2": example(ml92),
  "ml-9-3": example(ml93),
  "ml-9-4": example(ml94),
  "ml-9-5": example(ml95),
  "ml-10-1": example(ml101),
  "ml-10-2": example(ml102),
  "ml-10-3": example(ml103),
  "ml-10-4": example(ml104),
  "ml-10-5": example(ml105),
  "ml-11-1": example(ml111),
  "ml-11-2": example(ml112),
  "ml-11-3": example(ml113),
  "ml-11-4": example(ml114),
  "ml-11-5": example(ml115),
  "ml-11-6": example(ml116),
  "ml-12-1": example(ml121),
  "ml-12-2": example(ml122),
  "ml-12-3": example(ml123),
  "ml-12-4": example(ml124),
  "ml-12-5": example(ml125),
  "ml-13-1": example(ml131),
  "ml-13-2": example(ml132),
  "ml-13-3": example(ml133),
  "ml-13-4": example(ml134),
  "ml-13-5": example(ml135),
  "ml-kreslenie": example(kreslenie),
}
