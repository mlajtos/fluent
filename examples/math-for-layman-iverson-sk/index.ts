// Kenneth E. Iverson's Math for the Layman, retold in Fluent and in Slovak: ?example=laik
// opens its contents, ?example=laik-1 the first chapter. Each is a Fluent file beside this one;
// the examples' side does not list them.

import obsah from "./0-obsah.fluent" with { type: "text" }
import laik0 from "./0-predhovor.fluent" with { type: "text" }
import laik1 from "./1-cisla.fluent" with { type: "text" }
import laik2 from "./2-pocitac-a-pokusy.fluent" with { type: "text" }
import laik3 from "./3-grafy.fluent" with { type: "text" }
import laik4 from "./4-polynomy.fluent" with { type: "text" }
import laik5 from "./5-mocninove-rady.fluent" with { type: "text" }
import laik6 from "./6-sklon-a-derivacia.fluent" with { type: "text" }
import laik7 from "./7-rast-a-utlm.fluent" with { type: "text" }
import laik8 from "./8-kmity.fluent" with { type: "text" }
import laik9 from "./9-inverzy-a-rovnice.fluent" with { type: "text" }
import laik10 from "./10-jazyk-a-gramatika.fluent" with { type: "text" }
import laik11 from "./11-dokazy.fluent" with { type: "text" }
import laik12 from "./12-anagramy-a-permutacie.fluent" with { type: "text" }
import laik13 from "./13-logika-a-mnoziny.fluent" with { type: "text" }
import laik14 from "./14-vlastnosti-funkcii.fluent" with { type: "text" }
import laik15 from "./15-linearne-funkcie-vektorov.fluent" with { type: "text" }
import laik16 from "./16-polynomy-a-ciselne-sustavy.fluent" with { type: "text" }
import laik17 from "./17-algoritmy.fluent" with { type: "text" }
import laik18 from "./18-antiderivacia-a-integral.fluent" with { type: "text" }
import laik19 from "./19-komplexne-cisla.fluent" with { type: "text" }
import laik20 from "./20-dalsie-temy.fluent" with { type: "text" }
import pomocky from "./pomocky.fluent" with { type: "text" }
import kniha from "./kniha.fluent" with { type: "text" }

// a gallery example opens with a line break, as a template literal does
const example = (source: string) => "\n" + source

export const LAIK = {
  "laik": example(obsah),
  "laik-0": example(laik0),
  "laik-1": example(laik1),
  "laik-2": example(laik2),
  "laik-3": example(laik3),
  "laik-4": example(laik4),
  "laik-5": example(laik5),
  "laik-6": example(laik6),
  "laik-7": example(laik7),
  "laik-8": example(laik8),
  "laik-9": example(laik9),
  "laik-10": example(laik10),
  "laik-11": example(laik11),
  "laik-12": example(laik12),
  "laik-13": example(laik13),
  "laik-14": example(laik14),
  "laik-15": example(laik15),
  "laik-16": example(laik16),
  "laik-17": example(laik17),
  "laik-18": example(laik18),
  "laik-19": example(laik19),
  "laik-20": example(laik20),
  "laik-pomocky": example(pomocky),
  "laik-kniha": example(kniha),
}
