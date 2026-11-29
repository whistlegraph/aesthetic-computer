# KidLisp reference forms

Ten recognisable subjects, each drawn, rendered on production, looked at and revised. `sheet.png` shows all ten.

Every piece opens with the same three helpers, a 100-unit grid centred on the screen that follows any resize:

```lisp
(later u k (* (min w h) k 0.01))  ; length: 1 unit = 1% of the short side
(later x k (+ w/2 (u k)))         ; x from centre, -50..50
(later y k (+ h/2 (u k)))         ; y from centre, -50..50
```

| piece | chars | what moves |
|---|---|---|
| `cat.lisp` | 950 | tail tip sways |
| `dog.lisp` | 887 | tail wags, tongue pants |
| `bird.lisp` | 757 | both wings beat, cloud drifts past |
| `fish.lisp` | 817 | tail and side fin flick, bubbles rise |
| `horse.lisp` | 862 | four jointed legs trot in two phases, tail sways |
| `frog.lisp` | 818 | throat swells, fly circles overhead |
| `butterfly.lisp` | 657 | wings open and close |
| `tree.lisp` | 764 | crown and apples sway, a leaf falls |
| `flower.lisp` | 695 | stem and head sway |
| `face.lisp` | 928 | eyes blink and glance side to side |

## Render recipe

Inline source runs from the URL: space → `_`, newline → `§`, `%` → `¤`, `;` → `¨`, `#` → `%23` (`encodeKidlispForUrl` in `lib/kidlisp-url.mjs`).

```
https://aesthetic.computer/<encoded source>?nogap=true&nolabel=true&nocache=true&density=2
```

- `nocache` is required. Without it the page POSTs the source to `/api/store-kidlisp` and mints a `$code`.
- `nolabel` hides the source HUD and QR; `density=2` gives a 256 px canvas in a 512 px viewport.

```js
import { chromium } from "playwright"; // from the repo's node_modules
const enc = (s) => s.trim().replace(/ /g, "_").replace(/\n/g, "§").replace(/%/g, "¤").replace(/;/g, "¨").replace(/#/g, "%23");
const browser = await chromium.launch({ channel: "chrome", headless: true, args: ["--mute-audio"] });
try {
  const page = await browser.newPage({ viewport: { width: 512, height: 512 } });
  // guard: abort any non-GET to store-kidlisp
  await page.route(/\/api\/store-kidlisp/, (r) => (r.request().method() === "GET" ? r.continue() : r.abort()));
  await page.goto(`https://aesthetic.computer/${enc(source)}?nogap=true&nolabel=true&nocache=true&density=2`);
  await page.waitForTimeout(9000);          // boot; 6 s is usually enough, a black frame means wait longer
  await page.screenshot({ path: "a.png" });
  await page.waitForTimeout(700);           // second frame to see motion
  await page.screenshot({ path: "b.png" });
} finally { await browser.close(); }
```

Ten pages load in parallel in one browser. "Session connection error" in the console is unrelated to the drawing.

## Built-ins that differ from the docs

- `f` is a built-in alias for `frame` and wins over `(later f ...)`: a helper named `f` returns the frame count.
- `later` takes several parameters and several body expressions, and its result is usable as a value: the helpers above depend on it. `def` binds once and does not follow a resize.
- `mark` leaves one-pixel background seams across a stroke where it runs vertically. Keep marks off the vertical (see the flower's petals, offset 15°) or use `line` with a thickness for upright parts (the flower's stem, the horse's legs). The cat's tail still shows two.
- `line` at a thickness of 2.5 px drew as a dotted one-pixel line (5 px drew solid). Use a two-point `mark` for thin strokes (the cat's whiskers).
- Infix covers one operator inside one token (`i*22`, `frame*0.1`, `w*1.4`); anything with a paren goes prefix.
- `oval`, `mark` and thick `line` are in the evaluator and not in `kidlisp/README.md`'s function list beyond the one `mark` note.
