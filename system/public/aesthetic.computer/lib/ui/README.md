# AC UI

High-level interface documents with platform renderers. No Paint is the first
consumer: `nopaint.art/ai/` in the browser and the Swift No Paint app.

`Sources/ACUI/Resources/nopaint.json` is the single source for the component
inventory, decision actions, enablement keys, shortcuts, menu actions, layout
measurements, light/dark palette, change sizes and brush sizes. `web.mjs`
renders DOM controls. The `ACUI` Swift package decodes that same document and
provides a SwiftUI decision bar and layout measurements. Swift keeps native
canvas rendering, menus, input and accessibility; DOM keeps browser controls.

The state owner supplies `canNo`, `canPaint`, `canChange`, `canDone`, and other
capabilities. Rendering cannot submit inference or publish work. Model catalogs,
server prices and account balances remain runtime data, never constants in the
interface document. Native model/status views and the web model dialog retain
their platform implementations; sharing the document does not imply that every
view implementation is shared.

`Sources/ACUI/Resources/brands.json` maps model makers and routing services to
bundled logos, names and source URLs. The browser's `brandLogo(id)` uses these
local assets; the same inventory is included in the native resource bundle.

The package resource bundle must accompany an installed native executable.
No Paint's `native/build.zsh` copies `ACUI_ACUI.bundle` into app resources.

Browser validation: `node tests/browser/nopaint-ai-web.test.mjs` from the repo
root. It uses one isolated Chrome instance, mocked authentication/provider/
publication endpoints, and saves desktop, phone and dark-mode screenshots.
No paid inference or public test paintings are created.

## AC pixel pieces

Sack uses `dom.html` for a transparent semantic document. The piece computes
its layout in AC pixels and draws its text, buttons, focus ring and slider in
`paint`. `dom.placeControls({ revision, height, boxes })` places the native
elements at those coordinates. Each box carries its semantic node's key and
document-relative `x, y, w, h`. The browser adapter rejects stale revisions,
preserves node identity and reports focus and scroll to the piece. Native
controls keep their ordinary click, key, upload and screen-reader behavior.

See `disks/sack.mjs` for the piece and `sack/ui.mjs` for its browser adapter.
