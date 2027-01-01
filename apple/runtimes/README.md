# AC Mac runtimes

The Developer ID build can host the current public AC address in another engine.
Open **Runtime** and choose an engine under **Reload Current Piece**.
The AC menu-bar item can change
engines again or return to the original WebKit window. Each change starts a
fresh page. Sign-in, native AC features and a running Rax ride stay in their
original window. Query parameters and fragments are never forwarded.

| Choice | Host |
| --- | --- |
| WebKit | AC's existing WKWebView |
| WebKit Nightly | Separate ACWebKit host linked to developer-supplied frameworks |
| Chromium | An NSView in ACChromium, compiled against CEF |
| Gecko | AC's XUL shell, using the signed installed Firefox engine |
| Gecko Nightly | The same shell with Firefox Nightly |
| Chrome and Canary | Google's exact installed build in app mode, with an AC-only profile |

Only the WebKit window has the AC native bridge. The Developer ID helper
accepts only public AC pages and the random local URL of a comparison.
The other runtimes use profiles under
`~/Library/Application Support/Aesthetic Computer/Runtimes`. Testing
and interactive profiles are separate. The helper does not use an existing
personal browser session.

## Compare Rax Runtimes

Choose the installed engines under **Runtime → Compare Rax Runtimes**.
Each renders the local Origin scene for six seconds of warm-up and a
40-second wave. The canvas is 1408 × 881 at density 1. The renderer holds
geometry tier 3, picture tier 4, a 0.60 internal world scale and one view.
The HUD is on. There is no account, room traffic, voice or local prediction.

A window that loses focus restarts the full sample. **Small windows** allows
visible background rendering, fits the same canvas in the window and flags
samples taken without continuous focus. Reported FPS counts submissions.
A callback with no submission counts as skipped. Late intervals exceed
25 ms and include stalls of at least 50 ms. Copy Results includes work and
frame interval percentiles and separate approach, impact and pool metrics.

The Energy Saver option requests the disabled preference only when creating
the dedicated `-60-test` profiles. It leaves macOS, ordinary browser profiles
and regular AC profiles unchanged. It cannot guarantee 60 FPS.

## Developer build

Install the Node dependency with `npm ci --prefix apple/benchmarks/bowl` or
use the existing system esbuild installation. Build the AestheticComputerMac
scheme with a Developer ID certificate, `AC_RUNTIME_LAB=1` and
`AC_REQUIRE_BOWL_BENCH=1`. Use `AC_CEF_DIR` to point at the matching architecture's
extracted [minimal CEF distribution](https://cef-builds.spotifycdn.com/index.html).
The AC Chromium host uses CEF API 15800. Package only an independently
verified distribution. CEF's license and credits travel with the helper.
No browser binaries are downloaded by the build. Mac App Store builds omit
the launcher and the comparison resources.

For a separate WebKit build, set `AC_WEBKIT_DIR` to a prepared, relocatable
frameworks directory. It must contain the matching WebKit and JavaScriptCore
frameworks, their dependencies and WebKit services, already signed for use
by this app. A [WebKit source build](https://webkit.org/building-webkit/)
can supply these products. A raw CI archive may have system install names
or development signatures and need packaging first. The script changes
only the load commands of AC's own host. If either framework resolves to
system WebKit or JavaScriptCore, the host exits before loading the page.
Installing Safari Technology Preview alone does not provide this runtime.

A repeatable run uses the same controller as the menu and writes one JSON
object per runtime to standard output.

```sh
open -n -W --stdout "$PWD/bowl.jsonl" "$app" --args \
  --ac-bowl-benchmark webkit,chromium,firefox,chrome --ac-bowl-small --ac-test-60hz
```

Omit `--ac-bowl-small` for focused samples and `--ac-test-60hz` for default
Chromium power behavior. Additional channel identifiers include `webkitBuild`,
`nightly` and `canary`.
