# Aesel in a browser

The illustrated guide lives at `aesel.app`. The former Try screen is retired. Its public URLs redirect to the guide.

## Dash

`aesel.app/dash/` shows what Aesel keeps for a signed-in account. It lists
uploaded conversations, the artifacts recorded in them, braincells, drafts in
this browser and published pieces. People can read or delete each conversation
there, or all of them. It is plain static files in `system/public/aesel/dash/`,
so a normal lith deploy ships it with no build step. It reads
`easel-transcripts?scope=mine` (with `view=summary` for counts and
artifacts), `easel-credits` and the public `media-collection`. Sign-in uses the
same Auth0 client and needs `https://aesel.app/dash/` (and
`http://localhost:8771/dash/` for local use) in its callback and logout URLs. All sign-ins and browser drafts use the original apex origin.

The dash also reads the latest seven-day harness report from
`/api/aesel-harness-metrics` after sign-in. Each account can see its own
snapshot. It contains counts, reported prices, durations and fixed tool
categories. The window end is the collection time, including when a seat
has stopped reporting.

On an opted-in seat, `aesel/scripts/live-dash-metrics.mjs` watches transcript
changes and sends the latest measurements directly to the signed-in dash.
The visible page checks every four seconds. The table shows up to 100 recent
threads by their generated Prox names. An open turn has no recorded finish.
Token and cost figures advance when the engine records usage. The publisher
filters to the linked handle and skips private threads.

The publisher requires the local detailed-metrics flag and a private
`~/.config/aesel/dash-owner.sha256` containing the SHA-256 hex digest of the
intended Auth0 subject. The API checks that binding against the bearer token.
The `aesel-metrics` systemd user timer on the scheduler archives the signed-in
dash hourly with `archive-metrics.mjs --hosted`. This uses the scheduler’s
own sign-in and needs no incoming connection to the seat.

## Windows desktop bundle

The Windows app packages the web client with WebView2 and maps its files to a local virtual host. Its internal `/try/` path belongs to that bundle. To run the browser tests against it locally:

```sh
npm ci --prefix aesel/web
node aesel/web/build.mjs
node aesel/web/serve.mjs --desktop-preview
```

Validation:

```sh
node --test aesel/web/storage.test.mjs aesel/test/phone-session.test.mjs aesel/test/phone-credits.test.mjs
node aesel/web/browser.test.mjs
```

The browser test needs the local server and installed Chrome. It uses the real
bundle and agent loop with mocked authentication, inference and uploads. It
checks saved conversations, two tool rounds, publication and preview wiring,
account isolation, escaping, logout and mobile layout. It does not prove live
Auth0, live inference or rendering on older browsers. Browser build targets:
Chrome 90, Firefox 91 and Safari 15.6; actual oldest-device support still needs
device testing, including the AC runtime inside the preview.

Only pieces are supported initially. Native preview capture, local files, other
media and vendor CLI subscriptions remain desktop capabilities.
