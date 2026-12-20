# AC Auth0 sign-in

Live source for the `aesthetic` tenant at `hi.aesthetic.computer`.

The AC browser client's `login-id` screen shows public subscriber and AC handle
totals below Create account. If either lookup fails, the totals stay hidden.
The Create account row moves below the social providers when the expected
widget structure is present. The password screen omits the row and the public
handle request. Log In submits the password. Email me a code instead uses a
separate form, so it works even when the password field is empty.

The shared device-flow prompt pairs TVs and computers. Its code screens
frame the logo as a TV. The successful event alone gets a Pals TV in
place of the checkmark. Pairing keeps the application name, code, warning
and Cancel action. Denials keep Auth0’s original error notice.

On the two code screens the code is set in GNU Unifont at 32px, the letters a
Rax screen draws its sign-in code in, so the phone and the screen can be
compared shape for shape. The face is the printable ASCII of Unifont, embedded
in `card.css` as `AC Unifont Code` (`--ac-screen-code-font`). Rebuild it with
`uv run rax/bin/unifont-webfont.py`, then run `build.mjs`.

Code entry shows eight slots with a fixed dash (`ac-device-code` in
`template.html`, `.ac-code-slots` in `login.css`). Auth0's own field stays
underneath for editing and validation. The slots were live before they were in
this directory: on 2026-12-19 the script and its styles were copied back from
the served page. Compare `auth0 api get branding/templates/universal-login`
with `template.html` before the next template publish.

Both `login-id` and `login-password` use their English text blocks for Log In.
The email-code label lives in the `login-password` form footer partial.
A template-only update leaves those labels unchanged. The post-handle card also requires
the AC client and the [ask-handle Action](../auth0-forms/ask-handle.js).
The Action marks the ID token only when the hosted form finishes. AC verifies
support again after checkout before showing the color editor.

On a hosted return, AC keeps the sign-in backdrop over the first piece frames
while it checks the account. Verified returning accounts see “Welcome back”
above the ghost on the right. The left pal wears the handle colors. Enter is
the default. Hover or focus the handle for a hint, then tap or press it to
edit colors as a subscriber or see the optional subscription.
The left pal uses the game's face and handle-specific hair on both cards.
Its eyes follow the pointer across the card and backdrop.
Without saved colors, the pal and handle ease between sample colors every
three seconds. Editing or starting checkout keeps the colors on screen.
Reduced motion keeps both pals and the palette still. New accounts see
“Welcome!” and can enter for free or subscribe for $8 per month.
Restored sessions skip this step. The signup and welcome cards run on AC after the Auth0 callback.
Custom amounts and existing subscriptions continue to work.
Run `node --test system/tests/signup{,-handle,-browser}.test.mjs` for the flow.

`login.css` styles the Auth0 widget. It shares card colors, sizing, and backdrop variables with Braincells through `system/public/auth0/card.css`. `template.html` embeds it, so login never depends on a development server. `settings.json` records the theme, text, identifier-first profile and password/email-code switch forms. `before-2026-10-15.json` contains the previous settings for rollback; no custom page template or switch forms existed before this release.

`fit.js` fits the rendered card to the window, using the same uniform scaling
approach as Aesel's `SignInPanelLayout`. It observes content size so validation
messages and a growing challenge remain inside the frame, without replacing
inputs or touching challenge contents. Explicit browser zoom restores ordinary
scrolling. Without JavaScript the original responsive layout remains available.
Run `node system/backend/auth0-branding/build.mjs` to inline CSS and JavaScript;
publishing also rebuilds automatically. Check fitting with
`node system/backend/auth0-branding/test-fit.mjs`, then inspect a fresh hosted
transaction with the draft applied before publishing only `--only template`.

The card is centred by CSS alone (a flex item with auto margins), so it stays
centred when `fit.js` is off; the script only supplies the scale. The pane
follows `prefers-color-scheme`, with the colours in `login.css` so Braincells
keeps the light `card.css` base. Published 2026-12-12 as a style-only swap into
the live template. On 2026-12-19 the whole template was published: the live
source was read first and differed from this directory only by the code face.

Rax device pairing uses the application metadata `rax_pair=device`. The shared
browser client selects the same styling with the literal `ext-rax=pair`.
The hosted page shows the colored raX.ac mark. The drone name stays on the
phone’s confirmation screen. Auth0 receives no pairing secret and performs no approval.

For a live preview, open a fresh sign-in through AC (so Auth0 owns the transaction), find that exact tab with `puppet list`, then run:

```sh
node system/backend/auth0-branding/watch.mjs --machine neo --target <page-id>
```

Editing `login.css` updates only that Auth0 tab and rebuilds `template.html`. Reloading discards unsaved previews. The watcher rejects other origins, including Stripe and the admin dashboard. `--once` applies one preview; `--puppet <path>` selects a local Puppet CLI checkout.

Publishing uses Auth0's Management API, or the same-origin `/api/` proxy in an authenticated dashboard. The production backend credential is deliberately limited to user records and cannot publish branding. Never export dashboard credentials into this repo.

`node system/backend/auth0-branding/publish.mjs` pushes everything here through the Auth0 CLI after `auth0 login` (`--only template,text` narrows it; `--dry-run` lists the calls). It replaces each prompt's whole English text block, so keep every key in `settings.json`. The pink dot in the title comes from a small script in `template.html` that wraps the `.` of the `login-id` title after Auth0 renders it; without JavaScript the title is plain text.

By hand: apply the template with `PUT branding/templates/universal-login` and JSON `{ "template": "<template.html contents>" }`. Apply the theme with `PATCH branding/themes/<themeId>` (omit `themeId` from the body). Patch `prompts` with the profile; put each entry in `text` at `prompts/<name>/custom-text/en`, and each entry in `partials` at `prompts/<name>/partials`. Read the saved values back and inspect fresh desktop and phone transactions. Keep the Auth0 widget, validation, focus states and all authentication controls intact.

The No Paint callback `https://aesthetic.computer/nopaint.art/ai/signin.html` was appended to the existing AC application's callback list. Existing callbacks are preserved. No Paint uses the Auth0 SDK's state/PKCE verification, retains the scanned pairing in session storage, and only connects the painting after authentication. Payment returns retain their checkout ID through reauthentication.

Verified with real hosted identifier/password screens without sending a code, and isolated browser fixtures for callback success, invalid state, account creation, QR pairing, checkout reauthentication and wallet reconciliation. Delivery of a real email code and a physical Apple Pay purchase require a separate user test.

Sources: [page templates](https://auth0.com/docs/customize/login-pages/universal-login/customize-templates), [email/password switching](https://auth0.com/docs/customize/login-pages/universal-login/customize-signup-and-login-prompts/connection-switching).
