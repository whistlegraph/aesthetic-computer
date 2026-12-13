# AC Auth0 sign-in

Live source for the `aesthetic` tenant at `hi.aesthetic.computer`.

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
the live template: the Rax drone badge block below was not live then and was
left unpublished, so a full `publish.mjs --only template` will ship it too.

Rax device pairing uses the application metadata `rax_pair=device`. The shared
browser client selects the same styling with the literal `ext-rax=pair`.
Browser pairing also passes the socket’s public drone name as `ext-rax-drone`. The hosted badge uses the room’s drone sprite and font_1, embedded at build time. The template receives no Rax
pairing secret and performs no approval.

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
