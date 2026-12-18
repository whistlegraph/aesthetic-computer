# Continue with Bluesky

AC and rax.ac use the same Auth0 browser application. Its `bluesky`
[custom social connection](https://auth0.com/docs/authenticate/identity-providers/social-identity-providers/oauth2)
sends people to `https://aesthetic.computer/api/bluesky-login/authorize`.
They can enter a full handle or let Bluesky choose the account.

Lith requests only `atproto` through [AT Protocol OAuth](https://atproto.com/specs/oauth).
It verifies the issuer and DID, checks the handle in both directions and reads
the display name and avatar from the public AppView. A missing public profile
is OK. The client revokes the grant when possible and discards its session.
It never requests an app password, posting rights, contacts or email.
Discovery supports Bluesky hosting, including custom handle domains, and
`at.aesthetic.computer`. Other identity servers are outside the allowlist.

## Account rules

- One DID maps to one AC subject in `bluesky-logins`. Unique indexes protect
  both fields. Sign-in refreshes the profile without changing ownership.
  AC's publishing repository in `users.atproto` stays separate.
- **Create an AC account** gives Auth0 a random provider identifier. The
  [handle form](../auth0-forms/README.md) suggests the first handle label
  if available. The final claim still goes through `/handle`. A Bluesky-only
  account relies on Bluesky for recovery. Features requiring a verified
  email stay email-gated.
- **I have an AC account** requires a fresh verified AC sign-in with a handle.
  Check both names before confirming. [Auth0 linking](https://auth0.com/docs/manage-users/user-accounts/user-account-linking/link-user-accounts)
  runs during the Bluesky login. The Action must verify the binding and select
  the original subject before issuing a session. Keep Bluesky out of
  `link-email-identity`.
- Enter `bluesky` at the AC prompt to connect or disconnect a secondary
  sign-in. Use the original AC login for that step. Disconnecting blocks
  new Bluesky sign-ins for this binding. An interrupted unlink can be retried
  through the same page. AC account deletion purges the mapping and pending
  account transactions.
- Browser transactions expire after ten minutes. Identity proofs expire after
  five minutes. Codes and profile tokens expire after one minute. The
  `bluesky-login-state` collection holds encrypted, single-use state and has
  a TTL index. Caddy skips the login routes and signed handle requests in its
  access log.

## Release

Use Node and pnpm from `system/package.json`. Start with the [Auth0 CLI](https://auth0.com/docs/get-started/auth0-cli)
signed in to `aesthetic.us.auth0.com`. The operator needs access to the shared
app, connections, Actions, Forms and Flows. Lith's existing Management API
client needs `read:users` and `update:users` for linking and unlinking.

1. Run `node system/backend/bluesky/install.mjs --check` for a read-only
   connection and callback check. Verify that the tenant supports the custom
   strategy and [upstream PKCE](https://support.auth0.com/center/s/article/How-to-enable-PKCE-for-Custom-Social-Connections).
2. Run `node system/backend/bluesky/install.mjs --prepare-key` once. This adds
   a P-256 PKCS#8 key to the private Lith environment if absent. Keep
   `AC_BLUESKY_PRIVATE_KEY` stable across workers. The connection and Action
   use distinct secrets derived from `AUTH0_M2M_SECRET`. Reinstall both when
   rotating that secret.
3. Deploy the code and Caddy configuration with `AC_BLUESKY_LOGIN=preview`.
   Preview serves the endpoints with the optional in-page button hidden.
   Verify the public client metadata and JWKS at
   `/api/bluesky-login/client-metadata.json` and `/api/bluesky-login/jwks.json`.
4. Run the following commands from the repository root. Review any existing
   `--only` rollout. Use `--keep-rollout` on the existing handle Action to
   retain that setting. On a first install omit that flag. The configuration
   step preserves existing callback URLs and creates a new connection disabled.
   Enablement checks the deployed Action and public metadata, then adds the
   connection to the shared browser app.

   ```sh
   node system/backend/auth0-forms/install.mjs --bind --keep-rollout
   node system/backend/bluesky/install.mjs --configure
   node system/backend/bluesky/install.mjs --enable
   ```

5. Verify a real test account on both sites. Check the suggested name,
   cancellation, return to the Rax bowl, repeat login, linking and disconnect.
   Confirm the Auth0 subject survives linking and that no second handle
   appears. Then set `AC_BLUESKY_LOGIN=1` to show the in-page option too.

To roll back, hide the in-page option with `preview` and run
`node system/backend/bluesky/install.mjs --disable`. Keep the binding Action
in place for outstanding sessions. Removing the flag stops the service.
Disabling the connection locks Bluesky-only users out of new logins.
Preserve their bindings and the signing key.

## Local checks

```sh
node --experimental-vm-modules --test system/tests/bluesky-*.test.mjs \
  system/tests/signup*.test.mjs system/tests/handle-hold.test.mjs \
  system/tests/account-deletion.test.mjs
```

The phone tests need Chromium, Playwright and OpenSSL. Remote providers are
simulated. Set `AC_BLUESKY_TEST_PORT` to a disposable local MongoDB port to
exercise MongoDB and the service entry point. Each test creates and drops its
own random fixture database.
