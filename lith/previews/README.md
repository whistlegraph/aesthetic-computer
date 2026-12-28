# Private previews

A staging site can offer a one-use email link for a shared team preview. No account or address list is required. The link is a bearer credential. Anyone who receives a forwarded copy can use it first.

The operator issues a link for one exact HTTPS host. Opening it shows a confirmation page. **Open preview** exchanges it for a seven-day browser session. A link expires unused after 24 hours. The link secret travels in the fragment and then a same-origin POST. GET and HEAD requests leave it alone. Avoid mail click tracking, URL shorteners and third-party scripts on the sign-in page.

## On the preview host

Use Node 24, systemd socket activation and Caddy. The gateway runs separately from Lith and has no outbound network access. Give each staging origin its own instance, owner socket and database. Keep all real hosts, environment, release roots and user information in the private deployment configuration.

For an instance named `demo`, install from this directory as a deployment administrator.

```sh
install -d -m 755 /opt/ac-previews/invites/demo
install -m 644 access.mjs bar.mjs controls.js gateway.mjs invite.mjs landing.mjs open.js serve.mjs /opt/ac-previews/invites/demo/
install -m 644 ac-invite@.socket ac-invite@.service /etc/systemd/system/
install -d -m 700 /etc/ac-previews/invites
```

Write `/etc/ac-previews/invites/demo.env` with mode 0600. The gateway checks the request host against the first name. The second name appears on screen.

```sh
PREVIEW_HOST=staging.example.org
PREVIEW_NAME=example.org
```

```sh
systemctl daemon-reload
systemctl enable --now ac-invite@demo.socket ac-invite@demo.service
```

Run the web listener on the group-readable systemd socket. The owner socket in `/run/ac-invite-demo/` is private. The service retains only hashed credentials, a random revocation ID, origin, destination and expiry in its private SQLite database. A restart preserves active links. The private CLI never sends mail.

## Caddy

Place the handlers below inside the exact HTTPS site. Apply private no-store, no-index, no-referrer and a same-origin CSP across the site, including errors. Exclude the entire origin from CDN caching and script injection. Keep TLS keys, the session database and scripts outside the release directory. Ensure no other file handler or origin serves the same private files.

```caddyfile
handle /_preview/* {
    reverse_proxy unix//run/ac-invite-demo.sock {
        header_up Host {host}
        header_up -Authorization
    }
}
handle {
    route {
        forward_auth unix//run/ac-invite-demo.sock {
            uri /check
            header_up Host {host}
            header_up -Authorization
        }
        root * /srv/private-previews/demo/current
        file_server
    }
}
```

For an existing password fallback, put two exclusive `handle` blocks inside the `route` before the file server. Match the `__Host-ac-preview` cookie for the first, which must still call `forward_auth`. Run the existing password check in the other. Always require one successful check. Validate the site before reloading Caddy.

## Review bar

In the staging build, call `addPreviewBar(output, ["index.html"], "example.org", { invites: true })` from `bar.mjs` before stamping the release. Pass every HTML entry point. Set the body's `--ac-preview-inset` to its horizontal padding for a full-width bar. The bar stays in normal document flow. Invite users get a sign-out button. Browsers may retain independent HTTP Basic credentials after signing out of an invitation.

## Operator commands

Run on the host as the operator. Capture issuance output directly into the private mail composer. Keep the full URL out of logs, repositories, diagnostics and chat. The example captures the JSON without printing it. A destination such as `/work/#audio` chooses the first page. Access covers the whole site.

```sh
cd /opt/ac-previews/invites/demo
invite=$(node invite.mjs demo staging.example.org issue /)
node invite.mjs demo staging.example.org status
```

On the operator’s machine, pipe the issue response into `node email.mjs staging.example.org example.org` to prepare the AC email draft fields. The output includes the one-use link and its actual expiry in Eastern time. Pass it privately to the mail composer with an explicitly chosen recipient. The helper leaves the recipient blank and never sends mail.

Use `node invite.mjs demo staging.example.org revoke "$id"` with an ID from `status` to revoke a pending invitation or its active session. One invite per browser lets the team share the same project without sharing a permanent password. A revoked session loses access on the next request. Already viewed or downloaded files stay with the reviewer.

Run `node --test access.test.mjs` for the isolated gateway and bar checks. Verify the actual reverse proxy with a disposable invitation, a fresh browser profile, a direct media request and a second profile that cannot reuse the link. Revoke the test pass afterward.
