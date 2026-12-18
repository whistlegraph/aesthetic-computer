// Bluesky, 26.12.18.05.56
// Connect or disconnect a Bluesky sign-in for your AC account.
export function boot({ jump }) {
  jump("https://aesthetic.computer/api/bluesky-login/manage");
}
