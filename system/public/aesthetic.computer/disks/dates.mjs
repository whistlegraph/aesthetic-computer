// Dates, 2026.12.07
// Book a time with @jeffrey. `dates` lists the kinds of meeting and `dates hi`
// opens one. The booking itself is a plain page (system/public/dates/) that
// lith serves at /dates and /dates~hi: a form wants a real keyboard, autofill
// and a link preview more than it wants the canvas. This piece carries the
// prompt there.

export function meta({ params }) {
  return {
    title: params[0] ? `dates ${params[0]} · aesthetic.computer` : "dates · aesthetic.computer",
    desc: "Book a time with @jeffrey.",
  };
}

export function boot({ params, jump }) {
  const type = /^[a-z0-9-]{1,24}$/.test(params[0] || "") ? params[0] : "";
  jump(type ? `/dates~${type}` : "/dates");
}

export function paint({ wipe }) {
  wipe(247, 241, 232);
  return false;
}
