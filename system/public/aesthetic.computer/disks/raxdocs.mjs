// raxdocs, 26.12.02
// Player manual, scheme archive and live map.

export function boot({ net }) {
  net.web("/raxdocs.html");
}

export function meta() {
  return { title: "raxdocs", desc: "Player manual, controls, builds and scheme archive for Random Access XYZ." };
}
