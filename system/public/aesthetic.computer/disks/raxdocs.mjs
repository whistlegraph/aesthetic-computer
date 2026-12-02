// raxdocs, 26.12.02
// Explore the Rax map, its contents, and metre addresses.

export function boot({ net }) {
  net.web("/raxdocs.html");
}

export function meta() {
  return { title: "raxdocs", desc: "Maps and metre addresses for Random Access XYZ." };
}
