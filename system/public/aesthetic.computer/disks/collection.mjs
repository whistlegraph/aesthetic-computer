// Collection, 26.12.26
// Browse ordered Platter collections of drawings, papers and articles.

export function meta() {
  return { title: "Collection", desc: "Browse Platter collections or open one by name, like collection markers." };
}

export function boot({ params, jump }) {
  const [name, ...extra] = params.filter(Boolean);
  const slug = !extra.length && /^[a-z0-9]+(?:-[a-z0-9]+)*$/i.test(name || "") ? name.toLowerCase() + "/" : "";
  jump("https://papers.aesthetic.computer/platter/collections/" + slug);
}
