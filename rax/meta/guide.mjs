// The manual and control diagrams are rendered on the server. Their links
// work at /rax/ too, with one public address for each guide on rax.ac.
export function guideHead(path, title, description) {
  const url = 'https://rax.ac/' + path;
  return `<!doctype html>
<html lang="en">
<meta charset="utf-8">
<meta name="viewport" content="width=device-width,initial-scale=1">
<title>${title}</title>
<meta name="description" content="${description}">
<link rel="canonical" href="${url}">
<link rel="icon" type="image/png" sizes="96x96" href="./favicon.png">
<link rel="apple-touch-icon" sizes="180x180" href="./apple-touch-icon.png">
<link rel="stylesheet" href="./manual.css">
<meta property="og:type" content="website">
<meta property="og:site_name" content="Rax">
<meta property="og:url" content="${url}">
<meta property="og:title" content="${title}">
<meta property="og:description" content="${description}">
<meta property="og:image" content="https://assets.aesthetic.computer/rax/og/rax-og-20261206.png">
<meta property="og:image:alt" content="Rax · Random Access XYZ">
<meta name="twitter:card" content="summary_large_image">`;
}
