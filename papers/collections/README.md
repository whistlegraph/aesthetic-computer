# Platter collections

A collection is an ordered list of drawings, papers or articles. Give each collection a file in this directory. The name of `markers.json` sets the AC address `collection markers`. The prompt `collection` opens the index.

```json
{
  "title": "Drawing and reading",
  "by": "@jeffrey",
  "groups": [
    {
      "title": "Look",
      "items": [
        { "drawing": 3061, "alt": "Lali with her eyes closed against a bright green ground." }
      ]
    },
    {
      "title": "Read",
      "items": [
        { "paper": "who-is-painting" },
        { "article": "https://example.org/essay", "title": "Essay", "by": "A. Writer" }
      ]
    }
  ]
}
```

Use permanent drawing IDs from [the drawing catalog](../../system/public/papers.aesthetic.computer/platter/jeffrey/drawings/manifest.json) and paper IDs from [Platter search](../../system/public/papers.aesthetic.computer/nmsearch/local.json). For drawings, include descriptive `alt` text, add a `by` credit for collaborators and use `video` for a public process recording. A collection may include a short `note`, a word from its title to `highlight`, and a `sack` code for an existing downloadable set. Group titles are optional.

Run from the repository root.

```sh
node papers/collections/build.mjs
node papers/collections/build.mjs --check
node --test papers/collections/build.test.mjs
```

Keep the JSON sources and [generated pages and index](../../system/public/papers.aesthetic.computer/platter/collections/) in the same change. The full Platter sync also builds collections. When retiring a collection, remove its generated directory along with its source.

The manifest records one-based positions across all groups. Its `membership` map gives each work’s collections, group numbers and positions. A work may appear in several lists. Git keeps previous orderings and edits. Scans stay in the drawing archive, articles stay with their publishers and the Sack holds any downloadable files.
