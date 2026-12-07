# favicons

The mill's shared shelf of site marks, one 256 × 256 PNG per host, drawn by
`ac-paper-badges.sty` (`\site{host}`, `\sitemark{host}`, `\sitecard`, `\host`).

Fill it with `node papers/bin/favicons.mjs <host>` or `--network` for every
host in `system/public/network.json`. The tool fetches the mark the site
itself serves and never guesses one.

Placed by hand, because the site serves no mark of its own:

- `menuband.app` forwards to the Mac App Store; the file is the app's own icon.
- `bills.aesthetic.computer` and `pop.aesthetic.computer` serve none and carry
  the main site's mark.

## Bespoke badges (2026-12-07)

Seven hosts had weak marks: four shared one screenshot of the prompt, one was a
blank tile and two were busy screenshots. @jeffrey asked for bespoke badges,
made from each product's own art and served as each site's own favicon too.
The sources and provenance live in `gens/<host>/` (`v1.png`, `.illy.json`,
`refs/`); the shelf file is that image at 256 × 256.

- `aesthetic.computer`: the pals mark, thickened, white on the brand pink, so it does not read as `justanothersystem.org`, whose own mark is pink pals on white.
- `prompt.ac`: a prompt screen with a chevron and a pink cursor (gpt-image-2).
- `papers.aesthetic.computer`: a folded sheet printed with the pals (gpt-image-2).
- `jas.life`: a flat portrait drawn from the '27 cover (gpt-image-2).
- `oskiewar.com`: the game's own icon, `xbox/assets/oskiewar-icon-master.png`.
- `laklok.com`: a wall clock, for Lær Klokken (gpt-image-2).
- `notepat.com`: four keys with a note (gpt-image-2).

The generated ones share one style: flat shapes and dark outlines, after the
oskiewar icon, which was the style reference for each.
