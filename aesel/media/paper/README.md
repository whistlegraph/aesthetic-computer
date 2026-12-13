Portable /papers lane: archival LaTeX, explicit user byline, bibliography,
consulted-source log, numbered figures, embedded text-source ZIP, and hash-bound
visual QA. A compiling PDF is built-awaiting-qa, never automatically ready.

The source-bundle style and Aesthetic Eye validator are copied from the AC
papers stack. ac-paper.sty gives the AC look: Latin Modern text and YWFT
Processing titles from fonts/, copied beside each manuscript at build. No
private Platter materials, author identity, or local Paper MCP service are
required. A Tectonic or XeLaTeX on PATH is used when present; otherwise the
first build downloads pinned Tectonic (src/media/tectonic.mjs, SHA-256 checked)
into ~/.local/share/aesel/toolchains, and Tectonic fetches TeX packages on first
use. User manuscripts use the supported LaTeX subset; shell commands, external
inputs, arbitrary packages, and macro definitions are excluded.

Only manuscript.tex, references.bib, the two .sty files and an inventory are
embedded. sources.md and figure binaries are deliberately excluded from that
public attachment. Figures remain in the artifact for local reproducibility.
