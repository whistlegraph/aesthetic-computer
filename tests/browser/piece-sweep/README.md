# piece sweep

Loads the pieces people go to, in the browsers they use, against production.
`list` shows a tick beside each piece that passed in every browser.

A pass is a finished boot that drew something and stayed on the piece. It is
not a tested feature: nothing is tapped, typed or signed in.

## Run

On a machine with Docker (not @jeffrey's Mac: see the headless Chrome rule).

1. Copy this directory to the machine.
2. Run `bash run.sh "prompt,laklok,list"`. Give the piece names in one comma list.
3. Wait for `DONE`. The results are in `out/results.json` and `out/shots/`.
4. Run `node summarize.mjs out/results.json > tested-pieces.json`.
5. Put that file at `system/public/aesthetic.computer/tested-pieces.json` and commit it.

Every load sets `window.acAutomation`, so it stays out of the audience counts.

## Which pieces

Take them from `piece_landings` (analytics MCP) and from the `piece_opened`
rows of `account-activity`: the pieces accounts opened in the last two weeks.

## Browsers

Chrome desktop, an Android phone (Chromium), iPhone Safari and desktop Safari
(WebKit), Firefox desktop. `PROFILES=android-phone,iphone-safari` runs a subset.
