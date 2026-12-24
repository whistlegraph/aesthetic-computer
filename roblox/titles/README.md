# Titles

rax is the studio. Each title takes one rax activity and makes it a standalone
Roblox game, published by [@whistlegraph](https://www.roblox.com/users/1366409382/profile).
The first is **Math Tramp**, from the counting trampoline in the bowl.

```sh
node roblox/titles/titles.mjs lane math trampoline     # who holds a search phrase now
node roblox/titles/titles.mjs build math-tramp         # bake from rax, review, test, write the place
node roblox/titles/titles.mjs publish math-tramp       # a dry run; --live uploads
node roblox/titles/titles.mjs list math-tramp          # send the name and description
node roblox/titles/titles.mjs pulse math-tramp         # players, visits, favourites
node --test roblox/titles/titles.test.mjs
```

It needs Rojo and Luau (`brew install rojo luau`).

## A title

| File | What it is |
| --- | --- |
| `title.json` | Listing, keywords, Roblox ids, prices |
| `export.mjs` | What it takes from rax, baked to `src/shared/Baked.luau` |
| `src/shared/Round.luau` | The rules, with no Roblox objects, so plain `luau` can test them |
| `src/server`, `src/client` | The world, saving, controls and camera |
| `kit/` | Saving and sales, shared by every title |

Baking imports rax's own modules, so a change to the bowl's equations reaches
Roblox at the next build. Physics and drawing are rewritten in Luau. Roblox
runs neither JavaScript nor our renderer.

## Math Tramp

An equation appears as you leave the mat. Three pads below hold answers. Steer
to the right one and you go higher, with longer to think and a harder question.
A miss ends the streak and explains the equation in the bowl announcer's words.
The first bounce starts the game: no lobby and no menu.

539 questions in five tiers open at streaks 0, 2, 6, 12 and 20. The first
questions offer two answers, then the third pad lights. rax's 0.3-second
cloth press covers the wait for the server, which alone knows the right pad.

## Math Jump

A stair of 60 steps winds up a tower. Each step asks a question and has two
platforms. The wrong one drops you to your checkpoint, five jumps back at most.
Everyone climbs the same tower, and the questions change every eight minutes.
It uses the same question bank with Roblox's own jump, so it carries less
engine risk than Math Tramp.

## What the field does

Read from Roblox's public pages on 24 December 2026. Players are at one moment.

| Game | Players | Visits | Liked | How it plays | What it sells |
| --- | --- | --- | --- | --- | --- |
| IQ Test | 3,213 | 349M | 92% | Riddles, floor by floor | Pets, trail, VIP |
| Math Admin Troll Tower | 3,393 | 1.6M in 9 days | 54% | Two doors, plus pranks | Admin from 1 Robux |
| Math Tower Race | 1,387 | 418M | 88% | Fast answers build your tower | No passes |
| Math Glass Bridge 📚 | 561 | 9.5M | 50% | Two panes, one holds | Calculator 9, coils |
| Math Murder | 481 | 144M | 92% | Answer or die, 8 players | No passes |
| Ragdoll Trampoline Park | 2,611 | 24M in 5 weeks | 78% | Flips, no goal needed | Gadgets, outfits |

| They do | rax does | So the titles |
| --- | --- | --- |
| Picture one easy sum and two huge answers | Opens on a wide world of many things | Open on one sum of 10 or less and two answers |
| Need one idea to play | Needs a guide to its controls | Use movement only |
| Put everyone in the same trouble | Lets people wander apart | Math Jump is one shared tower; Tramp's courts face each other |
| End in a number to beat | Counts, but asks nothing | Keep a streak, a stage and wins on the board |
| Rarely explain a wrong answer | Explains every number it shows | Keep rax's explanations: the clearest difference we have |
| Sell admin and pranks | Sells prints | Skip those. They sit beside the lowest ratings here |

The two best-liked math games sell no passes. The loud sellers rate 50–54%.

What rax can take back: ask before showing. The bowl prints `4 = 2²` beside
your count. It could show `2² = ?` on the way up and the answer on landing.

## rax ↔ Roblox

| Direction | What crosses | How |
| --- | --- | --- |
| rax → Roblox | Code and content | `export.mjs` at build time |
| rax → Roblox | People | A stone by the mat opens the title's Share Link |
| Roblox → rax | Numbers | `pulse`; later, the best streak shown on the bowl |
| Roblox → rax | People | **Not from inside the game** |

Roblox's [Community Standards](https://about.roblox.com/community-standards)
prohibit directing players off Roblox and promoting outside products in a game.
`check` refuses a build with a web address in the listing or code. The way back
to rax is the Whistlegraph name, on our own channels. No player's name or id
leaves Roblox.

## The follower graph

Followers cannot be imported. They cross through a Share Link, one per channel,
so Creator Analytics shows which one works. They matter for two reasons:

1. **The gate to under-16s.** A new game reaches only age-checked players 16 and
   over until 100 highly engaged ones play within 60 days
   ([rules](https://create.roblox.com/docs/production/publishing/kids-and-select)).
   An older audience that already knows us can open that gate.
2. **Audience Expansion.** Roblox pays 35% of the first $100 a new or returning
   user spends in 60 days, if our link brought them, they play 10 minutes that
   day and the game holds 100 daily players for 60 days
   ([rules](https://create.roblox.com/docs/creator-rewards)).

Followers on Roblox today: 36, and 57 in *whistlegraph's pals*. On Instagram, 42
link clicks came from 6,690 profile views in eight days (October 2026), so a
bio link alone is weak. The game has to be the subject of the video.

## Money

| Source | Price or rate | Rule |
| --- | --- | --- |
| Streak Saver | 15 Robux | Kept until a miss uses it. No countdown |
| Rainbow Trail, Gold Mat | 49, 99 Robux | Looks only |
| Daily Engagement | 5 Robux per active spender per day | 10 minutes, among their first three games that day |
| Rewarded video | Later | About 2,000 monthly visitors first |

We keep 70% of a sale. At $0.0038 a Robux, a saver earns about 4 cents, so this
is a volume business. Cashing out takes 30,000 earned Robux. No random boxes.

## Search

Search brings the first players. Home recommendations bring the volume, ranked
by play-through, first-session bounce, return days and playtime
([discovery](https://create.roblox.com/docs/discovery)). So:

- Put the searched words in the name. On 24 December 2026 no top result for
  "math trampoline" was both: math games and trampoline games filled it.
- List it as **Math Trampoline**. "Tramp" is also an insult, which is a poor
  risk in a children's catalogue, and fewer people search it.
- Give every title its own mechanic. Roblox reduces the reach of look-alikes,
  so this folder is not for reskins.

## Next titles

Run `lane` first. Others already in rax: the alphabet bowl (letters and
animals), the obby, Flying Heads. Start another when one of these holds players.

## Not proven yet

Both titles have run in Studio on a Mac (2026-12-24), played by a script. Math
Jump: all 60 steps, a wrong answer back to the checkpoint, the win. Math
Trampoline: idle counting, a run of 10, a miss, a new run, 60 frames a second.
Seen on a simulated iPhone, but the stick was not tried. Not tried: a real
phone, two or more players, lag, saving and purchases on a published place.

## The mat

`Cloth.luau` is rax's sprung mat with finer nodes. The rider's client moves the
body: down with the cloth, up, and away, in rax's 18 ticks. The server still
judges the landing. A bounce on the net with no run on is counted, never wrong,
with rax's two ways to make the number beside it (`Baked.counts`).

## Asked for next

- **Counting Trampoline**, its own title from the same mat and `Baked.counts`.
- **An announcer.** rax's lines are `trick-calls.mjs`. Roblox needs the sound
  uploaded: one long clip of many lines, played by position. Prutti has to agree
  to the voice being in a paid Roblox game first.
- **AC assets.** `roblox/bridge/import.mjs` uploads approved AC pictures; it
  needs a working key, and sound and meshes added.
