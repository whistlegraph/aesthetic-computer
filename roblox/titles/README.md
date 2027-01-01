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
node roblox/titles/titles.mjs create rax               # a dry run; --live makes a new private experience
node roblox/titles/titles.mjs headless whistlegraph    # run its tests/headless.luau on Roblox's servers
node roblox/titles/say.mjs rax hello from the desk     # say a line in the running game, and time it
node roblox/titles/say.mjs rax                         # who is there, by what they play on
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

## Whistlegraph

A whistlegraph is a drawing you sing while you draw it. Here the drawer is the
pen. Each player has a page. A dot glows at the start of a mark: stand on it,
the word is sung, and the ink follows your feet along the line. A jump lifts
the pen.

The finished drawing takes its colours and sings itself through, then
the page turns to the next song.

The marks, words, notes and times are rax's own (`stone-glyphs.mjs`): the
butterfly, then the campfire. The butterfly has @jeffrey's recording. The
campfire has its notes only. `Book.luau` holds the rules and `Trace.luau` the
line, both with no Roblox objects. The server draws the ink, so the client is
only the camera.

Players follow set lines and cannot draw freely. Free drawing that others see
limits a Roblox game to players of 16 and over.

## raX

A bare room to try things in: a floor, a wall of words and whoever walks in.
It takes nothing from rax yet. The wall shows the last line said to the room
and what each person plays on: PlayStation, Xbox, phone, gamepad or computer.

`say.mjs` sends a line through Open Cloud to `MessagingService`, stamped with
the time here. The room shows it with how long it took, and writes that back
to a memory store map, which `say.mjs` reads. The same map holds a count of
devices for each server. No name or id is in it.

`title.json` can name `devices`. `list` then opens the experience on those and
closes it on the rest. A new experience is closed to consoles until this is sent.

A line that starts with `+` is orders for the room, with `;` between them:

```
node roblox/titles/say.mjs rax "+block red 8 2 8; ramp ahead 24; word gold ahead 30: hello"
```

The things are `block`, `ramp`, `ball`, `pad`, `light`, `word` and `water`. The room's
own orders are `sky`, `time`, `floor`, `undo` and `clear`. A thing goes `ahead`,
`behind`, `left`, `right` or `up` from the owner of the room, or from whoever
is in it. `at x z` is a place on the floor. `Build.luau` reads the orders and
`Works.luau` makes the things. The room keeps 300 things.

A running server keeps the version it started with. `publish --live` sends
`!version N` down the wire, and a server older than N carries its players to a
new server of their own, which runs N. Someone who joins later is put in a
public server, apart from them.

`gun` gives everyone a pistol, now and after each death. `zombies 12` brings
twelve, 40 studs ahead if no place is said. They walk at whoever is nearest and
bite. A shot zombie comes apart. `clear` takes the zombies and leaves the guns.

While the gun is held the eye is the room's own, not Roblox's, so that it
moves as it does in rax (`rax/INPUT.md`, sections 5 and 8). `Feel.luau` holds
rax's numbers, in studs at 0.3 m to a stud. The right stick turns the eye 150
degrees a second, and 100 up and down. The lens divides the turn. There is no
aim assist. On a touch screen the camera stays Roblox's and a tap fires.

| Action | Pad | Mouse and keys |
| --- | --- | --- |
| Fire, once a press | RT past 0.62 | Button |
| The lens, to 2.5x | Squeeze LT | Hold the other button or Z |
| First or third person | Tap Y | V |
| Reel the camera in and out | Hold Y, left stick | Wheel |
| The second jump | A in the air | Space in the air |
| Dash, from the ground | Tilt the left stick and click L3 | W, A, S or D twice |

A closed lens slows the walk to 0.45 of its pace, and in first person brings
the eye to the gun. The shooter's own machine draws its shot at once. The
server fires from the holder's head to where the middle of their screen looks,
does the harm and shows the shot to the others. `Arms.luau` is the gun,
`Horde.luau` the zombies and `Gun.luau` the hand.

The screen is rax's too (`rax/hud-strips.mjs`), in rax's type. `export.mjs`
bakes both faces from rax's own files: font_1, AC's 6 by 10 face, and YWFT
Processing Bold, the face of a handle. `Type.luau` draws them as pixels.
`Hud.luau` puts the place at the top left in metres, the clock at the top
right, the name under the face at the bottom left, and the keys at the foot.
A key's cap takes the colour of what it does and is lit while it is down. The
keys show while the body stands still, and for 14 seconds after the gun is
taken. A PlayStation pad is said in its own shapes. A name is large across the
top when its player comes in, and the wall says raX in the same face.

`water 40 8 40` is a pool to swim in, that wide, deep and long, and
`water 220 at 0 0` covers the floor. All the water takes the last colour said.

A line from outside is not a player's. Roblox checks its words as the words of
someone in the server, and the room does not show words that Roblox cannot
check. `say.mjs` tells you when that occurs.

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
