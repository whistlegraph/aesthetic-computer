# rax

Aesthetic Computer's shared world, developed in `rax/`.
The [park and pod geography](GEOGRAPHY.md) separates personal pod identities from
their park placements. Walk the public paths and enter tagged pods. Pod interiors are public to visit and only
their owners can arrange them.
In Origin, a hit knocks a gold guest or live camera out for two seconds. Everyone on that camera sees static until the picture returns.

On the balloon stage a dispenser inflates balloons and scissors cut them loose. Shoot one to
pop it, or jump onto its string to climb. A rider can pull a loose balloon down. Land on its crown or duck there to squash it, and jump into its underside to bat it back up. A slow drone pass nudges it. Boost into it with RT, or fly forward holding E on the keyboard, to pop it.

The free edge of the flag near the middle of the roof points downwind, showing where loose balloons will drift.

The nade table just west of the rack holds smoke, flash and bang. After pickup, hold RT, E or the left mouse button to draw back and see the throw arc. Release to throw. A longer hold sends the nade farther, up to a full pull at three quarters of a second. Each slot refills after its effect. The bang ripples through nearby surfaces, pushes loose items, breaks rack guns and pops exposed balloons. Solid cover shields players and objects.


```sh
npm run rax
```

Open http://127.0.0.1:8787/ to play and http://127.0.0.1:8787/manual for the
stage guide, controls, agent examples and the retired flying-head scheme.

On the east bank of Raxbowl, face a green zombie. The orange letters read **Foundry** and
the blue letters read **Silt**. Sign in with a handle, drop anything you're carrying, and
click, tap, press **F** or squeeze **RT**. These stones work in both bowl modes. The purple
flashlight on the northwest bank leads to **Blackout**. Only you change rooms. The bowl,
Foundry, Silt, Blackout, Fungushead and the Gib Shop each keep their own scenery, drones
and shots.

To walk straight to a stone, enter `rax foundry-zombies-door`, `rax silt-zombies-door` or
`rax blackout-door` at the AC prompt. From chat, press **T**, type `/foundry` or `/silt`,
then press **Enter**. Use `/maps` for directions and `/bowl` to return. These commands stay
out of chat. Walk over a weapon to pick it up, click or press F to fire, and press X to drop it.

- [Foundry](http://127.0.0.1:8787/~foundry) · `rax foundry`. Take the stairs to the steel galleries or hold Space at the centre of the spring and steer onto the bridge. A second bounce reaches the high landings. Rox rockets rebound off the mat.
- [Silt](http://127.0.0.1:8787/~silt) · `rax silt`. Cross the market through either tiled gate. Drop into the central opening and follow the blue lines under the bridges to the stairs at either end.

**Zombies.** Use `/zombies` for the current map, or name the map from anywhere.
[Foundry Zombies](http://127.0.0.1:8787/~foundry-zombies) opens with `/zombies foundry` or the AC prompt line `rax foundry-zombies`.
[Silt Zombies](http://127.0.0.1:8787/~silt-zombies) opens with `/zombies silt` or `rax silt-zombies`.
From the bowl, `/zombies` and `rax zombies` start in Foundry.

Join the same room to face five waves together or play solo. Weapons refill automatically.
Foundry’s Rox uses the Rocket Fight exhaust, motor, shockwave and hit calls.
Shots pass through teammates. Your own rockets can still hurt you. Aim for the head,
watch for runners, and step out of the green rings before spit lands.
Clear a wave for up to 30 health. You respawn while a teammate survives.

**Foundry goes round** (`zombie-loop.mjs`). Wave one is in the yard. Clearing a wave
opens one door, marked in green. Once the living team is through, or 20 seconds after
the first of them, it shuts behind them and the next wave starts: Forge (north), Depot
(east), Mill (south), Press (west). The last door leads home to the yard. The winners
leave by the south window when they like, and are sent to the bowl after a minute.
Guns, respawns and late arrivals follow the team. Each hall is one shape in its own
colours, under its own sky: the Forge a low red tunnel between furnaces, the Depot a wide
yellow yard of containers in the sun, the Mill a green hill in steps, the Press a pink ring
round one block.

**Silt opens up.** Wave one is in the market. Each break opens one more room for the rest
of the run, by two doors: Bazaar (north), Cistern (east), Court (south), Vault (west).
The Cistern and Vault stairs connect the canal to the market. After the last wave
everyone returns to Raxbowl in five seconds, as they do from any map after a team wipe.

The announcer calls each wave, the result, and the last zombies as they fall, at ten and
from five. Zombies moan, snarl, cry out when hit and die aloud from where they stand
(`zombie-voice.mjs`). Each game is kept as a tape (`tapes.mjs`).

Duels have no way in from the bowl, the chat or a map's name until they have arenas of
their own. The two courts still stand at their cube addresses.

**[Blackout](http://127.0.0.1:8787/~blackout)** runs the same five waves inside Pump House 06.
Enter `rax blackout` or type `/blackout` in chat. Use the flashlight in your left hand to
find the infected. Press **L** to switch it off or on. Click, tap Fire, press **F** or
squeeze **RT** for the revolver. It reloads after six shots. Press **X** to reload early.
One headshot drops a brute. The skulls and rib cages are editable KidLisp objects in
`rax/blackout-creature.mjs`.

Run `node --test rax/test/{battlefields,battlefield-stones,zombie-waves,zombie-loop,blackout,blackout-enemies,field-calls}.test.mjs` for the stones, movement and combat.
Use `node rax/test/battlefield-stones-browser.mjs` for all three round trips (`RAX_TOUCH=1` for touch or `RAX_PAD=1` for a controller), `node rax/test/battlefields-browser.mjs` for co-op and the courts, `node rax/test/blackout-browser.mjs` for lighting and reloads, and `node rax/test/field-return-browser.mjs` for spoken results and group returns.

**Open bowl.** [Rax](https://rax.ac/) and `npm run rax` start in the open
Origin bowl. Bounce on the centre trampoline, catch the high bar, swim or
skate. Face a stone and press F to start a game. Both Obby routes, Raxball,
Rocket Fight, Raxette, Freaky Flower and Flying Heads share the court.
The side bowl, RC car and flagpole are absent in both open and focused play.

**Fireworks.** From 30 December to 2 January (UTC) ten rockets stand in
holders on the walkway's rail and two mortar batteries sit on its deck, on the
side away from the floor piano. With empty hands, stand at a fuse and press F,
click, tap Light or squeeze RT. The fuse burns for 2.6 seconds. A rocket goes
up and bursts. A battery fires nine shells, the last three together. Nothing
is hurt, and a site is loaded again six seconds after its last star is out.
A lit fuse is one tick on the wire, and every page reads the climb and the
stars off it (`fireworks.mjs`; `fireworks-show.mjs` draws them). They are
lit in the open bowl. Focus and the holiday pass no use key. On the ice they
are away.
Check it with `node --test rax/test/fireworks.test.mjs` and
`node rax/test/fireworks-browser.mjs` (`RAX_CAPTURE=dir` keeps pictures).

The keeper can change modes without replacing players. A saved mode takes
priority over the startup default. For a focused local session with no saved
setting use `RAX_BOWL_MODE=focused-bowl npm run rax`.
[rax focused-bowl](https://aesthetic.computer/rax~focused-bowl) enters the
shared room and leaves its mode unchanged.

**Empty ice.** `ice` puts the bowl away. The origin is flat ice to the
horizon under the real sun, with Raxbear, a grizzly, on it and a Beretta lying
in the middle. There is no mast. There are no stones, so the games are reached by their commands
(`/foundry`, `/silt`). People who leave a game land in the middle. It stays
until another mode is chosen, and any other mode brings the bowl back.
A long fall on to the ice hurts, on the feet too: from about 22 metres, and
from about 30 the body bursts (`rax/landing.mjs` `ICE_FALL`).
[rax ice](https://aesthetic.computer/rax~ice) enters the same room.
Check it with `node --test rax/test/ice.test.mjs` and
`node rax/test/ice-browser.mjs` (`RAX_CAPTURE=dir` keeps pictures).

**Holiday bowl.** `holiday` is focus with snow over the bowl, lights on its
rail, lip and mast, no tide, and one scheme that everyone who joins is in:
`snowball`. On snow, press F, click, RT or Snowball to make a snowball. Hold
the same control to draw it back and let go to pitch it: it goes through
what is in the middle of your look. A body is one point,
a head is two, and the first to ten takes the round. It snows whatever the
real weather is. The fires on the sea are away.

The mast is a maypole, 18 m high. Eight ribbons hang free from the crown. Jump
beside one to take it, then run and swing. The ribbons are ropes that cannot
pass through each other. Going round winds one on to the pole and across the
others, and it stays so until someone swings back the other way. Jump lets go.
Climb the mast to the top for a handstand. Jump flips off it, forward, or
backward with back held.

On the ice a pistol, the Beretta, lies on that plate. The handstand takes it
and X drops it. It holds six rounds and loads itself when it is empty. Its
rounds chip the ice. Three to the body end somebody, or one to the head, and
each shoves. Raxbear comes apart when
she is shot and is found again whole after six seconds.

A holiday lasts 48 hours unless you give the hours. It then returns the bowl
to the mode before it, also after a server restart.
[rax holiday](https://aesthetic.computer/rax~holiday) enters the same room.
`snowball.mjs` is the game, `pitch.mjs` the throw's poses, `maypole.mjs` the
swing, `ribbons.mjs` the ropes, and `holiday.mjs` draws the snow and the lights. On WebGPU each
snowball is a small material point simulation (`snow-sim.mjs`): it packs,
bursts and sticks to stone and to bodies. The snow that lies is a map of its
depth (`snowbed.mjs`): feet leave prints and throw up powder, a landing or a
scooped ball leaves a hollow, steep edges slump, and the falling snow fills it
all in a few minutes. Each page marks its own. WebGL draws meshes. Every
half minute, on the room's clock, water is blown up round the mast and comes
down as snow (`geyser.mjs`); what it leaves gathers for 25 minutes and settles
in five, to the same depth on every page. A hit in your own face stays on the
glass for a few seconds. The sim works all moving balls side by side, touches
only the cells they are in, and works fewer at once when the card says it takes
over 6 ms a picture. The ` panel shows those times, and every page sends them
with its pace: `node rax/pace-cli.mjs`. The sea is
ice for as long as the holiday lasts: a body that goes over the rail stands on
it, and Jump beside the raft clears the rail.
Check it with `node --test rax/test/snowball.test.mjs` and
`node rax/test/holiday-browser.mjs` (`RAX_CAPTURE=dir` keeps pictures).

`times` is Times Tower: the ice, with one scheme on it. It is
`roblox/titles/times-tower` brought home at 0.3 m to a stud. A tower of 72
trampolines winds up from the ice, six to a turn. Each turn is one times
table. A body walks the ice as it does anywhere. From the start tramp, which
says rax.ac, it is in the tower: the picture is carried up out of its eye to a
camera overhead that never turns, and keeps back while you choose and closes in
for the hit. Each bounce presses fog out from under the tramp, and it hangs there. The pad with the x sets
off up the tower. A tramp asks one sum and has an answer on each pad: the right
pad throws you to the next tramp. A wrong one is a gib pad: the body comes
apart on it, the lens closes on what is left, and it goes through the Gib Shop
and comes back at the bottom of its floor. Over the edge it is a fall to the
ice, and an ordinary body there, the picture carried back down into its eye. In the tower a tap or a drag on the screen is
the place to land. The arrows, WASD or the left stick steer by the screen. A
typed number goes to the pad that holds it. Jeffrey sings each multiplication
in AesthetiVox and gives the answer on either pad. Get it right and he asks
the next question on the way up. Press **K** to switch the voice off or on.
`times.mjs` is the tower, its sums,
the flight and the camera; the room and the page fly each run alike from its
own seed. `times-view.mjs` draws it.
[rax times](https://aesthetic.computer/rax~times) enters the same room.
Check it with `node --test rax/test/times*.test.mjs` and
`node rax/test/times-browser.mjs` (`RAX_CAPTURE=dir` keeps pictures).

```sh
node rax/bin/bowl.mjs status
node rax/bin/bowl.mjs times
node rax/bin/bowl.mjs ice
node rax/bin/bowl.mjs focused-bowl
node rax/bin/bowl.mjs holiday 48
node rax/bin/bowl.mjs open
node rax/bin/bowl.mjs clear-paint
node rax/bin/bowl.mjs history
node rax/bin/bowl.mjs history bowl.html
node rax/bin/bowl.mjs history bowl.mp4
```

The command targets `https://aesthetic.computer/rax`. Set `RAX_URL` and
`AC_TOKEN` together for a different server. Anyone can read
`GET /raxbowl/mode`. Only a native request with the keeper's AC token can
`POST` a mode. The choice survives empty rooms and restarts with a state directory.

Focus interrupts any game without awarding a win. It closes all six games,
drone training, the Jungle and Fungushead entrances, No Paint, the jukebox
and the pool radio. Both Obby routes close. Focus also removes torches,
wings, boards and weapons and pauses the main trampoline, video, instruments,
painting and bops. Reopening restores the activities with a fresh turn.

**High bar**. Enter [rax highbar](https://aesthetic.computer/rax~highbar)
to approach the north rim in either practice mode. Jump into reach with
empty hands to catch the bar automatically. Use A and D or move the left
stick sideways to shimmy. Hold Shift, B on a gamepad or Duck on touch to
tuck your knees and turn faster. Let go to straighten out.

Alternate W and S or rock the left stick forward and back. Switch near
each high point. When the cue turns gold, hold that direction for front
or back giants. Jump again on the upswing to fly off in a layout.
Press X or tap Drop to let go gently. In first person, your view
turns with you from the catch through the dismount.

The body swings as a chain, not a board. The back, the thighs, the shins
and the feet each follow the hands a little later than the link above.
The legs float up at each high point and trail through the bottom.
Every screen works this pose out from the same swing, so all players
see the same body. The hips and the hands stay where the server has them.

In focus a breaker fills the basin behind glass every 199 seconds. The pool
is full at 12 seconds, starts down the drain at 42 and is gone at 58. The
bowl then stays dry until the next breaker. The ship still heels once, empty.
People can swim, talk, spectate, use the high bar and build.

**Build**. With empty hands, tap Y away from vehicles.
Pick KidLisp, or type a `$code` and press Enter. F enters a screen.
Signed-in visitors' creations last one minute. The keeper's stay.
Code screens work without a builder. Set `RAX_ORIGIN_BUILD=0` to close building.

**Paint history**. The keeper can clear the stone while everyone stays in
the room. This saves the full checkpoint under `bowl-paint-history/originals`,
records both sides of the wipe and leaves builds and the No Paint gallery
intact. In a persistent room the server samples changed paint every 15 seconds.
Ordinary frames rotate at 1 GiB. Imports and wipes are kept. Export to a fresh
HTML file for playback and arrow-key stepping or to MP4 with FFmpeg.
The film contains the painted surface and timestamps. It has no player log.
Use `rax/bin/cut.mjs` for live geometry edits independently of the mode.

In an open bowl, guests can run, jump, bop and start the Whistlegraph obby in Origin.
Both players need handles to score a bop on another player. A blocked action brings up
the **Get a handle** alarm with a short PruttiVox call. Press H or select the
alarm to sign up for pickups, scoring and other games. The server limits these seats
to Origin and the shop. `RAX_GUEST_PLAY=0` returns them to spectator mode.
`RAX_GUESTS=1` still grants unrestricted local play.

Six marks in the bank open the Bowl games. Stand at a mark and face it.
It nudges out of the stone with a soft tick and its prompt appears. The first valid press takes the court.
The other stones go blank and their prompts disappear. A second player can
still take the other saber or launcher. Teammates can join a running flower fight.
The marks return when the game ends. A ball left for a minute
without a kick returns to its hatch. A minute without a draw, swing, parry or shot
returns the dueling weapons to the bank.

**Windows.** Approach the green faces, red sights or flashlight to look into the battlefields.
In open mode, `rax jungle-door` takes you to the palm and `rax fungushead-door` to the picture.
Move sideways to see around the edge. Players, objects and open wave gates are live.
Looking through leaves your seat in the bowl.

With a handle, click, tap, press F or squeeze RT to step through.
Leave your hands free for the battlefields and [Fungushead’s room](http://127.0.0.1:8787/~fungushead).
Turn back toward the south wall to see Raxbowl and use the window there to step home.
Weapons and shots stay in their own room. If Raxball is underway, you land on the spectator walk.
A headset or Reduce Motion skips the camera stride.

**Competitive play.** Every bowl game starts in Origin. Enter `rax` or go
straight to a stone. Old `rax competitive` addresses enter this same room.
When exactly two different signed-in accounts with handles are seated and
playing on an official server, their round counts automatically. Arrivals
wait for the result. Replacing a player, switching on focus or restarting
the server cancels the round. Solo runs, larger groups, guests and debug
clocks play without verified wins.

| Go straight to a stone | Server result |
| --- | --- |
| `/~rocket-fight`, `/~raxette` | Duel winner |
| `/~raxball` | Last player to touch the ball before the net |
| `/~obby`, `/~sad-campfire` | First to the summit |
| `/~flower` | Fighters credited by the game on a clear |
| `/~flying-heads` | Both seats on a shared win |

Press T and enter `/standings` for verified wins. The server checks the
players, round, clock and game outcome. A verified result cannot establish who
operated the controls. The server limits each screen to its own view, including
the text interface. Fully concealed players are withheld with up to 100 ms and
0.75 m of lead at a corner. Spectators wait until play ends.

With private review enabled, enter `/report` during play or within 15 seconds
of the result, before the next round. Each participant can report once.
Reports of the same moment share one clip. Each report or optional private
server rule saves up to 12 seconds of recent poses,
aim, game events and connection timing. Clips omit handles, account IDs, chat
and voice. They stay out of public tapes. Reports never change a score or ban
a player.

On the server, `node rax/bin/court-review.mjs list` lists saved reviews.
Use `show <clip-id>` to inspect one and `resolve <clip-id>` to delete it.
The server keeps at most 64 clips under `RAX_STATE_DIR/court-review` and
prunes clips aged 24 hours on startup, on save and every 15 minutes.
`RAX_COURT_REVIEW=0` disables new recording. Without a state directory,
standings last only for the process and review is unavailable.

**Raxball.** Enter `rax raxball` or [walk to the stone](http://127.0.0.1:8787/~raxball). Click or press F by the smiling stone in the west bank. The countdown locks the living players in the bowl inside the glass and flattens the trampoline into the kickoff circle. Arrivals and visitors on the walk can watch and join the next serve. A respawn keeps your place. A replacement cannot inherit it. For a competitive round, both signed-in players must be inside at the serve for a verified win. The dome and floor release on reset.

**The dome.** Four screens follow the match live. Watch the hatch open, then see the painted ball up close, from the sideline and from above. The strip below shows the clock, last kick and speed. Reduced motion holds a still. Press T and type `/dome sky`, `/dome video`, `/dome glass` or `/dome both`. Use `/dome load` to choose a panorama or silent video for this tab. Load one of each to combine them. `/dome live` returns to the match and keeps your sky. `/dome reset` also restores the original sky.

The ball rebounds from the glass or rolls round the inside of it, and the glass lights where the ball comes near. Run into the ball to kick it back through the opening. Mint arrows follow the ball, gold marks the goal and pink marks opponents. A harder kick rings louder. Reduced motion keeps the markers and skips the kick flash, goal wave and confetti.

Raxball’s announcer is Pruttivox, a synthetic ElevenLabs voice of @prutti. AesthetiVox sings the countdown, goal, winning handle and reset on a rising A major arpeggio. It occasionally calls who has the ball, based on the last kick. The server reuses recordings through the shared voice cache. Guests play without a spoken name.

**Self bop.** Flip into a wall, floor or ceiling to bounce away. Each surface plays a different note and Prutti calls “Self bop!” A player with a handle earns one bop per turn. Self bops leave head combos and Raxball scores alone.

**Trick calls.** Prutti sings the number on the main trampoline as it appears, including partial and rim bounces. If there’s time before landing, he explains one equation beside it in his speaking voice. At four you might hear “Two squared means two times two.” Only the jumper hears the math.

In the air he counts linked flips from the second, then names the landing with a call like “Triple backflip!” He also names a slide, wall run, dash, spin or board flip, at most once every eight seconds for the same move.

AesthetiVox sings each count one step higher on A major pentatonic. His delivery gets louder and more excited at three, five and eight. In the Bowl, trampoline calls come from the rim. Switch **Tramp voice** on the Pool Radio or press **K** by the mat. The setting stays on this device and leaves the station and other trick calls alone.

Rax ranks consecutive clean bounces and linked flips from two onward. A partial bounce ends the clean streak while the number on the mat keeps climbing. When the whole run was clean, Prutti says the total as you leave the mat. The result shows your run, your place and the three longest runs for four seconds. He calls “New best!” when you beat your own run and “New record!” when you beat everyone’s. Guests hear the calls but get no rank.

In Raxball each wave delivers a skateboard, three spray cans and a skimboard. Swim into the striped board to ride it. Press B to step off.

**Raxette.** Open [the local rack](http://127.0.0.1:8787/~raxette) in two browser profiles or enter `rax raxette` in the prompt. At the east wall in Origin, south of the radio, each player takes one saber with F, a click, RT or a tap. X returns the first saber while you wait. The second draw starts a three-count.

Press F, click, squeeze RT or tap Strike to slash. Move forward to thrust, jump to cut down or hold Duck to parry. Simultaneous hits clash. The first death ends the duel and returns both sabers to the wall.

**Rocket Fight.** Enter `rax rocket-fight`, open [the local rocket stone](http://127.0.0.1:8787/~rocket-fight) or find the rocket between Raxball and Freaky Flower on the southwest bank. Press F or RT, click or tap. The door slides open and the Rox pops into your hand. You can practice solo. Fire at the stone floor under your feet to rocket jump. Press X or tap Drop to return the Rox.

When a second player takes a Rox, practice shots disappear. You face each other 15 metres apart with full health and five rockets each. Wait for the three-count.

Fire with F, a click, RT or the Fire button. Dodge sideways. Rockets bounce off the open trampoline. A direct hit knocks out either player, even the shooter. A nearby burst hurts and pushes you, and your own splash does half damage. A shot takes 0.8 seconds to recharge. Every fifth shot takes twice as long. Spectators can cross the court safely. The first death returns both launchers and clears the remaining duel rockets.

**Obby.** Press F at the butterfly by the north mirror to climb *Butterfly Cosplayer* with @jeffrey. The southwest bank has its own stone for [*Sad Campfire*](https://rax.ac/~sad-campfire) with Alex Freundlich. Each landing draws one stroke and plays [one sung syllable](sounds/CREDITS.md). A quick tap plays the whole syllable. Stay on the pad to stretch the vowel and hear two voices join in harmony. Jump off to hear the end of the syllable.

Each pad shows the earlier marks in gold and one dark groove for the next stroke. On Butterfly, the pad dips and tips toward your feet. Two people on opposite sides balance the tilt and press it deeper. The last foot off releases the light. On Butterfly it also releases the chord. Jump as the flower springs back for a little extra lift.

The drawing on the wall lights up under each player. Gold strokes show the pads reached so far. Your score keeps your own marks, including gaps. The leaderboard shows the highest pad and the number of distinct pads each player reached.

When a wave fills the bowl, the five lowest flowers rise and the spikes retract. Stand on the first flower to push its speaker underwater. The voice and clang muffle as it sinks and brighten as it comes up.

Hard falls ring louder and give a stronger controller pulse. The center has a deep thump and sings at full volume. The rim has a brighter clang and sings at 28%. The pads appear in triplets and the harmonies enter on sixteenth notes at 120 BPM on the AC clock. Your feet play immediately.

On *Sad Campfire*, jump between fixed pads above the bowl. The mint rim marks the next jump. Follow the arrow at the edge of the screen if you lose sight of it. The first person to land on the last pad gets a lit torch. Press X to drop the torch. A nearby player with an empty hand can take it with F, a click, a tap or RT.

At the *Butterfly Cosplayer* summit the drawing comes to life and the pads split apart from the top down. Once the last pad folds, the stone panel opens, spits out a pair of [butterfly wings](https://aesthetic.computer/$5g3) and closes. Anyone nearby can take them with F, a click, a tap or RT. Press X with empty hands to drop them. Loose wings disappear after 30 seconds.

Reduce Motion keeps the sound and steady lights. After 30 seconds with no feet or hands on the stones, the spiral folds away quietly without a reward.

**Pocket POVkite.** You start in third person, including as a guest. Scroll up to reel the kite in for first person. Scroll down to fly it again or let out more string. On a controller, hold Y and move the left stick up or down. On touch, spread or pinch two fingers on the right.

The camera drifts and banks gently. Zoom in to steady it, or use Reduce Motion for a steady view. Others see the kite and its string. Shots pass through both.

A [`$tab`](https://aesthetic.computer/$tab) drone sometimes washes into the bowl. Walk or swim up to it to wear it. The same controls now fly the wrist drone, which can be shot down. Tab opens the screen. X drops the drone with empty hands. Step away before picking it up again.

Five brass bells hang along the bowl’s outer rail. Wind and the motion of the bowl swing the paper strips. Each clapper sounds its own note when it hits the rim, even with the radio off. Reduce Motion keeps the bells still and the sound on.

Clearing the bowl’s outer rail speeds up your heartbeat. In first person the edges pulse red as you sink, flash once at flatline, then pulse cyan as you drop back in. Turn on Reduce Motion on your device to keep the sound without the pulses or flash.

On TV, guests start on the gold eye. Tap **Start** to play. Hold **Back (View) + Start**
for 1.5 seconds to give up the guest seat and return to the title. Holding Start
alone opens Prompt.

Scan the QR or open the address under it to sign in. The confirmation code
lights up one character at a time as the screen quietly reads it aloud.
The voice uses a local recording, pauses four seconds between passes and
stops when the code leaves the screen. Split-screen confirmations take
turns. The idle QR stays quiet.

When @whistlegraph is live, the signed-out title and the broadcast's
periodic invitation show which of TikTok, Twitch, YouTube and Instagram are live.
The sign disappears when the camera stops reporting.

After 12 idle seconds on the TV guest title, the sign-in card clears for
24 seconds of live camera shots, player POVs and a tour of the bowl.
On FF1, ping stays in the top right. Move a stick or press a button to bring the card back. Reduce Motion keeps
the card visible.

On the guest title, select the Steam logo at bottom right or press X on TV. Press B to return
to sign-in. [rax.ac/steam](https://rax.ac/steam) shows the gameplay trailer
until Steam lists raX publicly. It then opens the store page. The server
checks the listing on demand and shares the result for three minutes.

Enter the **Gib Room** through the **o** in **gib shop**. In water, swim
through the blue ring within four seconds of flatline. After any other
death, move forward through the red ring. Miss it to respawn as usual.
Both rings teleport you to [the shared shop](https://rax.ac/~gib) at
[`0,-4,0`](https://rax.ac/~0,-4,0). You can see other shoppers. Only you
see your print and checkout. The direct address opens a preview without
a print. Walk past the three tables and drop
through the **o** in **rax bowl** at the far end to return. You can stop,
turn around and browse for as long as you like. No purchase is required.

The screen above the exit loops your last impact. Open it for a full-screen
view. Escape or B returns to the shop. Reduced motion holds the wall on the
shirt pose until you open the replay.

The replay keeps 1.2 seconds of your live body and weapon animation in
memory. Both views use the game camera, materials and combat effects. The
impact continues from the pieces the game created. Drowning and missed
hits use the print simulation. The recording stays on your device.

**Gib T** frames your impact in the room where it happened. A separate
camera reconstructs the hit and flying parts from your last pose. For a
drowning, the print stages a burst at the waterline. The camera only keeps
a shot if both the body and the world are visible. The 1800 × 1800 print
leaves out Midlife and the HUD. Square pixels fade into the fabric at the edge.

The tables display the Gib T, Pop, sunglasses and a keyboard for custom handle colors. The
[Laklok](https://laklok.com) ticker hangs above the exit. Click or tap a
sample, or aim and press F, E, X or RT. Its controls stay beside it while
you browse. Use the D-pad, arrows or Tab to move focus. A, R3, Enter or
Space selects. B or Escape goes back. You can keep walking with WASD or the
left stick. Turn away or walk past the sample to close its controls.

Your @handle and saved colors appear on the samples, close-ups and print
files. Guests get an unsigned picture. Choose one of four colors and a size
for the shirt. **Print**, X, L3 or Z shows the image. US shipping is included.
Tax is calculated at checkout. Pop costs 8 banked bops and asks you to confirm.
Buy it once and it stays in your mouth. It disappears from your shop alone.

**Sunglasses** are on the second table on the left, past the Gib T. Pick a
lens and confirm once to spend 16 banked bops for all five colors. Other
players can see your eyes through the rose pair. In first person, each
pair tints the shop and bowl and sharpens what you look at. Turn to catch
your avatar’s reflection in the glass. The HUD and drone keep their colors.
Type `/shades` to cycle, `/shades rose` to pick a color or `/shades off` to
take them off. The shop remembers your purchase and your last choice.

At **Handle colors**, select **Subscribe** or **Get QR** for $8 a month. The [AC support flow](../docs/monthly-handle-colors.md) verifies
the account on the device that pays and returns to the handle editor. The picture stays in the game.

The [rack](gib-t-product.mjs) lists the products for sale. The full catalog
preserves the variants, print dimensions and placements for earlier orders.

Browsing stays local. For the shirt, **Get QR** uploads the gib pic and shows
a code that opens Stripe on your phone. On mobile or desktop, **Checkout**
uploads the picture and opens Stripe directly. Desktop keeps a QR and
a link in the room for up to ten minutes. The badge on the print
always links to rax.ac.

Stripe controls the hosted thumbnail. **Enlarge product image** above
Pay opens an expiring read-only proof in a new tab. The proof uses
the saved composition. Printful gets the full placement dimensions.

Only the signed paid webhook at `/api/mug` can send
an order to Printful. Unpaid files expire after five days and paid files
after 30 days. Rax and Lith share `RAX_GIB_T_SECRET` or derive a key from
`RAX_BUILDER_TOKEN`. In the Steam launcher (`window.raxSteam`), **Gib pic**
opens the artwork locally. It has no purchase controls or QR handoff.

Run these checks from the repository root. They use a simulated checkout.
With `zbarimg` on PATH the browser tests also decode the rendered codes.
Set `GIB_T_CAPTURE` to a directory to save each print and check its codes.
Set `GIB_T_GUEST=1` to check an unsigned guest print. The walk test also
checks monthly support and the return path for existing supporters.

```sh
node --test system/tests/gib-t.test.mjs rax/test/input-decree.test.mjs rax/test/gib-{room,phone,t,showroom,replay}.test.mjs
node --test rax/test/trial.test.mjs
node rax/test/guest-shop-browser.mjs
node rax/test/gib-t-browser.mjs
GIB_T_WALK=1 node rax/test/gib-t-browser.mjs
GIB_T_WALK=1 GIB_T_FF1=1 node rax/test/gib-t-browser.mjs
GIB_T_WALK=1 GIB_T_MOBILE=1 GIB_T_AIR=shot node rax/test/gib-t-browser.mjs
GIB_T_SOFT=1 node rax/test/gib-t-browser.mjs
GIB_T_FF1=1 GIB_T_AIR=shot node rax/test/gib-t-browser.mjs
GIB_T_AIR=1 node rax/test/gib-t-browser.mjs
GIB_T_AIR=rocket node rax/test/gib-t-browser.mjs
GIB_T_FF1=1 node rax/test/gib-t-browser.mjs
GIB_T_MOBILE=1 node rax/test/gib-t-browser.mjs
GIB_T_SPLIT=1 GIB_T_AIR=1 node rax/test/gib-t-browser.mjs
GIB_T_STEAM=1 node rax/test/gib-t-browser.mjs
GIB_T_STEAM=1 GIB_T_AIR=shot node rax/test/gib-t-browser.mjs
GIB_T_AIR=landing node rax/test/gib-t-browser.mjs
```

Edit the folded drone in `rax/wrist-pickup.mjs`. Run `node rax/publish-wrist.mjs` to publish a revision under the original KidLisp code as a child. The bowl keeps the original tag and renders the checked-in shape.

The wrist and tabletop radio share a muted, six-frame-per-second rendering of @jeffrey’s KidLisp piece `$roz`. Its 32 × 24 pixel wallpaper runs the score published on August 25, 2025. [Original score](https://aesthetic.computer/api/store-kidlisp?code=roz)

The open bowl’s videotramp switches KidLisp pieces when the pool countdown
reaches zero. The turquoise ring loses one segment per second until the next
switch. Everyone sees the same rotation of `$bop` (colour trails on purple),
`$roz` (a spiral) and `$berz` (flashing black and white lines).
Reduced motion shows a still.

Press T and enter `/tramp $roz`, `/tramp $berz` or `/tramp $bop` to pick a
piece for this tab until the next switch. Focus, the pool cover and Raxball
hide only the main mat.

From the AC prompt use [`rax tramp berz`](https://aesthetic.computer/rax~tramp~berz),
[`rax tramp bop`](https://aesthetic.computer/rax~tramp~bop) or
[`rax tramp roz`](https://aesthetic.computer/rax~tramp~roz).
On the local server open [`$berz`](http://127.0.0.1:8787/~tramp:berz),
[`$bop`](http://127.0.0.1:8787/~tramp:bop) or [`$roz`](http://127.0.0.1:8787/~tramp:roz).

The [three scores](videotramp.mjs) run at 128 × 128 without a store request.
KidLisp chooses the drawing commands. WebGPU updates the pixels on the
Bowl’s device and holds the last picture while busy. WebGL, Canvas and GPU
failures use the CPU screen. [Renderer checks](../kidlisp/rattle/README.md#rax-release).

A pale rim marks the radio, No Paint and the arcade in the bowl. Their screens look like stone until someone uses them. Walk up to the No Paint buttons to see both choices before jumping.

**Pool noodles.** Each wave that fills the bowl brings two foam noodles. Walk into one to pick it up. Use it (click, E or RT) to swing: anybody in front of you is bopped. A bop hurts nobody, nudges them, and adds to your bop count. X drops the noodle.

**Who is that.** Close the lens (Z, scroll or LT) on another player. A line under their name shows how long they have been a raxer, their total bops, kills and deaths, heart rate and health.

**Pool radio.** Look for a glint in the stone on the east wall. A tap wakes the dial without tuning. The stone returns eight seconds after leaving focus or thirty seconds after a tap from outside. Playback continues. While focused, eight idle seconds bring up the live KidLisp visualizer. Aim or walk up without interrupting the picture. Tap once to reveal the controls and again to use them. **Viz** beside volume saves your preference on this device. It starts off if you prefer reduced motion. The visualizer reads the station’s stereo signal without using the microphone.

**Jungle.** Enter `rax jungle` or go to [the trail](http://127.0.0.1:8787/~jungle). With a handle, use `rax jungle-door` to approach the green palm in the open bowl. Press F to step through the window from the bank or the water.

Follow the coins over three ridges. Each coin refills one missing shell in your six-shot shotgun. Listen for a roar and shoot before the cat pounces. One bite sends you straight back to the bowl.

The chest opens only when you have all 60 coins and the group has defeated all 7 cats. Both counts appear above the trail. You can go back for missed coins. Defeated cats stay gone for the run.

Walk up to the chest to put on the gold medallion. Its chain swings as you move. The hole behind the chest leads back to the bowl. Use the window at the start to leave early.

Run `node --test rax/test/jungle*.test.mjs` for the rules, `node rax/test/jungle-portal-browser.mjs` for the two-way multiplayer crossing and `node rax/test/jungle-browser.mjs` for the full treasure run.
The portal check uses Canvas by default. Set `RAX_GL=1` for WebGL 2 and simulated stereo views or `RAX_GPU=1` for WebGPU.

**Cameras on the trail.** A page that only looks on, such as a TV on the title or in attract mode, leaves the bowl for the jungle when players are on the trail and flies behind the one furthest along it. It comes home when the trail is empty. With players in both places it gives each twenty seconds. The rules are `trail-cam.mjs`. The TikTok LIVE operator follows only when started with `RAX_TV_TRAIL=1`. Run `node rax/test/trail-cam-browser.mjs` to check it.

**Talk.** Press T to write up to 280 characters. The counter shows how many are left. On a phone or tablet, tap the speech bubble beside the play buttons to open the chat line and the keyboard. Send or the keyboard's send key says it to the room. Cancel closes the line. Run `node rax/test/touch-talk-browser.mjs` to check it on an emulated iPhone.

Run `node rax/test/radio-visualizer-browser.mjs` for a stereo MP3 playback test with Playwright and FFmpeg. Set `RAX_LIVE_RADIO_TEST=1` to use the broadcasts. Both runs check the height of the trace in [@jeffrey’s `$2rv`](https://aesthetic.computer/$2rv) against the receiver’s `amp`.

**No Paint.** Choose **Multiplayer** on [No Paint](https://nopaint.art/), open [nopaint.art/multiplayer](https://nopaint.art/multiplayer) or enter `rax nopaint`. [rax.ac/~nopaint](https://rax.ac/~nopaint) goes straight to the shared screen on the southeast bank in Origin during open practice. Guests can watch and use the QR code to sign in. Escape or View steps back into the bowl.

The wall offers Line, Softy, Stamp, Box, Triangle and Ellipse. After two marks it can also spin the picture. Press **N** or controller **B** to skip a suggestion, **P** or **A** to keep the frame you see. Click or tap either button, select with the stick and press RT, or jump at the button from the bowl. The first answer counts. Everyone nearby hears the original No Paint button sounds. In close-up you also hear each new brush.

Each kept mark lights one of 37 pips. When all are lit, a fanfare plays and the finished painting stays up for at least ten seconds. The next press starts a new painting. [rax.ac/raxbowl/paintings](https://rax.ac/raxbowl/paintings) lists them, newest first, as the turns and frames that redraw them. Add `?limit=N` (100 at most) and `?before=NUMBER` to page back.

[Download No Paint](https://rax.ac/oskie/examples/nopaint.oskie) for solo play in the [AC player](https://aesthetic.computer/oskie/). Drag to adjust a mark and tap the painting for Undo, Redo, New and Done.

The [game jukebox](https://rax.ac/~jukebox) on the southwest wall in Origin rotates through eleven `.oskie` games every twelve seconds when idle. Spectators can watch the rotation and tap to leave. Press F at the glass or enter `rax jukebox` to hold the current game. Tap the side arrows, press `[` or `]`, or use either controller bumper on its own to change games. Each player can choose independently. Escape or View leaves the cabinet. Drop an `.oskie` file onto the focused cabinet or use Ctrl+O to play your own game.

Enter `rax flower-eater` or open [Flower Eater](https://rax.ac/~flower-eater). Tap, press Space or squeeze RT as she reaches for a blossom. Each bite sings and draws. After a minute, press R or X to replay your walk. [Download the cartridge](https://rax.ac/oskie/examples/flower-eater.oskie) or [build it locally](../flower-eater/README.md).

For **COP**, enter `rax cop` at the prompt or open [rax.ac/~cop](https://rax.ac/~cop). Fire to start a 33-second ride. Tag 24 flying drones by clicking, dragging, aiming with the arrows and pressing Space, or steering either stick and pressing RT. Each consecutive hit adds 100 points to the next hit up to 500. Letting a drone fly past resets the streak. Fire again after the score appears to replay.

The stone also plays [Island Crisis](https://rax.ac/~island-crisis) by Artur Matveichenkov and [Bell Garden](https://rax.ac/~bell-garden). Enter `rax island-crisis` or `rax bell-garden`. Drop a local `.oskie` file onto a focused stone or press Ctrl+O (Cmd+O on Mac). Signed-in players share the picture and sound in Origin. View or Escape steps away and releases the stone.

[Download COP](https://rax.ac/oskie/examples/cop.oskie) to play it in a standalone AC player. The server packages [the game module](pieces/cop.mjs) directly, so the file always contains the tested source.

**Drift Carts** gives two drivers a red seat and a blue seat in the same cabinet. Open [rax.ac/~drift-carts](https://rax.ac/~drift-carts) or enter `rax drift-carts` for a free seat. Use `rax drift-carts-1` for red or `rax drift-carts-2` for blue. Both drivers press gas to start two laps of Breakwater.

Hold W or Up for gas, steer with A and D or Left and Right, and hold Space or Down through a turn. Release the brake to boost. On a controller use RT, the left stick and LT. On touchscreens hold the glass, slide sideways to steer and drag down to drift. After the finish, release gas and press it again to request a rematch. Escape or View releases the seat.

[Download Drift Carts](https://rax.ac/oskie/examples/drift-carts.oskie) for two players on one display. Red uses WASD and blue uses the arrows. Both can also use gamepads.

**Six 30-second rides** share the jukebox. The camera moves for you. Choose one with the arrows or use its prompt address. Fire to start. Click, drag, touch, use arrows and Space, or aim with either stick and hold RT. Release and fire again on the high-score screen to replay. Escape or View leaves the game.

| Address | Clear the ride | Cartridge |
| --- | --- | --- |
| `rax floss-boss` | Ride between the molars. Drill 10 bugs with three hits each. | [Floss Boss](https://rax.ac/oskie/examples/floss-boss.oskie) |
| `rax egg-moon` | Fly through the lunar gates. Crack 13 eggs and hit their escaping yolks. | [Egg Moon](https://rax.ac/oskie/examples/egg-moon.oskie) |
| `rax sock-hop` | Throw snowballs at 6 matching pairs of sock hats on the ski run. | [Sock Hop](https://rax.ac/oskie/examples/sock-hop.oskie) |
| `rax croak` | Follow the marsh at sunset. Feed 12 frogs with open mouths. | [Croak](https://rax.ac/oskie/examples/croak.oskie) |
| `rax ghost-post` | Climb the haunted stairs and shoot 11 zombies. Red skulls cost 150 points. The postmaster takes three hits. | [Ghost Post](https://rax.ac/oskie/examples/ghost-post.oskie) |
| `rax cow-tow` | Race through the barns. Cut tractor beams to save 10 cows. | [Cow Tow](https://rax.ac/oskie/examples/cow-tow.oskie) |

Each catch earns 100 points plus 25 per previous catch in the streak, up to 200. A centre hit adds 25. An early catch adds 50, or feed a frog on the beat for that bonus. A missed encounter or a wrong target breaks the streak. Clearing the ride adds 5,000. After a win or loss each stone shows the three highest scores, one best per signed-in @handle. The leader stays on the title screen. Guests and standalone files play for a local score.

COP and the six rides each have a [spoken story](pieces/rail-radio.mjs). At 16 seconds the voice reacts to your progress. A perfect run unlocks a third ending. In COP, tag at least 18 drones to get the train home or all 24 for the perfect ending. Each cartridge carries its own voice and effects. Older players keep the captions and tones.

The [camera and hit test](pieces/rail-rules.mjs) share a world-space point on each model. The [renderer](pieces/rail-stage.mjs) clips faces at the near plane and tests inverse depth at each pixel. It keeps only nearby sections of the track and reuses a single colour and depth buffer for the pool previews.

The focused stone runs its `.oskie` in the opaque player. The server issues a private run ID tied to the account and seat or drone. It replays timed shots against the [shared rules](pieces/rail-rules.mjs) and labels the result `server-replayed`. A stale ID or a seat change cannot transfer a score. COP, Bell Garden, Island Crisis and custom cartridges share a file loader and picture stream.

When a viewer’s connection fills up, the server keeps only the newest update per ride and sends the waiting screens in turn. Scores and exits go through immediately.

The six rides share one preview canvas. Only the visible title draws. Outside the [view cone](screen-lod.mjs), a moving preview keeps the latest state without drawing or uploading pixels. Focused and mirrored cameras can draw every frame. Returning to the rides fetches their latest scores.

```sh
node --test rax/test/rail-*.test.mjs
node --test rax/test/drift-carts.test.mjs
RAX_CHROME_CHANNEL=chrome RAX_FULL_RACE=1 node rax/test/drift-carts-browser.mjs
RAX_ALL_RAIL_FRAMES=1 node --test rax/test/rail-worlds.test.mjs
RAX_CHROME_CHANNEL=chrome node rax/test/rail-arcade-browser.mjs
RAX_CHROME_CHANNEL=chrome node rax/test/rail-entry-browser.mjs
```

Rax requests one picture per draw while you play. The sandbox keeps one render in flight and skips obsolete requests if it falls behind. Keep game rules, input and sound in `sim(api)`, which runs at 60 Hz. To show motion between steps on faster displays, save the previous pose in `sim` and mix it with the current pose in `paint(api, alpha = 1)`. Use `previous + (current - previous) * alpha`. See [Bell Garden's camera and walk](../aesel/media/oskie/bell-garden.oskie.mjs).

A worker draws the 256 × 256 stone. For 3D games it tests depth at four samples per pixel and tries WebGL if faces cover the screen many times per frame. An engine game that needs the DOM at startup gets one retry in the sandboxed frame.

The file stays in the player's sandbox. Other players receive pictures and spatial sound cues. Viewers within seven metres and cameras following the screen can receive up to 60 pictures per second. Distant views get up to 10. With nobody watching, the player sends a still about every 600 ms. The stream targets a 256 KiB/s upload budget. Each picture fits one 8 KiB room message. Flat artwork can keep full RGB. Busier scenes use a palette or a smaller grid. A slow connection skips frames.

The panel plays `ac-game-1` and self-contained `oskiewar-1` games. Oskiewar games need the [installed engine](../docs/private-products.md#local-work). Overlays that depend on the external fight script need the standalone player.

```sh
node rax/test/cop-browser.mjs              # mouse, touch, keys, controller and replay
RAX_ISLAND=1 node rax/test/cop-browser.mjs # Island Crisis cartridge
node rax/test/oskie-timing-browser.mjs     # 30 to 144 Hz, input and slow frames
node rax/test/oskie-panel-browser.mjs      # Bell Garden, file changes and recovery
node rax/test/oskie-webgpu-browser.mjs     # WebGPU screen
node rax/test/oskie-share-browser.mjs      # pictures and sound in a second browser
node rax/test/oskie-spectator-browser.mjs  # mirror, gold eye and live camera
node rax/test/mirror-hint-browser.mjs      # Just watching, Q and hold-release Y
node rax/test/touch-mirror-browser.mjs     # take control from a mirrored phone
```

For a hardware run with Chrome installed, use `RAX_CHROME_CHANNEL=chrome node rax/test/oskie-spectator-browser.mjs`. Compare the wall texture updates with Rax draws on each screen. The guest also reports incoming pictures per second and bandwidth.

The server also serves the guide at `/manual.json`. At the AC prompt, type
`raxdocs` for the guide alongside the live map and tape archive.

In the Origin bowl, the signed-in keeper can type `/episode roll` in room chat to film *Again!*, a 29-second scene with a skater, a coach and one camera drone. Spectators share the bowl with the cast. Open **Camera OS** on the wrist to watch or record. Use `/episode replay <take-id>` to revisit the take or `/episode slow <take-id>` to see the flip in slow motion. The server needs a state directory to keep the recording.

For bunny-hop practice, start a standalone server with `RAX_DEBUG_CLOCK=1 npm run rax`.
Press Tab on foot, choose **time** on the wrist, then select 1×, ½×, ¼×, or ⅛×.
Backquote shows the physics overlay. With the overlay up, Shift+backslash also cycles the speed.
Everyone connected to that server shares the speed. Physics still advances in 1/60-second steps.
On foot, the chart shows ground contact, horizontal and vertical speed, ticks since takeoff through landing,
and horizontal speed gained over the hop. The last hop stays up until the next takeoff.
Press B or D-pad left while swimming at the surface to skim across the flooded bowl. Hold B as you jump over the rail to catch the swell outside. Press again to swim, or jump off with Space.
See the [IO decree and device layouts](https://rax.ac/io) for the full controls.

Walk or run onto a free skateboard. Hold S or pull back to brake, then roll backward. Press Space, click L3 or tap the pal above the empty board to jump off with your momentum. Press keyboard B or controller Y to step aside.
To ollie, tap S twice or flick W then S or S then W within 0.25 seconds. The same flicks work on the stick. Controller A also ollies.
For hops and skating, blue traces the last second of travel. The forecast shows half a second of rolling or up to one second of flight with your current input. Crossbars mark 0.2 seconds.
The pink line follows the front truck and the blue line follows the rear. The white line shows the surface normal.
The landing ring and signed crosshair readout show the projected horizontal speed change since takeoff.
Green gains speed, orange stays within 0.05 m/s, and red loses speed. Camera look, frame timing, and network latency use real time.

In Raxball, Backquote shows the last second of ball travel in blue and the next second in green, with crossbars every 0.2 seconds. A dashed ring marks kicking range on a nearby resting ball. If your current stride would reach the ball within 0.4 seconds, the ring turns orange at the predicted contact. The shot stays orange until the room confirms it. A pink wire ball marks the latest server position when it separates from the picture. The forecast includes the bank and water. Other players can still intercept.

In Raxette, Backquote shows both hands on the same 60 Hz timing scale. The colored part of a bar is windup, green is the contact tick or guard window, and gray is recovery. The cursor is amber until the room confirms your input, then white. The pink dot underneath shows the latest room sample. The arcs show reach and facing for the selected move. Green brackets mean the visible rival passes the contact checks. A parry checks facing alone.

The microphone starts off. Only signed-in **@jeffrey** sees the control beside the portrait. Press **M** or tap the mic to start private live captions. Press or tap again to stop. Hiding Rax, disconnecting, signing out or switching accounts stops capture and discards unfinished requests. Returning leaves the mic off.

Captions stay on the device and out of chat. The site and app use the browser’s installed English speech pack when available. Otherwise the browser downloads and caches a [Vosk English model](https://alphacephei.com/vosk/models) (about 40 MB) on first use. Wait for the loading hint to clear before speaking.

For hands-free Aesel requests, enter `/voice on` or `/voice local`, then start the mic. Say “Aesel” followed by a request and pause to save the request and its audio privately. `/voice cloud` opts into the browser’s speech service for requests. `/voice captions` selects private captions. `/voice off` stops capture. Each new session defaults to private captions.

Every binding and every number that defines the feel is laid down in
[INPUT.md](INPUT.md), The Rax IO Decree; the notes here are a summary of it.

**[Gold eye](INPUT.md#gold-eye-spectator-controls).** Outside TV mode, tap or click the world, press V, or tap Y on a controller to change view. Cycle through orbit, each player's view from behind, and an overview of the bowl.

Face the head carved into the northeast bowl wall between the mirror and the radio. With empty hands, click, tap, press F or squeeze RT when it turns red. Three reels pick one shared wave of Flying Heads. During the three-second spin, follow the gold arrows to a gun at any of six wall openings. Walk up or reach with F, E or RT. Each hatch refills during the fight. Pink arrows point out the heads. Clear all three or lose the whole team and the bowl returns to practice. Press the stone again to roll a new round.

WASD moves at full speed. Hold Alt (Option on Mac) while moving to walk. On foot, tap B to toggle duck or hold B still for 550 ms to sit. Hold C, Shift, Left Ctrl or the touch Duck button to duck and release to stand. On a skateboard hold B, Shift or Duck. Hold C with WASD in the air or while swimming to flip. Keep holding to link turns. The mouse aims, the left button
uses or fires the thing in hand, and the right button, held, is the zoom (as Z is; the wheel
zooms and stays). Space jumps, once a press. Caps Lock tracks the nearest eligible target until switched off. F or E
enters a screen or uses the item in hand. Press X to drop an item or board. G opens
the build prompt, T opens chat, Tab opens the wrist radio, $ opens build history, the wheel controls camera distance. Escape returns to the prompt.
Click again to resume. No mouse is needed: a control key engages the keyboard without capturing
the pointer, and the arrow keys turn and tilt. The opening guide lasts 14 seconds. Pause for 2.5 seconds to see the movement controls again. Afterward, using a key, stick, trigger or button shows its action at the lower right. Simultaneous actions stack, held controls stay lit and released taps linger for 850 ms.
Handles float above players. The 24×24 portrait above your handle comes from
your character model. Each view keeps up to 32 sprites in memory across rooms,
keyed by handle, palette and headphones. Expressions and damage stay live.

@jeffrey wears a loose cream T-shirt and indigo shorts. Whistlegraph’s
Factory is on the front and the Rax invite is on the back. The hem trails
a run and lifts over bent knees. [Clothing](clothing.mjs) follows the
player’s handle and leaves movement and collision unchanged.

**Face puppet.** With a seat, press **K** to start or stop the camera. Keep
both shoulders in view. The puppet at the lower right follows your eyes,
mouth, head and shoulders. Tap it to stop. Hiding Rax or disconnecting stops
capture too. Near the trampoline, **K** normally controls the announcer.
Opening a facecam address, choosing a sharing mode or running the puppet
gives the camera priority. You can always use `/facecam` there.

Enter `rax facecam` at the AC prompt or visit `/~facecam` to preview the
animation before turning on the camera. Tap **start cam** or **go live** to begin.
`/~facecam:jeffrey` previews @jeffrey’s public colors, hair and tee on your local
puppet. Your seat and identity stay the same. In chat, use `/facecam` to
toggle, `/facecam off` to stop or `/facecam preview` for the animation.

**Share with spectators.** K starts privately by default. While signed in,
enter `/facecam public` in chat to share your active puppet and make **K**
go live each time. Rax remembers that choice for your handle in this browser.
If the camera is off, it stays off until you start it. Use `/facecam private`
to stop sharing and reset the default. For one session, `/facecam live`
starts sharing and `/facecam on` tracks privately. Press **K** again to stop both.

**LIVE** appears over your puppet while sharing. Spectators in the same room,
including the TV title, attract mode and a running stream camera, see the
puppet labeled with your own handle. If several players share, the camera
prefers the player it follows. A broadcast can be recorded by its viewers.
Sharing ends when you hide Rax, leave the room or lose your seat.
Ranked rounds block sharing.

Use HTTPS or localhost. Close other camera previews if the device is busy.
After permission, the browser loads MediaPipe from jsDelivr and the face
and pose models from Google Storage. Tracking runs locally without a
microphone. Only live sharing sends the 15 animation controls. Camera
frames and landmarks stay on the device. Rax leaves the controls out
of snapshots and replays.

A compact room list and connection meter are
rendered in the engine, with no DOM overlays. The aim point sits at the ray's
impact in the world. The canvas retains an accessible control description.
The renderer follows canvas resizes, adapts portrait camera framing and draws
without antialiasing. Solid triangle faces, geometric bitmap letters and pixelated canvas
scaling keep the pixel edges sharp. Resizing is supported.

In Origin, walk up to the Freaky Flowers lettering on the south wall with empty hands.
[FF 0, *Title Sign*](https://aesthetic.computer/ff~0) marks the start.
Click, tap, press F or squeeze RT to wake one random flower from all 128.
Everyone in the bowl fights the same flower. The person who presses the stone
draws from flowers they haven't fought yet, then from those they haven't beaten.
Once they've beaten all 128, every flower is back in the draw.
The stone turns you toward the flower and gives each player without a saber a flower SMG.
The FF card shows the flower's number and name through the end of the fight.
Each flower greets you, inhales before a shot and screams as the seeds fly.
The techno beat and dome lights follow your character’s pulse. Sprinting, firing
and getting hurt push the tempo up. The flowers start at 112–142 BPM and can reach 176.

Shoot the three outer parts in any order, then the face, then the stem.
Tab tracks exposed parts.
Sidestep when the mouth glows orange. The eyes follow you, but the shot goes
where you were at the warning. In water, swim sideways for half a second.
FF 5 adds a shot on one flank. FF 9 fires a three-way spread. From FF 13 on,
listen for a shorter second inhale. Breaking the face puts out all flying seeds.

With a @handle, the stone keeps a private record of each flower you fought and beat.
Starting or joining at the stone counts as a fight. So does landing a hit with a
loaner. Stay in the fight until the stem breaks to earn the win together.
Look at the stone between fights to see your record. The grid starts with FF 1
in the upper left and runs 16 across. Mint marks a fight and gold marks a win.

Each win returns your gear and restores one hit of health. Press the stone
again for a new draw after the flower falls.
The fights get harder through [FF 16, *Snack Back*](https://aesthetic.computer/ff~16).
The remaining flowers keep its health, damage and firing pace.
Press X to sit out and get your previous item back. Only players holding a flower
gun take fireball damage. Press the same stone to join late or come back in.
If the team falls, the stone is ready for another draw.
A minute without a hit ends an idle fight.

The [stroke selections](bin/flower-strokes.mjs) isolate each flower from its Wand scene.
Run `node rax/bin/bake-flowers.mjs` from the repository root to rebuild the meshes.
The little plants around the roots replay strokes from the original Wand recordings.
Rebuild those paths with `node rax/bin/bake-flower-seeds.mjs`.

In Origin, walk to the butterfly by the north mirror or the campfire on the southwest bank. Click, tap, press F or squeeze RT.
The wall maps the steps of the current Whistlegraph clockwise from the lower left.
Each face marks a player. Only occupied steps and their strokes light up.
Copper marks show past landings. The number records the highest step reached this round.
In *Sad Campfire*, jump up a spiral of 32 fixed singing pads above the bowl.
The first person to land on the top step gets the torch.
The drawing and current syllable appear above the route. Spectators can follow the same score.
Campfire’s charred pads carry the gold lettering from Alex’s recording.
The drawing saves your landings in gold, even after a fall. Skip a pad and its stroke stays
empty until you go back for it.
At the summit everyone sees the winner's drawing.

In *Butterfly Cosplayer*, jump to your right and follow the arrows up 20 steps to the crystal at 27.2 metres.
Jump over the lip to land on the moss. The sides and underside follow the moving petals and star points.
Release movement to brake. Each stone lights up underneath and holds a note while you stand on it.
Stand on different stones together to play chords. The flower pads give way to smaller,
faster shards. You catch the rim with both hands when you walk off a stone, run into its
side or fall within 60 cm of its edge. Hold Duck to fall past it.
You have 2.2 seconds to pull up. Hold Jump for 0.45 seconds to fill the bar or press Duck to drop.
A long fall starts with a yelp. A lower pad can catch you. Fall onto the red spikes on the
pool bottom and you gib. People walking below can watch the lights safely.
The first person to land on the crystal stone wins. The spikes sink immediately.
After 2.4 seconds the spiral folds from the top down. The stone panel in the bank opens
and launches a pair of wings into the bowl. Walk or swim over and press F, click, tap or squeeze
RT to take them. Press Jump in the air to flap or hold it to glide.
Once the panel closes, either stone can start a new round.
If everyone leaves before the summit, a shared 30-second countdown starts.
Land on a stone or grab a rim to cancel it. At zero the spiral folds away from the top down. The same song waits for another try.

The climbs follow [Butterfly Cosplayer](https://whistlegraph.org/imab) and [Sad Campfire](https://whistlegraph.org/fire). [Lately When I Fly](https://whistlegraph.org/l8ly) marks the Rax Ball hatch and ball.

Walk up to the RAX BALL dispenser in the courtyard to roll out a ball. Step away
and return for another. Everyone nearby can kick the balls across park boundaries.

The east side inside the plaza lobby has stairs marked B1. Walk down into the basement or take the elevator down from G. Tap the car’s up or down arrow once per floor, or hold it to scroll. Hold for two seconds for the roof or B1. The car departs after a short pause. Jump through an open tower window to the block below. B1 opens onto the inner sea beneath the planet’s surface. Jump from the scaffold or take the dock stairs to the water. Look down while swimming to dive. Tap Y or jump beside a rowboat to board. Either control also dismounts at sea.

**Quest.** Open Rax from the prompt in Quest Browser. Tap the bottom-right pixel goggles marked **VR** for full immersion or **MR** for passthrough. Select or draw a Roomscale boundary on your Quest before entering MR. Rax uses the play area reported by the headset for both drone and character tracking. In MR, the sky opens onto your room and the world draws at 66% opacity. Buttons appear for the modes your browser offers. Allow hand tracking to touch and drag AC screens with your fingertips. Pinch your left thumb and middle finger together away from a screen to move where you’re looking, then release to stop. With Touch controllers, move with the left stick, snap-turn with the right, jump with A on foot, and point and squeeze the trigger to press a screen. End the session from the headset menu to return to Rax.

**Touch.** Drag the left stick to move. Swipe on the right to look, even before you start walking. Lift to stop. Tap Jump with the right thumb and land on someone to bop them. Use the hand above Jump to pick up or use an item. With a gun, hold Fire and drag to aim. Touch or drag directly on a screen. Each finger controls its own contact, so you can hold one note on a kiosk while sliding another. Tap the global x,y,z coordinates at the upper left to return to the prompt.

The courtyard Notepat is one instrument for the lobby. Touch its keys, or aim at it and press F to play from your keyboard. Press Escape to step away. Other players see the same screen and hear the chord from the board. Joining mid-note picks up the held notes. The server remembers the instrument, octave and layout across restarts.

**Controller.** Tap Y beside a free vehicle to board it, or tap Y while riding to get off. In the bowl, tap Y with empty hands away from vehicles to build. When eligible, hold Y for 0.7 seconds and release to switch between your body and drone. Hold Y and push the left stick up to bring the camera closer or down to back out. D-pad left and keyboard B also board or leave a vehicle. A jumps. Squeeze LT to zoom up to 2.5×. Screens sharpen and objects gain detail as they would if you walked closer. A drone enters an aimed screen with X or keyboard F.
Aim at a display on foot and tap RB to enter. Elsewhere, tap RB to toggle auto-lock. Hold RB for 180 ms to acquire a nearby enemy. The right stick moves the reticle within
the selected target. Releasing the stick leaves it in place. While focused on a screen, tilt the left stick to look around and release it to recenter the view. Click the stick to toggle an extra 2× zoom. It combines with LT for up to 5× and resets when you leave the screen. RT presses or holds
at the reticle on kiosks, KidLisp screens, and the elevator keypad. D-pad left/right cycles targets or moves between screens. On the east-side tabletop radio, D-pad up/down selects a station and A or RT tunes it for the room. B or RB leaves a screen. With an object locked on foot, B tapped lets the lock go and B held (0.6 s, with a meter) removes it.
RT uses the item in hand, including a poke; a gun's trigger breaks at 0.62 of its travel and
resets at 0.30. Press X to drop an item or board. Hold RT and press X to throw an item. Tap Start for wrist history or hold it for 0.7 s to return to the prompt. D-pad right also opens wrist history when there is no lock. In the elevator, D-pad up/down selects a floor. With View held, D-pad up/down changes picture density. WebGPU starts with world glass on. It sharpens the center and softens the edges. Faint floaters drift after a turn, most visibly against bright sky or water. Reduced motion keeps them still. The HUD stays sharp. Double-tap View or press Shift+P to toggle it. Hold View alone for 600 ms and release to toggle fullscreen. A tap steps camera distance in third person and toggles fullscreen elsewhere.
Push the left stick to the rim to sprint. Tilt the left stick and click L3 to dash on foot. On a skateboard L3 jumps off. R3 also acts as A. Hold both sticks in for 600 ms to toggle debug. Tap LB on foot to raise or lower your left wrist. Typing on
a keyboard in the touch-opened ring hands the prompt over to the keyboard.

Aim a drone at another drone in the same room and press **B** on the keyboard or gamepad. You can also hold RB to target a nearby drone when no enemy is in reach, then press B. Your camera warps behind the other pilot, or beside it if that space is occupied, and takes its heading and pitch. Each pilot keeps control of their own drone. If the target leaves during the warp, you stay put. Aim into open space with no lock and press B to warp home.

A signed-in drone can take its handle’s body from another room with a Y hold, Q, or a tap on its own handle. The drone joins the body where it stands. After 25 idle seconds, a guest drone frames the room’s players and enemies. Moving or looking returns control. On foot, the camera stays where you put it.

Screen focus fits the panel between occupied HUD rectangles. Debug outlines the HUD in cyan and the screen frame in yellow. A cyan grid marks each server-reported link to a neighbouring room. The edge you cross turns amber during the handoff. Add `?seams=0` to hide it.

**Live dev strip:** set `RAX_DEV_LOG` to the transcript of the agent editing
the game (a Claude Code or Codex `.jsonl`) and the server shows that agent's
latest note and tool call along the top of the view. It only appears in the
rooms named by `RAX_DEV_LOG_ROOMS` (default `studio`). Home paths, keys and
long tokens are redacted on the server before anything is sent.

Share the page URL to invite another player. Use `~your-room` after the address
(`rax.ac/~your-room`) for a separate room; a place in the world is never in the address; there is no weapon selection. A localhost invite works only on the same
machine. The corner join code is retired for now, ahead of rax joining the AC
homepage. Guests keep their generated name across rooms and may start five
builds a day. Signed-in players spend their own braincells.

The optional `/people?actions=1` feed lists players in Raxbowl, its window
destinations and the Gib Shop. Each guest keeps the same numbered key while
traveling. The roster and recent actions include the guest’s public name
once assigned. Protected matches withhold the feed.

Open two live clients side by side in one desktop window:

```sh
npm run rax:rig
```

This runs the Electron AC app's dedicated test mode against production. Each
pane has its own renderer and persistent player identity, and both join one newly
generated room. Click a pane to control it; Escape releases the mouse so you
can click the other. Scroll to adjust that client's camera. The native Test menu
reloads both clients (Cmd-R) or focuses the left/right client (Cmd-1/Cmd-2).
Closing the window disconnects both clients and exits the test app.
Slab tiles the pair as one window with Cmd-Option-T; Cmd-Option-arrow moves
focus between the rig and neighboring tiles. Both clients resize within it.

To test local code, run `npm run rax` in another terminal and launch with
`RAX_URL=http://127.0.0.1:8787/ npm run rax:rig`. The rig uses the Mac's existing AC session to identify players. No debug port
or analytics is enabled by the normal rig launch. The desktop app source also
includes File → Rax Test Rig; installed releases need a rebuild to get it.

For a LAN session, run `HOST=0.0.0.0 npm run rax` and use the host's LAN address
on both machines. `PORT` overrides 8787.

## Raxbox

Run `npm run raxbox` and open [Raxbox](http://127.0.0.1:60313/).
Pass a KidLisp object with `npm run raxbox -- path/to/model.lisp`.
The local RAX server also runs the mode at `/~raxbox`. Press 1–4 to
switch scenes, Tab for tools, E to edit and P to save a clean frame.
The controls share the RAX renderer. Edits stay in the tab until you download
a copy. No account, game session or publishing service is involved.

- **Studio** opens [Bubblegum](examples/goo.lisp), [Hermit](examples/hermit.lisp)
  or [Blocks](examples/blocks.lisp) in a Cornell box with approximate wall
  lighting and contact shadows. Drag to turn, scroll to zoom and press R
  to reset. T toggles the turntable, F expands the view and Space pauses.
- **Walk** uses WASD, drag or arrow keys to look, and Space to jump.
  Drop balls to test the model’s per-part collision boxes.
- **Bench** warms up for one second and runs a six-second camera pass.
  Save results to compare frame intervals, resolution and renderer settings.
- **[Dye pool](http://127.0.0.1:60313/~pool)** previews the Raxbowl water
  shader. Pick a CSS color and press Spout or Drain to jump to that event.
  Press Dip to surface with dyed drops on the lens. Enable sound for the
  bell and the drain. Each 60-second cycle reaches
  full depth at 12 seconds, holds for 30, and drains from 42 to 58 seconds.
  Every player sees the same color for a given cycle.

## botbop

**aesthetic.computer/botbop** opens it: the prompt's `botbop`, which drops the
paper into rax's arena. `botbop~name` is an arena of its own, and `rax~room`
reaches any room; the address bar follows you as you move. (Inside, the guest is
still loaded as `/rax/?room=…`; that is transport, never written to an address bar.)

Land on a head. Coming down onto another player's crown bops them and bounces
you. The rule (`bop.mjs`, run by the server in `match.mjs`) holds in every room;
the arena is a side-on stage where bodies keep to one plane, ledges are jumped
through from below and stood on from above, play never stops for a countdown,
and a bopped player is set down again a second later somewhere else.

Five drones walk the floor and the lower ledges: dumb robots, not bots. Landing
on one is a bop; another rolls out three seconds later.

The score sits top centre. Chain bops without touching down for a combo. The
first earns 1, the second 2, the third 3. The combo reads `+6 x3` just above
the centre of the screen. Land to bank it. Get bopped in the air and you lose it.

Up (W, the up arrow, space, the stick) jumps and down ducks: on a ledge it drops
through, in the air it dives, on the ground the head sits lower and is harder to
land on. The left and right arrows walk as A and D do. `` ` `` shows the hitboxes:
bodies in green, the band a stomper's feet must fall through in pink, drones in
cyan, your feet in yellow, and a line of numbers.

A room like this is a **scheme** (`schemes.mjs`; the word for a thing to play in rax, the written form of it: one playing of a scheme is a run, or a match): one object naming its ledges,
its camera (botbop's frames whoever is near enough to bop), its own legend, and
the parts of rax's interface it does without (the reticle, the portrait, the
floor aim, the build hint). Add a scheme there and the client and view follow.

## Game

- **Rockets:** 100 HP, lethal direct hits, distance-based splash with cover
  occlusion, self-damage and rocket-jump impulse; 0.7-second firing interval.
- **Map:** 36 × 36 m, two mirrored cover blocks, opposite spawns, open center.
  No platforms yet. Coral and blue identify the two seats.
- **Camera:** both views aim from the same eye ray. The chase camera retracts
  at walls. Third person still reveals more around corners; ranked camera rules
  need a decision before competitive play.

`arena.mjs` supplies the movement lineage through the existing pure `pmove`
module. Both client and server call the same wrapper and configuration here.
`1v1.mjs` and `dumduel.mjs` are earlier AC precedents; Oskiewar supplies the
compact rax/rematch influence. This project contains no copied private
Oskiewar implementation and does not modify those games.

## Network contract

The local Node server owns movement, hit detection, health, scores, respawns and
match phases. Connections receive seat identities; messages cannot choose a
victim, claim a hit, supply a position or choose their simulation delta.

| Mechanism | Scaffold behavior |
| --- | --- |
| Simulation | 60 Hz, fixed 1/60-second movement step |
| Snapshots | 60 Hz, full state, sequence acknowledgements |
| Prediction | Immediate local simulation; reset to authority and replay unacknowledged input |
| Presentation | Interpolate consecutive local ticks at display rate; ease small reconciliation offsets over 70 ms; mouse aim stays immediate |
| Input delivery | Every command once, in order, in batches of twelve; what a slow link held back goes when it clears |
| Server time budget | One command per tick of the player's own time; late commands run in the order sent, up to `HORIZON` (four seconds) |
| Remote rendering | Playback clock six ticks behind the newest snapshot, further on a link that delivers in clumps (up to 36); rate adjusts; freeze on starvation |
| Rockets | Authoritative swept collision and splash; no projectile rewind |
| Arrivals and departures | Never move or stop anyone already in the room; the score clears when one player is left |
| Between rooms | The body keeps walking by its own commands; the next room runs them when it seats it |
| Stalls | Prediction runs `HORIZON` commands ahead of the last acknowledgement, then waits |
| Transport | Ordered WebSocket for the full game stream. Optional unordered WebRTC/UDP for movement input, local-player reconciliation, confirmed ball kicks, stops, Raxball flight, and Obby landings and lifts. Ball and pad updates carry a world tick so late copies cannot rewind playback. |
| Obby | Local movement drives the clang, light, stroke and release. The server checks every step in an input batch, shares each impact with the room and awards the summit. Run `node rax/test/obby-latency-browser.mjs` with Chrome and the server’s WebRTC dependency to test delayed, duplicate and lost packets. |

Keep the page open through a Wi-Fi outage. After three seconds without a
room snapshot, Rax shows the connection status over the last view. After
six seconds it replaces the silent socket. A new socket has ten seconds
to deliver its first snapshot. Retries continue until the room responds
or the player leaves. Returning to the page or coming online prompts an
immediate check.

**Internet** reports whether the browser is offline or can reach an AC
service or the asset CDN. **AC** shows the response time of AC's health
endpoint. “No reply” means the check was inconclusive. Only a fresh room
snapshot clears the reconnecting screen.

Run `node rax/test/reconnect-browser.mjs` for a paired FF1 session in
Chromium. Set `RAX_OUTAGE_MS=660000` to stay offline past the position limit.

A living player keeps their position and facing through a normal reset.
After a disconnect or deploy, the server restores the same verified account
in the same room for up to ten minutes. Guest rooms use the issued guest
token. A missing platform can put the player on the floor below. Blocked
positions, deaths, deliberate exits and modes with assigned spawns use
the normal spawn. The browser uses its last view while it waits for the
server. Only server positions can enter `rejoin-positions.json`.

Each game WebSocket receives full JSON at 60 Hz. Snapshot and ball frames
under 8 KiB bypass deflate so they don't queue behind compression work.
With `permessage-deflate`, larger snapshots and ball updates can reuse
recent frames. Only these and large public paint and chalk updates enter the
compression history. Private replies bypass compression. Incoming messages
use independent dictionaries. Reconnecting starts fresh. Clients can request
`server_no_context_takeover` or decline compression.

Run `node --test rax/test/snapshot-compression.test.mjs` to compare socket
bytes, check identical snapshots in all three modes and verify movement acknowledgements.

Run `node rax/test/load-rocket.mjs` to compare compression with two players
and two spectators on loopback. Each pass runs for 15 seconds. The four
values for each timing or size are the median, p95, p99 and maximum.

### Automatic game socket switching

Rax and Aesthetic Computer pages try `wss://ca.rax.ac/rax/play` first.
The page and assets still use Cloudflare. If the socket fails to open
within four seconds, the next attempt uses the page's usual edge route.
Deploy the `ca.rax.ac` origin allowlist in `lith/Caddyfile` before the
client. Only a server advertising `routeProbe: 1` receives route checks.

During active play, two seconds of at least 900 ms of extra snapshot delay
or sustained slow pings trigger a check. The alternate WebSocket uses the
`rax-route-v1` subprotocol, sends no room or account parameters and takes
no seat. Both echoes must beat half the observed delay and 450 ms. If the
game is still slow, the page holds the view while it reconnects and signs
back in. A verified player can reclaim the same seat before the original
socket closes. Live competitive rounds, duel participants, trainees and
one-visit phone sign-ins skip voluntary switches. Measured switches have
a 30-second cooldown. A dead connection can still time out and retry the
other path.

`node rax/wire-cli.mjs` shows `direct` or `edge` and marks the next
session after a measured switch with `rerouted`. To test on loopback
with Chrome, run `node rax/test/direct-browser.mjs` and then
`RAX_TEST_EDGE_FIRST=1 RAX_TEST_PING_ONLY=1 node rax/test/direct-browser.mjs`.

### Racing paths to Origin

Deploy the updated satellite code first. For Miami, point the DNS-only
`mia.rax.ac` record at the host, then run
`rax/satellite/deploy.sh <host> mia.rax.ac mia`. Check the revision and
protocol at `https://mia.rax.ac/rax/health` before advertising the route.
On Origin, `RAX_RTC=1` and `RAX_RACE_HOSTS=kc.rax.ac,mia.rax.ac` offer
Kansas City and Miami. New Jersey (`nj.rax.ac`) and Amsterdam (`ams.rax.ac`)
are also supported. Remove a host from the list to withdraw its route.
An empty list disables racing. A satellite
accepts the dedicated `/rax/link?race=1` stream from its configured home
addresses. Its normal rooms and world link continue separately.

A visible, seated Origin page opens `/rax/race` on each offered host and
returns a single-use socket ID through its primary connection. A new seat
or room revokes the binding. Only shared Origin snapshots up to 16 KiB
and sequenced input race. The first newer tick wins. The same simulation
consumes each command once. Auth, chat, private views, scores and other game
events stay on the primary connection. Losing the primary still requires
a normal reconnect.

After 60 consecutive arrivals over 30 ms behind, the browser asks the relay
for one snapshot in 30. An arrival within 10 ms of the winner restores full
rate. A 75 ms break in snapshots also wakes the relays during play.
A growing input backlog can trigger repair even while sampling.
`window.raxRoutes()` shows which path delivered each new tick first,
with cumulative counts and winning leads for the current seat.

`npm run rax:wire -- 15` compares each relay with the ordered WebSocket
over the last 15 minutes. `GET /wire` returns `relays` for the whole
window and for each reporting page. Each five-second row adds only
configured relay names, counts and timing. A pair counts when its second
copy arrives, even across a report boundary. Changing seats or hiding the
page clears pending comparisons.

| Field | Meaning |
| --- | --- |
| `received`, `sampled` | Unique relay snapshots and how many arrived while sampling at reduced rate |
| `first` | New ticks this relay delivered first across all paths, including UDP |
| `beats`, `paired`, `beatPct` | Relay arrivals strictly earlier than the ordered copy, matched ticks, and the percentage won. Both relays can beat the same ordered copy. |
| `meanLeadMs`, `maxLeadMs` | Average and largest lead on wins, in milliseconds. Raw rows store the sum as `leadMs`. |

The rate is null without pairs and the leads are null without wins.
These timings measure snapshot delivery. Ping measures a round trip.

Run `node --test rax/test/route-race.test.mjs` for two relays, a primary
stall, reordered commands, recovery and seat revocation.

### Local first

This is the rule every change to movement, rooms and the network is checked
against: **your own body answers your own keys on the same frame, whatever the
link is doing.** The world arrives when it arrives; you never wait for it.

1. **A key moves the body at once.** Input is run locally the tick it is
   read. Nothing a server says is needed first.
2. **The server ends where you predicted.** It runs your commands, all of
   them, in the order sent, however late they come (to `HORIZON`). A
   correction is a bug to find, not a cost of latency: `?debug` counts them,
   and on a clean link the count is zero.
3. **Nothing else moves you.** Someone arriving, someone leaving, a round
   starting next to you, a reload of your own page: none of them sets your
   body down somewhere else or takes your keys away.
4. **A join in the world is not a stop.** Crossing a block or entering a
   door changes rooms under a body that is still walking: keys stay down,
   speed carries over, and the commands given on the way are run on arrival.
5. **Others glide.** Remote bodies are drawn from the past, far enough back
   that the next snapshot is always already here; the delay widens on a
   clumpy link instead of the picture stopping and jumping.
6. **When it must give out, it holds still and says so.** Past `HORIZON`
   the body waits where it is (never rubber-bands) and the status line reads
   CONNECTION STALLED.

`test/presentation.test.mjs` and `test/pods.test.mjs` hold a test for each of
2 to 5; a change that breaks one is breaking the rule.

`world.mjs` is shared geometry/movement; `net.mjs` is validation/reconciliation;
`match.mjs` is the transport-independent match; `server.mjs` supplies rooms,
WebSockets and an explicit static-file allowlist. `client.mjs` handles input and
network state; `view.mjs` draws through Oskiewar's shared scene contract (`xbox/live/scene3d.mjs`).
The eye and the bank mirror each keep their own GPU geometry and depth buffer.
Both reuse the stone mesh and update posed swimmers in place. The translucent
water draws after the swimmers in both views.
Rax tries WebGPU, then WebGL 2. If both fail, a 2D canvas draws the same
projected world and HUD with a software depth buffer and textured triangles.
The software path uses a lower resolution and omits shadows and some lens effects.

The world dims around Los Angeles midnight. Lights under the coping spill onto the bowl floor. After sunset the bank's game stones and its three screens light up one by one as LED signs (`neon.mjs`): each stone's picture becomes a matrix of lit dots on a faint lightbox in front of the carving, a ring of bulbs chases round its edge, and a tube of coloured light runs along the ring. A sign flickers for a second when it strikes. A pressed or sliding stone carries its sign. By day nothing changes, and reduced motion holds the ring still. Both GPU renderers draw extra samples in the middle of the view and soften motion toward the edges. The center resolution scales down under load. The HUD and in-world screens keep their own pixels.

`raxball-playback.mjs` previews a local kick using the same contact, bank and water physics as the room. The room owns possession and scoring. An unfinished serve or ball in play pauses when the room empties. The room checkpoint keeps the ball and its painting across restarts without assigning a former player's kick or points to a new occupant.

Ordinary clock corrections change playback speed by at most 10%. Each footstep samples the visible ball, including corrections. A local kick runs at full speed for 100 ms (50 ms on a delayed link), then eases toward the 250 ms prediction limit. Confirmation blends the shot back onto the room clock. A rejected kick eases back and cannot be kicked again during the correction. The room can mark an open pass clear of the bank and sprinting players. Only the picture of that pass can coast for up to 450 ms.

`presentation.mjs` keeps displayed movement separate from physics. Local position
interpolation adds one simulation tick (16.7 ms) of visual delay. Corrections over
one meter, life changes and match transitions snap immediately; smaller offsets
decay in real time. No smoothed position is sent to the server or used for hits.
Life changes snap only when the body really was set down elsewhere.

`paint.mjs` builds solid-color models and geometry from the shared Oskiewar
5x7 block font. `project.mjs` clips faces at the near plane and projects them
into the shared triangle stream. The GPU hosts add textures, material shading and lens effects.
In first person, two eyes 64 mm apart look at the same point under the
crosshair. Each draws the room with its own depth test, so you can see
around narrow objects. The eyes follow turns and steps at slightly different
rates and settle together. Each looks through its own sunglass lens when
you wear a pair. Rotating the screen changes how much of the frames you see
while preserving their proportions. Look down to see your body past the
soft edges of your nose. Zoom eases back to a single view. Reduced motion
keeps it steady. The HUD draws once and hit detection uses the original
sightline.

The bowl and walkway share a 1472 × 1472 paint texture. The court keeps
its original 36.57 pixels per metre. On each conical band, `bowl-surface.mjs`
maps one metre uphill to the same number of pixels as one metre along
the contour. The steepest band has 36 rows of paint. Flagstones follow
the bend at the coping, and the walkway continues at the same pitch.
Brush sizes and drips use distance along the stone. The raised platforms
keep their own flat 1024 × 1024 map.

Each flagstone in the bowl has a fixed note. Follow a fading trail to
play the same melody again. The low notes start by the trampoline and
climb the banks from G1 to D6, using the wind bells’ G, A, B, D and E.
You hear other players’ steps from the stones they cross.

The glass walkway opposite the bells is a piano. Stand on a key to hold
its note. The letter turns in the glass toward the people looking at it. The number pad on the rail by the bells picks its voice for the
room from the 128 General MIDI instruments: type a number, or step with
`-` and `+`. Spray paint on the walkway to tint the light it casts up onto
you. The glow fades when the last player steps off.

Aim straight up with a spray can and release. Drops fall back onto
the painted pixels. Look up under the shower in first person to catch
a few on your visor. They slide off in under two seconds.

On a busy roof, `bowl-stream.mjs` starts with a 184 × 184 WebP preview. If sharp or the
browser decoder is unavailable, the same grid travels as gzip. Preview
pixels have revision zero and never serve as a base for shared strokes.

The browser downloads 49 possible regions of exact RGBA, starting near
the sight and the player's feet. Interior regions span 6 × 6 tiles. The
outer rows and columns extend to eight tiles. Extra samples that share
an original pixel encode their colour differences together for gzip.
Turning or aiming a brush changes
the next request. Each region has its own cache address and sharpens into
its neighbours. When up to a quarter of a region changes, a single patch
updates the cached pixels.
The socket carries live edits, waves and missing tiles.

On the first start without `bowl-paint-v2.json.gz`, the room converts
`bowl-paint-v1.json.gz` once and leaves the original file intact. Every old
pixel centre keeps its RGBA. A v2 checkpoint, even an empty one after a
scrub, takes precedence. A tab on the preceding build receives a flat
copy until it reloads. Only the surface grid receives edits and saves.

The old grid had about five rows on the steepest band. To break up long
repeats in faded spray, the renderer exchanges matching copies between
nearby points after the exact painting appears. It leaves the original
centres in place. Only the display copy changes. The saved painting,
browser cache and network checks all use the original RGBA.

On reload, `bowl-cache.mjs` reads the last painting from IndexedDB while
the view starts. It verifies each local checksum, then matches the revision
and tile count to the server's region or patch base. A matching
painting needs no HTTP reads. Only confirmed pixels enter the single
cache record, bounded by the atlas size. The record expires after 24 hours.
A scrub clears the surface.

After a server restart, revisions alone cannot identify a painting.
An old flat cache can be converted locally before verification.
The browser checks each region in memory or on disk against the new
server's SHA-256 digest of its tile IDs, revisions and RGBA bytes. The
checkpoint can also supply the base for a patch, so the first small edit
after a restart can travel alone. An open tab can recheck its pixels
even with storage disabled.

For older copies, the server offers a few more patches based on current
tile revisions. Each one covers at least twice as many tiles as the
previous one. The browser requests the smallest patch it can use, then
checks the rebuilt region against the same digest. If that check fails
or no patch fits, it downloads the full region.

The server includes up to five recent wave revisions with the region
list. A returning browser can replay missed waves on a copy of its
confirmed paint. It accepts the result only if every byte in that region
matches the server's digest. A missed brush stroke still needs a download.

During a sky entry or respawn dive, paint lands grain by grain from the
rim to the player's landing spot. The effect is local to the falling view
and follows its altitude even when the whole painting is cached. Reduced
motion skips the drop effect.

New objects use the shared Oskiewar object dialect in `xbox/live/object-lisp.mjs`.
`object-language.mjs` admits a bounded subset, then compiles with that existing
compiler. Retained mesh/sketch handles and placements feed the WebGPU triangle
stream. Static geometry compiles once; animated transforms read shared match time.
This is the object dialect, not the full 2D KidLisp evaluator or a JavaScript sandbox.

No CDN or new dependency install is needed in an installed AC checkout. `ws`
comes from Lith's dependencies (or the root package during local development).
Lith mounts the game at `/rax/`, including `/rax/play` WebSockets and
`/rax/health` for the served protocol/revision. `/rax` redirects while preserving
the room query. This shares AC's HTTPS origin and upgrade router; other WebSocket
routes retain their existing query rules. It is a standalone game entry, not an
AC disk. Deploy committed, pushed `main` with `ac-deploy`, then verify the health
response, browser assets and two-player connection at the public URL.

## Live viewers

When you're signed in with a handle, the top right shows one badge per live
channel. Each number is the current audience on that service. A **LIVE** label means
the service hasn't supplied a count. Zero is a measured audience. The badges disappear when the show ends.

## TikTok LIVE in Origin

The screen controlling @jeffrey’s body shows the camera status below the clock.
Tap the badge or press T and enter `/tiktok` for private controls. Use `/tiktok off` to
stop the automatic camera and keep it paused or `/tiktok on` to resume.
These commands stay out of room chat. They require a connected operator.

With the on-demand RTX camera, play for five seconds to start. Tap Cancel
during that countdown to skip the rental. Keep playing as Rax checks the
relay, prepares the GPU, loads the camera and checks TikTok. The clock counts
elapsed time. Tap the badge to see the estimated compute cost. Cancel also
works during startup and keeps automatic starts paused until you resume.

During preview or LIVE, tap the badge for the camera's fresh frames per
second and game audio status. Slow video and audio gaps also appear while
the controls are closed. A healthy camera can still encounter delays on the
way to a viewer.

Preview shows the time left to confirm in LIVE Center. Tap Center to open it.
Rax checks for a public room every 15 seconds. If it cannot confirm the
stream within two minutes, the camera stops. Releasing GPU means deletion is
pending. If Check GPU bill appears, check the Droplet with the operator.

`test playing` is a rehearsal. `/tiktok center` opens LIVE Center to check the
preview or finish going live. Only a verified public room earns the LIVE label.
If LIVE remains after stopping the camera, end the room in LIVE Center.
`no link` and `unverified` mean Rax cannot confirm the public state.

TikTok comments appear in public Origin chat. `chat in` receives comments.
`chat both` also forwards @jeffrey’s public Rax lines to TikTok.
The operator must explicitly enable sending. The RTX camera receives only.

### A timed show from the game

As @jeffrey in Origin, press T and type `/live` with the channels and the minutes.
The minutes include setup. The show stops at the end of that time.

| Line | Show |
| --- | --- |
| `/live tiktok 30` | TikTok only, for 30 minutes. |
| `/live studio 45` | TikTok, YouTube and Twitch. |
| `/live all 45` | All four channels, with Instagram. |
| `/live check all` | Check the channels and the GPU plan. Rents and publishes nothing. |
| `/live` | Say if a show is on, where, and the time left. |
| `/live off` | Stop the show and release the GPU. |
| `/live connect instagram` | Open Facebook's sign-in in a popup and connect @whistlegraph for Instagram Live. Do this one time, or when `/live check all` fails on Instagram. |

The operator puts on these three sets of channels only. The time is 3 to 120 minutes.
The badge shows the answer. `Switch offline` means the relay's link is down.
`Operator seat offline` means the computer that rents the GPU did not answer.
The lines stay out of room chat. Only the screen that holds @jeffrey's body can send them.

The switch is a third signed connection on `/rax/tv` (`source: "switch"`,
`toolchain/tv/rax-live/live-switch.mjs`). It carries one request at a time and
receives no play signal, count or comment. The browser gets back a state, a reason,
the channels and the seconds left. Run `node --test rax/test/live-switch.test.mjs`.

The sign-in popup lands on `/live-connect` (`live-connect.html`) with a one-time code.
The page gives the code to the game and the game sends it on the switch. The relay
trades it with the Meta app's secret for the Page token
(`toolchain/tv/rax-live/studio-instagram-connect.mjs`). No token reaches a browser.

The operator signs a single-use challenge on `/rax/tv`. The server sends a
play flag once per second and the owner’s pause or resume requests.
Run `node --test rax/test/tiktok-{eye,station}.test.mjs` to check the signed
camera, chat and controls.

### The TV wall

A TV that nobody is signed in to shows the show on its title and in attract
mode. Each live service appears once with its viewer count. The scan-to-join
sign also shows live counts when the bowl is empty.
The latest chat appears below, newest at the foot. Studio accepts TikTok, YouTube, Twitch
and Instagram comments while the signed camera confirms that service is live.
Each Studio comment carries its service's mark. The column is at the
bottom left, beside the title and above the footer, in the same place in both
modes. A line stays for one minute. The column shows six lines at most.

While the page shows the TV title (`titleControls()`), it sends `stream-wall`.
It sends it again on each new socket. The server agrees only for a
signed-out page in Origin with no seat and no `watch=1`, and replies with
`stream-audience`. It sends Studio comments to that page as text only, with
no `lineId` or `voiceId` and no `voiced`. When no seat can hear a comment, the
server renders no voice for it.

The join screen requests only the public counts with `stream-counts`.
The counts come from the signed operator connection on `/rax/tv`. The relay's
`tv-status` reports already carry `studio` counts (`studio-audience.mjs`). The
station keeps the latest counts. It sends `stream-audience` to each wall when
a count changes, and `null` when the operator connection ends. A confirmed channel with
no fresh count displays **LIVE**. A separate signed Instagram reader can
supply that channel while the primary station is connected. It has no
camera controls and cannot replace an existing count.

The stream camera never shows the wall. Each service shows its own chat and
counts. The camera never carries one service's chat to another.

Rax and the relay have no Twitch API credentials. The relay reads the Twitch
count from the public channel page in headless Chrome (`twitchReader`). If it
cannot, it logs `Twitch audience unavailable` once for each show, and the TV
shows a dash. To use the Helix API instead (`GET /helix/streams?user_login=whistlegraph`,
`viewer_count`), get a Twitch app client ID and secret for an app access token.

Run `node --test rax/test/studio-chat.test.mjs` to check the routing. Run
`RAX_CHROME_CHANNEL=chrome node rax/test/stream-wall-browser.mjs` to check the
page. Set `WALL_PREVIEW` to a path prefix to save title and attract screenshots.

## Chat voices

With sound on, room chat plays from each character in order with timed captions. Press the speaker beside a line to replay or stop it.

Only messages from the signed-in @alexf account can use Alex’s voice. With his permission, set `ALEXF_ACCOUNT_ID` and `ALEXF_ELEVENLABS_VOICE_ID` in a private `voices.env` in the Rax state directory, then restart Rax. Without that file Rax reads the same settings from the server environment. The API key stays in the server’s `ELEVENLABS_API_KEY`. Missing settings or a reassigned handle keep the stock voice.

@cheese sings in Jessica’s ElevenLabs voice and @jeffrey sings in his own. AesthetiVox holds the vowels to fit the bowl’s sixteenth notes at 120 BPM, using the same G pentatonic scale as the stones. If the browser can’t sing a line, it plays the spoken take. Other players and seated guests keep one of ten stock voices by handle or drone name.

Each viewer has a colored @tag. A local voice reads the name and message. The same display name keeps its pitch, pace and voice. Join notices, links, markup and spam stay silent. Use `/livevoice off` to keep reading without automatic playback in this tab. Resume with `/livevoice on`.

The TikTok-only camera hears its own viewer comments. Only verified host events can speak as the seated host. In Studio, one gold eye shows the confirmed platform badges. A separately authenticated reader brings YouTube, Twitch and TikTok comments to seated Origin players, and as text only to a signed-out TV's title (see The TV wall). The camera, films and other spectators receive neither the combined messages nor their speech. Each platform keeps its own native replies.

Studio can use stock ElevenLabs voices with `RAX_STUDIO_ELEVEN_CHARS` set to a positive integer on the Rax server. This opts into sending the filtered display tag and message through AC's room speech endpoint to ElevenLabs. The character allowance covers all Studio requests in that server process and resets on restart. Attempts count even on failure. The default is zero. Lines over 140 characters including the spoken tag, failed requests and lines beyond the allowance use eSpeak NG. The TikTok-only reader stays local.

Run Rax with eSpeak NG at `/opt/rax-voice/bin/espeak-ng` or `/usr/bin/espeak-ng`, or set `RAX_ESPEAK` to its executable. Viewer speech uses the private, temporary room audio cache. The caption highlights estimate word timing after the spoken name. Without eSpeak NG, browsers use installed English voices for comments. Fresh partition messages also use installed voices. Run `node rax/test/comment-voice-browser.mjs` with eSpeak NG to check two viewers on a signed loopback camera.

Live speech uses credits for each new render. Rax keeps up to 64 renders in memory for five minutes. Deploy `/api/say` before Rax. Stock voices use `PUT` with the `room` format so AC skips the public audio archive and sayings log. Older servers reject these requests and chat stays readable.

`node rax/test/vox-chat-browser.mjs` checks spoken and sung chat in Chromium with recorded voices and no ElevenLabs credits.

## In words and calls

rax can be read and played without eyes or a mouse (`agent.mjs`). Beside the
canvas the page keeps `#rax-mirror`: where you are, who and what is near and
what was last said, in words (`#rax-words`); what changed, announced politely
(`#rax-live`); a button for each thing in reach and each way out
(`#rax-reach`); and Use, Drop, Jump, turn, step and Say. It is off screen
until it has keyboard focus, then it shows. The same is `window.rax`:

```js
rax.state()            // { room, place, you, nearby: [{ kind, name, id, distance, where, compass, x, z }], said }
rax.describe()         // the same, in sentences
await rax.walkTo('Pistol', { within: 1.2 })  // a name, an ID, or { x, z }
rax.look({ yaw: 90 })             // degrees: 0 north (+z), 90 east (+x)
await rax.move({ fwd: 1, seconds: 2 })
rax.use(); rax.drop(); rax.jump(); rax.say('hello'); rax.elevator(3); rax.stop()
```

A browser agent can read the mirror, press its named buttons or run the
calls above in the game frame. On the stage, the nearby list includes the
rack guns and balloons. Use `rax.look(id)` to aim and `rax.use()` for the
pickup or shot. The client sends the same inputs to the server as a player.
`node rax/test/agent-browser.mjs` exercises the text mirror and real movement.

## Checks

Run `node --test rax/test/balloon-math.test.mjs rax/test/balloon-network.test.mjs`
for wind, lift, rope constraints and shot contacts. The network test seats two
WebSocket clients and joins a third after a pop. It compares their rope,
passenger and replacement balloon snapshots at the same server tick.
`node rax/test/rack-pickup-browser.mjs` exercises the controller pickup in Chromium.

```sh
npm run test:rax
npm run test:rax:browser
npm run test:rax:render
npm run test:rax:frames -- --frames 120 --out tmp/rax/frames
npm run test:rax:rig
```

Run `node rax/test/performance-walkthrough.mjs` on a Mac with Aesthetic Computer open to watch the local build in that window. It records FPS, frame gaps, and render CPU time for each view and returns to the original URL.

Simulation tests cover prediction parity, replay, malformed/duplicate/reordered
input, synthetic loss/jitter, cover, rocket travel/cooldown, respawns,
match completion and disconnect. Integration tests connect real WebSockets,
check room isolation/capacity and restrict served files. The browser test runs
two clients through movement, jumping, cameras, rockets and disconnect,
then writes screenshots to ignored `tmp/rax/`. It opens a test browser window
for real mouse capture, using installed Chrome on macOS or Playwright Chromium
elsewhere. `RAX_HEADLESS=1` is available where headless pointer lock works.

Both render checks use headless Chrome with WebGPU. If headless Chrome on
Linux selects a software adapter, use `xvfb-run -a env RAX_XVFB=1 npm run test:rax:frames`
for a private display. The render check compares WebGPU and
WebGL 2 through the shared replay lens, checks depth occlusion after resize
and captures both cameras and portrait/wide layouts.

The frames check captures the live lens, reflections and HUD in four scenes
on WebGPU, WebGL 2 and Canvas 2D. Open `tmp/rax/frames/index.html` for a split
view and an 8× RGB difference image. Each run also writes PNGs and
`frames.json`. To compare with a previous run add `--against tmp/rax/frames`
and use a different `--out` directory. `over6` counts pixels with a change
greater than six in any RGB channel. The live renderers have different optics.

Omit `--frames` for images alone. With timing enabled, FPS comes from browser
animation frame intervals after 30 warmup frames. CPU time covers drawing
and submission and excludes asynchronous GPU completion and display latency.
The captured HUD uses a fixed 60 Hz clock.
Add `--ff1` to exercise the 1280 × 720 console layout in local Chrome,
including the WebGPU shared display. The GPU grid is 640 × 360 and Canvas
uses its TV limit of 427 × 240. This writes to `tmp/rax/frames-ff1`
by default and leaves any live FF1 session alone.

## Movement over UDP

Set `RAX_RTC=1` on the Rax server to negotiate an unordered WebRTC data channel when a player takes a seat. Install the server dependency with `npm ci --prefix lith`. The host needs a reachable UDP port in 21000–21127 per peer. On a multihomed public server, set `RAX_RTC_BIND` to the assigned public IPv4 address to advertise only that interface. A host behind one-to-one NAT can advertise its public IP with `RAX_RTC_ADDRESS` and forward the same port range. The browser initiates ICE checks against the server. Networks that block UDP keep playing over WebSocket.

The browser retries after 3, 8, 20 and 60 seconds. An online or connection
change can restart negotiation after the retries run out. Thirty seconds of
stable service restores the retry budget. Each attempt has its own number so
late offers and answers cannot reopen a peer.
The browser waits for a seat or a signed-in drone before asking for a
channel. FF1 artwork tries ICE once on a new socket if UDP is unreachable
through its proxy. Native FF1 Chromium and channels that have previously
opened keep the normal retries.

The game socket and UDP send sequence-numbered commands independently.
Datagrams repeat the preceding batch when it fits within 1,200 bytes and
12 commands. The server buffers up to 32 out-of-order inputs. It reports
gaps at most once every 75 ms and otherwise confirms the contiguous prefix
every 750 ms during play. The browser can resend missing inputs from its
prediction history. Only simulation updates retire commands. Late copies
are discarded and the server's movement budget still applies.

After two seconds without a confirmed UDP path, a seated browser prepares
a second WebSocket for movement. The game socket grants it a single-use
ticket tied to the current seat and room. A seat change or disconnect
revokes access. An open UDP channel with no receipts for 2.5 seconds of
continuous input also triggers fallback. The backup stays idle on a healthy
connection. It sends when snapshots stall, the write buffer fills, or input
backlog exceeds the expected round trip. While the main stream lags, the
server sends local corrections and nearby poses up to 20 times a second.
Corrections carry the current Bowl turn and active scheme so a delayed
snapshot cannot re-enable a disabled stone.
Confirmed UDP closes the backup. Older peers keep the original protocol.

The server also sends the other bodies over UDP on every tick, or on every second tick when more than four are sent. Each body is a 13-number row: seat, step, position, velocity, yaw, pitch, crouch, flags and life. The page receives the eight bodies nearest to it (`net.mjs` `bodyRows`, `BodyTracks`). Each body has its own track. A datagram extends a track only past the newest tick in it. The snapshot for the same tick replaces the datagram's entry. A lost TCP packet therefore does not hold up the other bodies. Corrections and bodies share a 24 KiB/s application payload budget per player, with a 7,000-byte burst allowance. A signed-in drone can also open the lane while 48 or fewer lanes are open. Complete snapshots, events, inventory and replay continue over WebSocket.

On each `movement-open`, a browser advertises `bodyPacket: 1` to receive binary
poses. Each message is independent and preserves the existing row precision.
The header takes 11 bytes plus the UTF-8 room name, and each body takes 35
bytes. Two other players in `origin` take 87 bytes before transport overhead.
Older peers use JSON. If any field falls outside the binary format, that
tick uses JSON too. Inputs, corrections and snapshots keep their JSON format.

Run `node rax/test/movement-eligibility-browser.mjs` to check sign-in, drone access and FF1 fallback.
Run `node rax/test/movement-channel-browser.mjs` for a local impaired-link
playtest or `node rax/test/movement-backup-browser.mjs` to stall both
directions of the game socket with UDP unavailable. Set
`RAX_TEST_RTC_RECOVERY=1` on the latter to test a negotiation timeout,
a silent channel and reconnects. Run `node rax/test/netcode-watch.mjs` to
compare how evenly a remote body is drawn on simulated links.
`window.raxMovement()` reports channel state and cumulative counts. The
five-second wire reports count input repairs, packed poses and backup
traffic separately from UDP corrections.

During play the server offers a moving Raxball over UDP at up to 15 Hz. Each flight packet is at most 512 bytes and leaves 2 KiB in the shared budget for higher-priority traffic. After a kick, the next flight slot repeats the strike with its original tick. The kicker keeps enough motion in reserve for two slots if the first copy arrives, one if the retry arrives first. The receiver waits for the latest kick, stop, call or phase transition before accepting newer motion. The ordered copy still arrives over WebSocket.

In Raxette, `raxette-playback.mjs` starts your swing and sound on the input step. The command sequence ties confirmation to that swing. The room decides hits, parries, knockback and wins. For a strike, the room measures reach against the rival as the attacker saw them, up to 150 ms back. For a defense, the room holds a touch for the defender's measured round trip, up to 100 ms, before it lands. A guard or a strike from the defender that arrives in that time binds the blades. The guard window starts one round trip before the room receives the parry, so it lasts 12 ticks on the defender's screen at any ping. It offers both fighters the move or impact over UDP and repeats it two ticks later. The ordered snapshots carry the same moves and events. Each hand advances from its first sample and each sound plays once. The rival's body uses a two-tick buffer on a steady link. The usual buffer returns as packet gaps grow.

Each strike can name the rival's displayed movement step. If contact misses in the live room, the server checks its own record of the rival after the swing's windup. It interpolates between steps that arrive together. The measured round trip and jitter bound the correction to at most 150 ms and 1.25 metres. Cover must be clear at both positions. Guards and simultaneous strikes resolve on the live tick.

If the fast copies are lost and several snapshots arrive together, the rival's hand can finish its follow-through for up to 150 ms. A new move or reaction takes over immediately.

Run `RAX_TEST_RTT=350 node rax/test/raxette-browser.mjs` for a delayed two-player duel. Run `RAX_RTC=1 RAX_TEST_DROP_SWING=1 node rax/test/raxette-browser.mjs` to test the retry or set `RAX_TEST_DROP_SWING=all` to exercise the ordered fallback.

Run `RAX_ROCKET_FIGHT=1 node rax/test/raxette-browser.mjs` to take a Rox, practice solo and play a duel in two browsers. Add `RAXETTE_INPUT=touch` for a phone or `RAXETTE_INPUT=pad RAXETTE_FLOOD=1` for RT in the flooded bowl.

`node rax/test/raxball-watch.mjs` compares a pass against the undelayed room at 30, 60 and 120 FPS. `worstStepCm` is the largest error in one frame's displacement. `drift95Cm` measures how far the picture strays from the ball's actual position. `node --test rax/test/raxball-*.test.mjs` also checks local kicks, slower and angled confirmations, and the physics overlay.

Run `RAX_RTC=1 RAX_TEST_DROP_KICK=1 node rax/test/raxball-kick-browser.mjs` to drop the first copy of a kick, or `RAX_TEST_RTT=350 RAX_TEST_SPIKE=1 node rax/test/raxball-kick-browser.mjs` to kick before a new ping returns. Add `RAX_TEST_OBSERVER=1` for a second player's view or `RAX_TEST_PREVIEW=1` to toggle the prediction overlay. Set `RAX_TEST_DROP_KICK=all` to force both players to wait for the ordered confirmation.

Run `node rax/test/bowl-stream-browser.mjs` to check WebP, fallback, immediate
reloads, sparse patches and blocked storage. Run `node rax/test/bowl-paint-browser.mjs` to check paint
uploads, clearing, regional detail, sky drops and reduced motion on WebGPU,
WebGL 2 and Canvas 2D. Run `node rax/test/rejoin-browser.mjs` for player,
camera and paint recovery across an actual server restart.

### The wire (`wire.mjs`)

`GET /wire` and `window.raxMovement()` expose the current `rtcState`, the
last failure in `rtcReason`, and cumulative `rtcAttempts` and `rtcOpens` per
socket. An open lane with an earlier failure indicates recovery. An idle
lane has not requested a peer. A request with no response reports
`no-offer`, while `timeout` means a negotiation did not finish.
These reports exclude SDP, network addresses and browser error text.

Each page measures its lanes and sends a `wire-pace` row every five seconds. The row contains numeric measures and fixed status labels. The ` panel shows the last second as the `wire` group:

| row | meaning |
| --- | --- |
| `late` | 95th percentile of how late snapshots arrived against the server's 60 Hz grid, measured from the earliest arrival in the last few seconds |
| `wire` / `here` | late snapshots (over 25 ms) that the network delayed / that arrived within 50 ms of a long frame on the page |
| `udp` | share of the other bodies' ticks that arrived first by datagram; `on` or `off` when no other body is present |
| `fix` | largest correction to the page's own body, in cm |
| `buf` | how far behind its newest data another body is drawn |
| `ball` | largest Raxball correction in cm after subtracting expected travel, including bounces and paced kick previews |
| `gap` | longest wait in ms for a newer sample while the ball was moving |
| `hold` | frames a moving ball stood still at the prediction limit, shown only when nonzero |

`GET /wire?minutes=15` returns the rows, one summary line for each page (visit) with a verdict (`clean`, `the wire`, `this machine` or `both`), and the server's own late ticks over 100 ms. The server adds its side of the lane to each row: datagrams sent, datagrams dropped for the budget, and the socket backlog. When that backlog passes about 0.4 seconds of snapshots (24 ticks, and never under 32 KB), the server holds the next snapshots back and sends the newest one when the socket clears. The row counts the held ones (`srvHeld`, `held` in the report). Each row also has the server's own ping to the page (`srvRtt`, `net` in the report). The browser answers that ping off its drawing thread, so the page's round trip less this one (`own`) is the delay its own frames add: a high `rtt` with a low `net` shows a slow device, not a far one. A stall on the server's side then no longer queues snapshots up to the 256 KB limit that closes a page as too slow. Read it with `npm run rax:wire [minutes]`, or with the analytics MCP tool `rax_wire`. In a page, `window.raxWire()` returns the last second.

During play, `npm run rax:wire -- 15 --rows` shows page totals and five-second windows. A skip is a correction over 10 cm on a frame of 100 ms or less. Fresh impacts and longer rendering stalls are excluded. The report includes maximum prediction age and kick confirmation time, counts of local previews, confirmations and rejections, and how many accepted samples came over UDP. Old packets include duplicate copies. No ball positions or player identities are logged.

## Next playtest gates

1. Tune movement, firing cadence, silhouettes and sightlines from actual 1v1
   sessions. Test high-refresh displays and real keyboard/mouse play.
2. Playtest both transports on real networks at 30/80/150 ms RTT, including jitter, burst loss, and a mid-match route change.
3. Measure correction distance and hit fairness. Add clock synchronization,
   projectile interpolation/prediction. The remote playback clock smooths snapshot
   arrival jitter; it is not latency-calibrated.
4. Define simultaneous-hit/tie policy, spawn protection/selection, match time
   limits, ranked camera rules and rematch consent. Current hits resolve in seat
   order, spawns are fixed, and matches automatically restart.
5. Extend the admitted object dialect as needed while retaining explicit work,
   geometry and animation bounds.
6. Integrate the AC entry point, identity, invites, regions, spectators and
   replay evidence; version the physics/map build together before deployment.

The foundations are testable; competitive WAN quality, matchmaking and production
operations are not established by this scaffold.

## Compute model

Input, prediction and camera placement share the display deadline. The
server advances the world at 60 Hz. For death replays the client keeps a
rolling demo of snapshots, camera poses and rendered geometry. Death tapes keep the live body poses, equipped items, debris and static material textures. A mirror crash can leave a tape on the wrist while you steer into the Gib Room. When you watch a replay, the 3D wrist
hosts AC’s `video` disk. Its playhead drives the demo camera and recorded
stereo audio, including reverse playback. For a signed-in player, Rax uploads a portrait preview and scene
data in the background. Its `!code` appears at the upper left of the wrist. Tap the film to pause or resume. Drag the film to scratch or the red rail to seek. The wrist and the uploaded preview target 30 fps. Oven renders at 180 × 320 and enlarges each pixel sixfold for the public 1080 × 1920 video. The replay shows recorded health and first-person sights. The ZIP includes the opening frame’s transparent HUD as `replay-stamp.svg` for printing or reuse.

After a missed frame, input commands still travel in order. Prediction
reconciles against the newest authority received. The wrist can skip straight
to the current moment on the tape.

For a live stall, compare the frame gap with the preceding frame’s work
and intervening socket handling. Render and prediction time are already
included in frame work. A `starved` label means neither the measured frame
work nor socket handling alone accounts for half the gap. A browser timeline
covering that gap can distinguish other page tasks from time spent outside
JavaScript.

The FPS chart shows cumulative active seconds below 60 FPS and the current
world render scale. Each completed second of watched frame intervals counts
when its average FPS rounds below 60. Hidden or unfocused time is excluded.
`GET /stalls` includes a bounded `framePace` history, sampled about every
five active seconds even during smooth play. Each sample includes the latest
one-second FPS, cumulative `below60Ms` and `watchedMs` for the page, and
`qualityLevel` (0–4 for 100%, 85%, 72%, 60%, 50%). Level 4 requires two
consecutive busy windows below 25 FPS at level 3. It simplifies distant
objects and reduces distant screen resolution and update rates.
The ocean uses 112 spokes at levels 0–1, 84 at level 2 and 56 at levels
3–4. Mesh updates slow from 45 Hz to 30 Hz at level 3 and 20 Hz at level
4. Swimming and buoyancy still use the full wave field.

For each interval, `draws` counts fresh watched draws. `renderMs`, `sectionMs`
and `triangles` are per-draw means. Section timings cover main-thread work
from world drawing through HUD and submission. Earlier setup also contributes
to `renderMs`. Optional `gpuMaxMs` is the longest observed completion delay,
including queueing and callback scheduling. `presentMaxMs` measures the
longest synchronous presentation call. `gpuPendingMax` counts the peak
number of unresolved WebGPU completion samples (one issued every six
submissions). These peaks can occur on different frames. FPS and quality
describe the end of the interval.
`workMaxMs`, `renderMaxMs` and `sectionMaxMs` are the interval's longest
frame work, draw and section times: a section that is quick on average and
long once a second shows there and not in the means.
Compare successive samples
from the same connection, since their time counters are cumulative.

A frame that follows the previous one by more than 25 ms dropped a refresh
without becoming a stall. While an interval has at most 40 of them, `slow`
describes them: `frames`, how many were `render`, `step`, `socket` or
`starved` by the same rule as a stall, the mean `workMs`, `renderMs` and
`messageMs` before them, the mean `waitMs` their callbacks waited to be run,
and `everyMs`, the median distance between them. An `everyMs` near 1000 is
something that happens once a second.

`GET /stalls` also lists as `loop` each time the server's own 60 Hz loop came
more than 100 ms late. `own` is how much of that wait was the loop's last turn
(the world's step, snapshots and sends). The rest was something else on the
process's one thread.

`npm run rax:pace` groups the live history by renderer, weights interval
costs by fresh draws and separates samples ending below 55 FPS, at 55–59 FPS
and at 60 FPS or higher. It reports counter changes within each connection
without printing identifiers. GPU and present peaks are medians of interval
maxima. GPU time includes waiting for the queue completion callback, sampled
every sixth WebGPU draw. Stall counts come from a separate history.
Use `RAX_PACE_URL` for another server's stalls endpoint or
`npm run --silent rax:pace -- --json` for machine-readable output.

The stall counter also checks whether a callback submitted a scene. On the
first successful draw after skipped callbacks, a `draw` report records the
time between submissions and how many callbacks missed. One missed draw
can register even when the gap is under 50 ms.

## Operational diagnostics

After audio starts, `window.raxAudio()?.spatial` shows local mixer counts.
Up to eight fixed points and twelve independently positioned sources use
HRTF. Nearby effects, speech and radio have reserved capacity. Repeated
underruns switch the mix to stereo panning for five seconds. Continued
underruns or a lagging audio clock also limit new effects. `skipped` counts
refused layers.
Run `node --test rax/test/spatial-audio.test.mjs` for allocation and recovery
checks. `RAX_SPATIAL_STRESS=1 node rax/test/spatial-audio-browser.mjs`
checks both ears and runs a muted twelve-second burst test.

Set `RAX_DIAGNOSTICS=1` on the game server to enable private structured journal
records prefixed `rax.diagnostic`. Off by default; nothing goes to PostHog.
The welcome message enables the matching client sampler. Visible clients send
at most one summary every five seconds, covering frame gaps/work, long tasks,
snapshot gaps, message processing, prediction replay cost, maximum pending
commands, coalesced snapshots, rendering cost, RTT/jitter, queue size and
object/triangle counts. Hidden tabs and the closed homepage backdrop reset the
window. Samples are client-reported evidence, not authoritative timing.

Opening `/rax/?debug=motion` opts that tab into reporting its motion permission state and cumulative counts of orientation events received, usable readings, and camera turns alongside its timing samples. It sends no angles or touch coordinates in diagnostics.

Schema 1 has an ephemeral run/session UUID, deployed revision, bounded numeric
fields, fixed outcome/reason/phase enums, and build UUIDs already disclosed to
that connection. It excludes prompts, source, handles, room names, owner tokens,
URLs, raw errors and stacks. No persistent browser tracking ID is created.
Per-connection sampling and a global 120-record/second cap bound ingestion.
Journal storage and retention follow the host's journald policy; no new public
read endpoint or file store is created.

Build records cover acceptance, rejection, phase duration, preview processing,
commit duration and terminal outcomes. A separate publication receipt joins the
build UUID to its public `$code`; KidLisp's ATProto log names that same code on
success or failure. A commit is not proof that downstream publication or client
display succeeded. A browser that never recovers cannot send a final sample.

Inspect with `journalctl -u lith -o cat | rg 'rax.diagnostic|KidLisp ATProto'`.
`node rax/test/diagnostics-browser.mjs` verifies two clients observing one build
and a controlled main-thread stall, without calling a model. The corner label
shows only the local identity; other players' names remain above their heads.

Local load and recovery checks (no model calls or production traffic):

```sh
node rax/test/load-server.mjs          # 16 connections, four animated rooms
node rax/test/load-browser.mjs         # 4× CPU slowdown, packet bursts, movement, reconnect
node rax/test/sheet-recovery-browser.mjs # embedded reload, HUD, meter, prompt resume
```

The load fixture is synthetic. `RAX_ROOM_FIXTURE=/private/path/objects.json`
can replay a private store locally; never commit that store or its output.

Capture the Prompt → Rax handoff in Chrome at 16 ms steps. Open the resulting
HTML and use the slider or arrow keys to inspect each frame. By default the
capture opens the public Prompt as an automated guest. An optional Prompt URL
selects a development server. `--worktree` serves the local BIOS and Prompt
modules in the capture.

```sh
node rax/test/sheet-transition-browser.mjs /tmp/rax-entry.html --worktree
```

## Aesel asks

On an enabled fleet, type `aesel ac <request>` or `aesel rax <request>` in chat
or the build prompt. Each private proposal has a prox and ticket ID in the
top-right HUD. Type `aesel status ID` to check it or `aesel follow ID <request>`
to continue. Download a ready patch at the AC prompt with `aesel patch ID`.
See [Aesel workers](../aesel/FLEET.md) for enrollment and limits.

As the signed-in keeper, say or type `aesel set radio radius to 6 m`.
The worker tests and deploys supported changes automatically. The game can
be closed. Check the HUD, the pool radio’s **Aesel** tab or `aesel status`.
**Live** means the worker verified the served revision and changed module.
A failed test or a stale build blocks the release. A verification failure
can mean a push already happened.

With gameplay coding enabled, describe a change in plain language, such as
`aesel keep the board floating after I jump off`. Include a previous ask's
six-character ID to refer to it. The worker reads one unambiguous match by
the same handle. A separate Codex thread reviews the edits. An ask that
doesn't pass review after one revision stays **manual**.

The board names the stage that stopped an ask. **Manual · review** means
the reviewer declined the change. **Failed · browser** means the browser
check failed. Type `aesel retry 1abcde` with your ask's six-character ID
to retry a manual ask or one that failed during preparation, inference or
tests. This keeps its original ID. A release that may have already pushed
cannot be retried this way.

From Node, use the same private queue with the signed-in AC session.
Rax verifies the bearer and requires the keeper for submission and lookup.

```js
import { raxCoding } from './aesel/src/libaesel.mjs';
const rax = raxCoding();
const {id} = await rax.submit('Keep the board floating after I jump off');
const ask = await rax.status(id);
```

The worker takes one ask at a time. The [settings](ask-settings.mjs) cover
the garden gap, radio radius, chalk, spray, skateboard and monowheel handling
and individual colors for the stones, chalk, rainbow and water. For example,
`aesel set stone color 2 to #58b6c5` changes the second stone swatch. The radio
shows the previous and new colors. If other work lands during the tests, the
worker can rebuild twice. A competing edit to the same value stops the run.

Use `aesel pause` to hold unshipped work and `aesel resume` to continue. A
release already underway finishes. `aesel stop` disconnects the listener and
requires a host restart of the service. Unsupported asks stay open as
**manual** for a general Aesel session.

### Worker setup

Use a dedicated Linux clone on branch `rax-worker`, with no local `main`.
It needs Node 24, Chrome, the project's dependencies and installed Oskie engine,
a keeper AC login and the normal `ac-deploy rax` release access. Set
`git config --local rax.askWorker true` in that clone. Keep its working tree
on the trusted worker revision. Run `node rax/bin/ask-worker.mjs --live`.
It connects outbound on the keeper’s existing `/agent` listener slot.
Only one listener, including the Aesel terminal, can occupy it.

- [The test harness](bin/ask-check.sh) needs noninteractive access to start
  a transient systemd unit. The unprivileged test process gets loopback and a
  read-only game snapshot. To check a tailnet peer from the host, set
  `RAX_ASK_PEER` to its name.
- Direct settings commands work without inference. For natural language,
  choose the worker's backend. `aesel status` shows its configured model.
  - For Aesel TUI’s Codex bridge, install the Codex CLI on the worker’s PATH,
    set `RAX_ASK_BACKEND=codex` and choose a model available to the account
    with `RAX_ASK_MODEL=gpt-6.3-astra`. Type `aesel login` in the keeper’s
    private game session. Rax tries to open [OpenAI](https://auth.openai.com/codex/device)
    in a new tab. If the tab is blocked, use the link or scan the QR code.
    Copy the one-time code into OpenAI. Only use a code you just requested.
    Keep it off streams and out of chat.
    The worker’s CLI keeps the sign-in. You can also sign in from the
    host with `codex login --device-auth` before starting the worker.
    Asks marked **login** resume after sign-in. Each ask uses an ephemeral,
    read-only thread with no workspace tools. A failed model request stops
    that ask. There is no fallback to hosted inference.
  - For hosted Aesel inference, set `RAX_ASK_BACKEND=ac` and `RAX_ASK_MODEL`
    to the hosted model ID. These requests can consume braincells.
  - By default the model chooses a supported setting. Enable gameplay
    patches with `RAX_ASK_CODE=1` on the Codex worker. Sparse clones need
    `aesel/src/` and `aesel/media/picture/`. The listener and server must
    both enable coding for that authenticated handle. The module list covers
    what a player sees, hears and handles. When the reviewer declines a
    patch, its reason goes to `~/.local/share/rax-asks/reviews.jsonl` on
    the worker host and nowhere else. The model can search
    and read committed [game modules](ask-code.mjs) and tests. It proposes
    exact edits to modules and one new regression test, up to twelve files.
    Where the ask itself changes what an existing test expects, it also
    updates that test, and the reviewer declines any other loosened
    assertion. The worker builds a private commit, then runs the
    regression, the fixed suite with every updated test, and the browser
    check in isolation. Treat this as production code access.
    Automated review and isolated tests cannot guarantee safe live code.
- After tests, the worker checks upstream and production against the tested
  base, runs `ac-deploy rax --push` and checks the served revision and module
  bytes. Reconnecting mid-release only verifies.

Run `node rax/test/ask-login-browser.mjs` to check sign-in with a fake code.
Run `node rax/test/ask-worker-browser.mjs` for a loopback test with simulated
publishing. Set `RAX_CHROME_CHANNEL=chrome` for system Chrome,
`RAX_ASK_TEST_PAD=1` for controller input and `RAX_ASK_TEST_BASE` to a full
commit hash for a real private build. With a private build, set
`RAX_ASK_TEST_CODEX=gpt-6.3-astra` to spend a real Codex turn on a sample
request. The test leaves its private refs under
`refs/rax-asks/` and `refs/rax-tested/` for inspection.

## Aesel objects

Press G to open a GPU-rendered text prompt. Type a request such as `add a staircase`
and press Enter. Escape closes it. Aim at your object and press G to
revise it. The first build is v0; revisions append v1, v2, etc. Players and spectators see
completed objects and collide with the same geometry. A pending build does not
pause the match. The small label under the aim identifies the object and owner.

Run `npm run rax:studio` to start a local world with Aesel builder workers.
Open the studio address printed by the command. Each worker authenticates to
the Rax builder WebSocket and submits requests to hosted Aesel inference with
its AC login. Set `RAX_BUILDER_ROUTE=relay` to select the personal relay route
if your account has access. Live generations consume model usage.

For a separate builder process, run `npm run rax:builder` with `RAX_SERVER_URL`
(the WSS `/builder` endpoint), a shared server-only `RAX_BUILDER_TOKEN` of at
least 32 characters and an AC login for the worker. The game server must use
the same secret. Players submit requests through the game.

Aesel connects automatically to an available Rax tab signed into the same account.
The most recently controlled tab takes priority. The donkey appears beside your handle while connected.
Press Escape to disconnect.

The [Aesel terminal](../aesel/README.md) opens with `a`. Its conversation can
help write a KidLisp sketch. Save the sketch on AC and enter its bare `$code`
in the Rax build prompt to hang a screen in the room. To have Claude or another
agent control a player, give it browser access to the game tab and its
`window.rax` interface. The [agent surface](agent.mjs) and
[AC-in MCP](../toolchain/mcp/acin-mcp.mjs) implement player input and agent
presence respectively.

On production, the builder runs on lith beside the server as
`rax-builder.service` (installed by `lith/deploy.fish`). It reaches the server
over loopback and reads `RAX_BUILDER_TOKEN` from `/etc/aesthetic-computer/rax.env`,
which `lith.service` also loads. Its own AC login lives at
`/var/lib/rax-builder/.ac-token`. Seed both with
`fish lith/scripts/rax-builder-setup.fish` (run it again to renew the login). Until then the unit stays down and the game reads "Aesel is offline".

Ownership is a server-issued player identity saved in that browser/profile;
AC handles are verified separately for display. Each rig pane retains a separate
object-owner identity even when both use the same AC sign-in.
The server assigns owner, object ID and version; client-provided ownership is
ignored. Only the owner can revise an object. New geometry is compact object Lisp, admitted and compiled by the shared
Oskiewar compiler; generated JavaScript is never executed. Legacy JSON boxes remain readable. Invalid results, stale edits, occupied space
and failed generations leave the previous version intact.

Studio stores identities and immutable prompt/version history privately in
`~/.local/share/rax-studio/objects.json`; standalone rax uses
`~/.local/share/rax/objects.json`. `RAX_STATE_DIR` overrides that directory.
Objects belong to a room. Reopen the same room URL to recover them; each new
rig window normally creates a fresh room unless RAX_URL specifies a room. Versions persist across process
restarts when a state directory is configured; in-process test servers use
memory. Maximum: 16 objects per room, 32 versions per object, 32 shapes and
512 triangles per new version, 8000 source characters, and 280 prompt characters.
No prompts enter analytics.

`node rax/test/prompt-browser.mjs` tests the UI and two-player protocol with a
controlled builder. Add `--live` to exercise hosted inference and consume real
model usage. `npm run test:rax` checks ownership, persistence, geometry bounds,
stair traversal, prediction and builder authorization.

Builds show a floor footprint immediately, followed by bounded wire previews and
the actual streamed Lisp in the GPU scene. A timer and stage distinguish model
startup, generation, correction and validation. Previews never affect collision.
Submitting resumes mouse capture; Escape cancels your unfinished build. If the
browser refuses capture, the in-engine prompt says `CLICK MOVE`.

The `oskiewar-object-v1` format stores canonical source per immutable version.
Use `slab`, `orb`, `capsule`, `tri`, `quad` and `text` with `move`, `rotate` and
constant `scale`. `def`, `let` and bounded `repeat` compose parts. Animate using
`sin` and `cos` of `time`. Color with `ink` or a directional `fade`. `fur` adds
strands and `tone` adds sound. Client and server use per-part collision boxes.
Placement accounts for the whole animation.

`(material gloss)` adds highlights, `iridescent` shifts hue with the viewing
angle, and `emissive` keeps the ink bright without lighting nearby objects.
`metal` uses the brushed texture. `(material #code)` puts a painting on a quad.
Each applies to following shapes in the same scope until changed or reset
with `(material plain)`. These are built-in finishes. WebGPU and WebGL 2
support the mesh highlights and color shifts.

`(material $code)` puts a running KidLisp piece on a body as a living skin.
One picture covers all the shapes that follow in the scope. Each shape keeps
its part of the picture when it moves. The piece multiplies the ink, and the
ink shows where the piece has painted nothing, so set a light ink first.
Every body that wears the same piece shares one copy of it. Distance sets its
size and rate. A piece that is not found leaves the plain ink. Goo cannot wear
a piece. Raxbox shows the plain ink. See [Berz Tiger](examples/tiger.lisp).

An enemy's body can read seven states of its creature in `move` and `rotate`:
`hit` is the seconds since a round landed on it, `hurt` is 1 after it has lost
half its rounds, `speed` is metres a second and `distance` is the metres it
has come. `look` is the angle in radians to what it attends to, positive to
its left. `temper` is 0 at ease and 1 at the end of its patience. `voice` is
how far its mouth is open, from 0 to 1. `(move 0 0 (* -.3 (max 0 (- 1 (* 5 hit)))) ...)` knocks a body back
for a fifth of a second. These states change the drawing only. The room's hit
boxes use the body at rest. A placed object reads every state at rest.

`(chain n k ...)` makes a chain of joints: a tail, a spine, a leg. It draws
its forms `n` times, each time inside the one before, at the place where the
word `next` stands. `k` is the number of the link, from 0. Write `next` one
time, at the end of the link. A turn at one joint then moves every joint
after it. `(chain 4 k (rotate y (* .3 (sin (- time k))) (capsule 0 0 0 0 0
-.1 .05) (move 0 0 -.1 next)))` is a tail of four bones with a wave in it. An
object holds at most 32 shapes and sixteen levels of joints.

Raxbear is the first wanderer of the bowl (`raxbear.mjs`). The room runs her and
no player steers her. She sleeps on the rail, walks the walkway, sits by a
player who stands still, and runs round the walkway when she is rested. Water
on the deck sends her up to the rail. Press Use with an empty hand beside her
to stroke her. She purrs until her patience ends. Then she swats and runs. A
rested cat can refuse the first hand. Her three bodies are KidLisp
(`raxbear-body.mjs`) and read the same states: `speed` and `distance` move
her legs, `hit` is 0 while she purrs and `hurt` is 1 while she swats. Her coat
is the piece `$raxbear`, kept in that file and worn as a living skin. Her feet
play the floor piano. She is not in a competitive room.

Each of her bodies is three objects drawn at one place: a trunk with its
legs, a head and a tail. She has a shoulder and an elbow, a hip, a knee and a
hock, and a spine that bends when she runs. Her head turns to the player who
watches her (`look`). Her ears turn one at a time and go flat when she swats.
Her eyes blink and shut when she purrs, and their slits go round when she
runs. Her jaw drops when she swats. Her tail is a chain of six bones. It
stands up with a hook at the end when she walks, streams behind her when she
runs, lies round her feet when she sits, and twitches when she sleeps. The
room sends how much of her patience is gone (`temper`), and her tail beats
harder as it goes. A player can read that before the swat.

She has a voice (`sfx.mjs` `cat`). She meows when she comes to sit by a
player, calls to a player who stays near her, and trills when she jumps to a
perch. Her mouth opens with each call (`voice`). She runs from danger. Paint
or the hose near her, a shot, a blast, a grenade, a bouncing ball and a kick
or a punch beside her all frighten her (`FRIGHT` in `raxbear.mjs`, in metres).
Then she yowls, jumps down if she was on the rail, and runs round the walkway
away from it.

In the holiday bowl she plays in the snow. She runs down the bank, springs at
places in the snow and goes after a snowball that lands near her. She leaves a
track. A snowball that hits her makes her meow and jump, and scores nothing.
After three or four she yowls and runs. Beside her with an empty hand, the
snowball control strokes her and makes no ball. The prompts for her and for
the snowball stand under the crosshair, as for any other object (`hud.mjs`
`catHint`, `snowHint`).

Raxbear is made of balls and rods, and she is furred. `(fur length ...)` round
a part of her gives the length of the fur there. The page draws that part
again in up to eight shells out to that length (`fur.mjs`). A shell is a
pigment of its own (`fur-shader.mjs`, `FUR_SURFACE` in `skin.mjs`): soft and
see-through, with less of it there the further off the skin it is, so her
outline thins away. Each place on her has one hair tip, and the tip follows
its root a moment late. The fur hangs, trails a moving leg, is swept back
when she runs and trembles when she purrs. Its colours come from her coat as
it runs. Fewer shells are drawn from further off, and none in a replay or on
the canvas renderer. A shell writes its depth, so thin fur on the side away
from the light is not drawn: it would shade the floor seen through it. On
any other object `fur` still grows strands.

`(patch [segments] ...)` takes sixteen xyz control points in four rows.
The bicubic Bézier surface uses `2 × segments²` triangles, with 1–8 segments
per side and a default of 6. See the curved screen in [Hermit](examples/hermit.lisp).

```lisp
(material iridescent)
(goo .35
  (ink pink) (orb 0 1 0 .65)
  (ink cyan) (move (sin time) 0 0 (orb 0 1.65 0 .45)))
```

WebGPU ray marches a smooth union of spheres and blends their inks. The
first number sets the blend distance in local units (.005–2). Use 1–8 orbs
per group and up to four groups per object. Set the finish before `goo`
and use uniform scale outside it. Inside, use `orb`, `ink`, `move`, `rotate`,
`repeat`, `let` and `def`. Each orb keeps its own collision box. Its optional
side count affects only the fallback mesh, which counts toward the triangle
budget. Other hosts, curved planet views and frames exceeding the field
budget show individual orbs.

Only transforms animate: dimensions and colors remain constant. The admission
pass limits nesting, expression expansion, loops, shapes, and triangle count
before publication. Complete streamed forms pass the same checks for previews.
Failures now report the validation reason; failed edits preserve the old version.
Older static objects stay static until revised. Legacy walk/fly records still work.

`node rax/test/progress-browser.mjs` checks previews, continued movement,
cancellation and shared animation. `--live --butterfly` tests the remote builder;
`--lisp` replays a real saved result from `tmp/rax/butterfly-lisp.json`.

## Presence and connection

The server verifies AC credentials with the existing account verifier and broadcasts
room presence. The desktop rig attaches its native AC
session to the game WebSocket handshake, restricted to loopback or aesthetic.computer;
tokens never enter renderer JavaScript or room state. The public browser entry can
reuse an existing AC browser login.

While a connected player uses the AC prompt or another AC piece, their handle
or guest name shows `prompt` or `AC piece`. Returning to Rax clears the label.
The `ac-view` message accepts only `prompt`, `piece` or `null` for the sender
in the current room. Prompt text, piece names and arguments stay private.
The visible world behind the prompt keeps its normal update rate. A piece
covering the world pauses drawing and receives one snapshot per event window.

Beside ping, two twelve-pixel rows show the measured link to the game server.
The upper row shortens with round-trip delay, stale updates, overdue echoes or a
send backlog. The lower row shortens with uneven echo or world-update timing.
Debug shows both jitter readings, the age of the latest update and queued bytes.
A steady 200 ms connection stays quiet. Longer delays gradually bring in
amber lines and a low G. Pronounced jitter adds soft blue speckles, crackle
and a fluttering fifth. STALLED and
OFFLINE distinguish an unresponsive link from a closed socket.

Oskiewar's inspected combat lane uses delayed-input rollback, redundant pad history,
and echoed timestamp measurements. Rax retains its authoritative server and
prediction model. It now sends one latest input batch per display frame, retains
six recent commands, and stops adding movement packets once the WebSocket backlog
reaches 2 KiB. This limits extra queueing; it does not change radio quality or remove
TCP head-of-line blocking. WAN improvement still needs measurements on a remote link.

`node rax/test/rig.mjs --layout-only --accounts` verifies the actual native AC
session, two-client presence and measured ping; it requires the operator's AC login.

## Spectators and controllers

AC OS opens the Origin camera with `/rax 3d` in Aesel. The browser opens the same camera at `/rax/spectate`. Both read the public watch stream and share the rooftop mesh, actor models and camera in `spectator-scene.mjs`. The browser uses WebGPU and the checked-in WebAssembly projector. Rebuild it with `rax/wasm/build.sh` and a wasm32-capable Clang and wasm-ld. AC OS compiles the same projector into its native runtime and draws with GLES. Older images project in JavaScript. See [the Input Decree](INPUT.md) for controls.

After 180 seconds without player input, the server releases the seat and the screen becomes a spectator. A parked body also expires after 180 seconds without player input, even while its drones are watching. Press Q or use the controller’s take-body action to play again.


One verified AC handle occupies at most one player slot in a room. A second
connection for that handle becomes a spectator; room presence lists the handle
once. Spectators receive the same scene and builds, but have no body, collision,
player input or build authority. The first connection retains priority even if
account verification finishes out of order. On disconnect, the earliest eligible
spectator takes the open slot. Rooms hold up to sixteen players (`MAX_PLAYERS`) and as many
spectators again. The second player to arrive starts a match; later arrivals drop into it on a
spawn ring facing the middle, and a departure only stops the match when it leaves one player alone.

In spectator freecam, WASD moves and the mouse aims. Fly forward while looking up or down to change altitude. It starts looking at the
active player. Handles use AC's canonical pixel font, exact casing, and saved
per-character colors from the handle-colors API.

8BitDo/standard gamepad: left stick moves, right stick looks, bottom face button
jumps, press the left face button to drop an item, top face button
switches first/third person, right face button cancels (held on a locked object, it removes it);
LB toggles the wrist. Typing still uses the keyboard.
In freecam, RB toggles auto-lock and A orbits a locked target. RT boosts the drone with a rising motor sound. View toggles fullscreen; Start
opens wrist history, and held it returns to the prompt ([INPUT.md](INPUT.md) has the whole table). Only the focused pane consumes controller
input. Deadzones suppress stick drift, actions trigger on press edges, and
unplugging clears movement. Chromium may require a button press before exposing
a newly connected controller.

Launch the live room fullscreen with
`RAX_FULLSCREEN=1 RAX_URL='http://127.0.0.1:8788/?room=studio' npm run rax:rig`.
The app opens one player view. Set `RAX_CLIENTS=2` for the tiled test rig.
The engine renders the room's join QR at top right, with a four-module white
quiet zone. Set `RAX_PUBLIC_URL` on a local server to the HTTPS address that
reaches that same server; public clients otherwise use their current origin.
HUD text and QR modules stay pixel-aligned, with 5% TV edge insets and responsive
sizes. Localhost links are never offered as join QR codes.
macOS uses fullscreen on the current desktop so switching panes retains focus.
`node rax/test/rig.mjs --layout-only --accounts --controls` checks duplicate-handle
spectating and simulated controller input through the native app.

Home reserves a short, pronounceable drone name such as `vemi` for each browser profile.
Reconnects and satellite rooms use the same reservation. Clearing the profile’s
Rax identity starts a new drone. Presence and walk reports show the drone name
and mark clients that identify themselves as FF1 artwork players. Existing drones keep their crash ledger when they receive a short name.

Browsers identifying as Lightpanda receive the static guide on game and spectator
pages. Rax closes their play sockets with code 4005 before they enter a room,
reserve a drone name or take a seat.

### Feral File Art Computer

The `rax-dev` MCP uses Node 22+ and `ff-cli` 4.3.0. Configure the FF1 with
`ff-cli setup`, then save its stable device ID with
`ff-cli device add --name art-computer --host http://<device-ip>:1111 --id <FF1-ID>`.
Set `RAX_FF1_DEVICE` if you use a different name.

- `rax_ff1_status` checks device identity, FF OS version and playback. For production playback it also lists drone names, handles, and rooms reported by FF1 clients on the production host. Render status 2 means the player loaded the item. Verify Rax drew the world on the TV.
- `rax_ff1_play` displays a signed 24-hour Rax playlist. `atBoot: true` also saves it as startup content using the FF1’s open LAN control. Confirm startup on the next boot.
- For development, set `RAX_FF1_DEV_URL` to a Rax server the device can reach and call `rax_ff1_play` with `development: true`. Use HTTPS for browser gamepad tests. The production sign-in QR requires a production Rax socket.
- The FF1 boot playlist uses `?console=ff1` so the native player recognizes the TV on a cold start. With no saved density the short edge gets 360 game pixels (640 × 360 on a 16:9 TV). The prompt that START lays over the game is drawn at the same density: it loads at it and follows it, and a change made on either side is kept here for both (`rax/prompt-layer.mjs`). Both cameras honor a saved density. The older embedded FF1 artwork player also automatically uses console controls. Other kiosks can set `window.raxConsole = true` before Rax loads. For a browser test, `?console=1` enables the console layout and `?console=0` restores windowed controls.
- FF OS 3.2.1 loads web artworks in a CEF Views worker. Its private device tree omits the host’s controller input devices. Its network policy also blocks connections to host loopback, including HTTP event streams opened by an HTTPS artwork. Bluetooth pairing on the FF1 alone gives the artwork no controller input. [FF1 native renderer](https://github.com/feral-file/ffos-user/blob/v3.2.1/components/feral-display/README.md) · [Device mounts](https://github.com/feral-file/ffos-user/blob/v3.2.1/components/feral-display/src/sandbox.cpp#L79-L89) · [Network policy](https://github.com/feral-file/ffos-user/blob/v3.2.1/components/feral-display/egress/main.go#L148-L166)
- For controller play, install the executable `rax/bin/ff1-rax-game` in `~/.local/bin` and `rax/bin/rax-game.service` in `~/.config/systemd/user`. The launcher opens plain `https://rax.ac/` and identifies the FF1 in Chromium’s user agent. The game selects its console layout automatically. Press A on each paired pad so the browser exposes it to the game. Run `systemctl --user daemon-reload`, then start the window with `systemctl --user start rax-game`. Stop it with `systemctl --user stop rax-game` to return to the artwork. [Open Rax in the FF1 console layout](https://rax.ac/?console=ff1)
- On an FF1 with PulseAudio, install `rax/bin/ff1-volume.py` and `rax/bin/ff1_caption.py` in `~/.local/bin` and `rax/bin/ff1-volume.service` in `~/.config/systemd/user`. Set `RAX_FF1_DEV_ORIGIN` to the exact development origin in the service environment if needed, then run `systemctl --user daemon-reload && systemctl --user enable --now ff1-volume`. To enable the bridge in that Rax browser profile, set `localStorage.setItem('rax:ff1-mixer', '1')` and reload. In a standalone browser that permits host loopback, the HUD follows the mixer over a local event stream. BlackShark consumer volume keys adjust the selected headset in two-point steps. Set `RAX_FF1_HEADSET_MIC=1` in the service environment for a local eight-segment RMS mic meter. After pairing @jeffrey, press **M** or tap the mic to toggle it. The current bridge verifies the active game session before opening the headset. The meter sends eight amplitude levels. For live captions, set `RAX_FF1_CAPTIONS=1` for the session and forward FF1 loopback port 18791 to a local `whisper-server` on Neo. The FF1 sends in-memory speech segments to Whisper and displays its text on the top bar.
- On the FF1, two visible gamepads split Rax side by side. A third pad opens a third seat. The status bar shows the pad and its connection type when known. With a seat open it says “connect pad to splitscreen.” If the artwork frame blocks gamepad input, the bar says so. One WebGPU canvas draws the local cameras. When one player dies, the survivor gets more room until respawn. The TV shares one status bar, clock, and debug chart. Hold both sticks on either pad to toggle debug for both. Each seat has its own controls, action rumble and identity. In a handle-only room, each player can sign in with their own on-screen pairing code. On the guest title, scan the code under raX or type the address beneath it. One remaining pad gets the full screen.
- To reconnect a Bluetooth pad automatically, install `rax/bin/ff1-pad-link.py` in `~/.local/bin` and `rax/bin/ff1-pad-link.service` in `~/.config/systemd/user`, then run `systemctl --user enable --now ff1-pad-link`. While no matching pad is connected, the service scans automatically. It retries a known Xbox or 8BitDo pad using its saved Bluetooth pairing. When the first controller connects, the service starts the installed Rax game window. With the FF1 powered on, press Xbox to wake a paired pad. After 180 seconds without controller input, the FF1 disconnects the idle pad and keeps its pairing. Held controls count as activity. Once the pad has stopped advertising, waking it makes it eligible for reconnection. The game’s status bar shows when the browser can read the pad. Set `RAX_FF1_PAD_NAMES` to a regular expression to match other pads.
- `node rax/test/ff1-embed-browser.mjs` checks that Rax connects and draws in a cross-origin artwork frame with gamepads blocked.
- `node rax/test/guest-title-browser.mjs` checks guest play and return to the title with a controller. `node rax/test/pair-code-browser.mjs` checks the confirmation voice and highlights against the rendered pixels.
- `node rax/test/guest-live-browser.mjs` checks the title and periodic broadcast sign with a local test camera that changes destinations and stops reporting.

### Signing a screen in from a phone

Type the four-digit address shown on the game screen (for example, `rax.ac/9411`) in a browser, or scan the QR. On the typed route, enter the separate confirmation code shown on the game screen. Opening
`https://rax.ac/pair#<code>` starts pairing in the same tab. Clicking the QR
in the game opens login on that device.

- With `RAX_PAIR_CLIENT_ID` set on the server, a scan starts an Auth0 device
  grant. Compare the eight characters on the game screen with the ones on
  `hi.aesthetic.computer` and confirm there. Rax polls Auth0, verifies the
  resulting account and seats its handle on the original socket. The game
  never receives an access token or a private device code. Use a dedicated
  public Native application with the Device Code grant, the AC login
  connections and client metadata `rax_pair=device` for the hosted template.
- Without that setting the phone uses its AC session or opens Universal Login
  with PKCE. Confirm the four digits on the phone against the game screen.
  The existing root callback forwards the transaction to the pairing page.
- Each QR contains a 42-bit random code in its fragment. It expires in two
  minutes and is consumed once. Closing or reloading the game invalidates its
  codes and stops any pending device grant. The server limits requests by IP
  and socket. Five failed token verifications discard the scanned code.
- An agent does the phone's part with `acin_pair` (`toolchain/mcp/acin-pair.mjs`):
  it reads the QR out of a Frame capture of the screen and posts the code with
  the shared `~/.ac-token`. `node toolchain/mcp/acin-pair.mjs <picture>` is the
  same from a shell.

Rotation bounds now evaluate sine/cosine over each actual angle interval. A small
leg swing no longer reserves a full circle and falsely crosses the floor. The
previously rejected Big friend source is a regression fixture; animations that
really cross the ground remain rejected.

## Under the prompt

rax is the world beneath the aesthetic.computer homepage. The prompt piece
draws rax's square reticle bottom-right of its curtain; a tap flies it to the
centre and `lib/rax-sheet.mjs` (the host, in bios) drops the prompt's paper
to uncover a same-origin frame of `/rax/?embed=prompt` parked beneath the
stage. The curtain is clear, so the world shows through it from the first
frame, bare of its HUD; the frame takes no seat until it is first opened and
is silent until then.

Hosted, the client says `rax:sheet:hello` when its script has run and
`rax:sheet:leave` when the player goes back: Escape with nothing open and
the mouse already free, or a tap on the rax label at the top left (the
system's label on every AC piece, SCREEN.md). The host answers with
`{ type: "rax:sheet", open }` as the paper moves. Back in the browser closes
the world too; the open world is one history entry at `/rax/`.

On rax.ac, Escape or the rax label opens `/prompt` over the live room.
On localhost, Rax waits for Prompt to signal it is ready. When running
the game alone, Escape releases the mouse and keeps the room open.
The embedded Prompt paints once while transparent, then pauses until opened.
Rax handles sign-in and returns to `/prompt`. Run
`node rax/test/prompt-account-browser.mjs` to check both paths in Chrome.

## Public links and tab icon

Rax serves the game, [how to play](https://rax.ac/about), the
[manual](https://rax.ac/manual) and [controls](https://rax.ac/io) from
the same release. Keep the canonical pages in `meta/sitemap.xml`,
`meta/llms.txt` and the Rax entry in `shared/public-products.mjs` together.
The AC directory advertises Rax’s own `/llms.txt`.

`node rax/bin/bake-favicon.mjs` draws both PNGs from the resting frame of
`favicon.mjs`. Keep the PNG address stable. The animation runs only in a
visible browser tab with motion enabled.

```sh
node --test rax/test/discovery.test.mjs rax/test/manual.test.mjs utilities/public-discovery.test.mjs
node rax/test/favicon-browser.mjs
```

## Origin and debug regions

Origin is a skate bowl afloat: the bowl is its own raft, a round tub in the sea. A swimmer jumps to leap out of the water, and with the butterfly wings on flaps up to the walkway. Its course follows the shared clock, and so do its slow spin, its drift off the course and its heave; the sea and the sky turn round the deck to match. `rax.state().voyage` reports latitude, longitude, heading and speed in metres per second, with `spin` (degrees from the course), `drift` (metres) and `heave` (metres).

Each player enters the bowl with a Pocket POVkite and adds one skateboard that anyone can ride. The glass, the headphones, the SMG and the wings are switched off (`glass.mjs` `GLASS_STANDS`, `bowl-walk.mjs` `PAD_ITEMS`). The southwest stone lends the Rox.

When the pool timer reaches zero, its face slides open and water spirals into slots around the trampoline. Each rebound adds one to your combo. Resting or leaving the mat clears it. Skateboards roll straight across.

Five seconds into the drain the cloth pulls back for eleven seconds. Drop through on foot to swim with the turtle under the deck. Look down or up as you swim forward to dive or rise. Tap Jump under the circle of light to spring out. You can stay after the trampoline returns. The next wave lifts you back to the court when the timer closes.

A body that goes over the rail is not lost. Its drone leaves it and keeps over the walkway on the body's bearing, with its string let down. That drone is the body's own camera, off the wrist, and the string is its lead: the picture is taken from it, looking down the string, until the body is back on the deck (`device.mjs` `stringView`). Hold the drop key (X, or the pad's drop) to climb the string, whatever is in the hand: nothing is dropped while the string is down. Hold jump as well to climb twice as fast. Let go to drop off; under the drone that is on to the deck (`rope.mjs`).

The keeper's agent can cut a box out of a running room with `node rax/bin/cut.mjs x y z w h d` (its middle, then its size, in metres). The room is told to stand clear and sees the box cordoned off for ten seconds (`--warn s` for another time). Then the floor, the solids and the drawing inside the box are gone for everyone, and the piece falls away. Nothing restarts. `--add x y z w h d` puts a box in the same way (`--color 4f7fb5` for its colour): it stands as a pale frame while the room is warned, then it is solid, with a top to stand on. `--undo c1` puts a cut back or takes addition `a2` out, `--undo all` every one, and no arguments lists them. Cuts are held by the running room and are not kept past a restart; to keep one, take the geometry out of the code. Things lying in a cut, and the paths of rounds through the floor, are not yet changed by it.

Rax shows a countdown before a planned restart. The room pauses, saves the scheme and reconnects players automatically. The next process uses the same state directory. It waits up to eight seconds for the players to return, then continues with those who arrived. Each verified account or returning guest gets its own seat and score. Only the server can confirm “Game resumed”. A save expires after one minute and is consumed once. A crash or an incompatible update can still start a fresh game.

Visual changes listed in `liveModules` in `browser-modules.mjs` reach connected pages over the room socket. If a change needs a page refresh, Rax waits for a break and shows a countdown. Starting another game cancels the countdown. All deadlines use the room clock.

Register browser files in `browser-modules.mjs`. The manual, map and native views use `live-pages.mjs` to read changed files without restarting the room. Keep simulation code in the server import graph. Run `node --test rax/test/{live-pages,page-build,release-follow,scheme-handoff}.test.mjs` to check those boundaries and the saved game. Run `node rax/test/update-handoff-browser.mjs` and `node rax/test/release-follow-browser.mjs` for the full browser flow.

After an update, @jeffrey sings a short change from the release in AesthetiVox. The words light up in time with the recording, as in Laklok chat. A muted screen waits for sound. Opening Rax normally skips the announcement. Use a short player-facing commit subject starting with `Rax:`, `Raxball:` or `Obby:` to include a change.

Start a local server with `RAX_DEBUG_REGIONS=cliffs npm run rax` to open the Dive cliffs at `/~dive`. The server sends its enabled regions to the page so room addresses, flight crossings and visible landmarks agree. The default world opens in the bowl.

## Toward unirax

One room now holds sixteen players. Snapshots are serialized once per room per tick.
In a local test on 2026-11-08, twelve sockets each held a seat at 61 snapshots
a second. Each snapshot was about 2.5 KB, or 150 KB/s per client before compression.

A single shared world for everyone ("unirax") needs four more things, in this order:

1. **Smaller snapshots.** Quantize positions and angles, send only fields that changed, and drop
   to 30 Hz for distant players. Bandwidth per client is the first wall, not CPU.
2. **Interest.** Send each client the players and objects near it, not the whole room.
3. **Cells.** Split the world into adjacent rooms, each its own authority, with players handed
   across an edge carrying their state. A cell is the unit that can move to a host near its players.
4. **Persistence per person.** Keep position, inventory and builds by handle, so leaving and
   returning lands you where you were.

Oskiewar's rollback lane does not carry over: it suits two seats on one engine. rax keeps one
authority per cell. See papers/arxiv-relay-rollback for both designs and the review questions.
