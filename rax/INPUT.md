---
ste: true
---

# The Rax IO Decree '26

Status: Required for all inputs, open for revision
Audience: Rax maintainers, scheme authors, players who compete  
Canonical file: `rax/INPUT.md`  
Sibling: `kidlisp/docs/core/kidlisp-decree-26.md`

## 1. Purpose

`The Rax IO Decree '26` defines player controls and feedback for Rax.

Every input path MUST follow this decree. This includes keyboard, mouse, trackpad, controller, touch, XR, accessibility controls and agents that drive a player. A scheme MUST document each override and restore the standard controls on exit.

An action MUST use the same equipment checks and produce the same result across devices. Each device CAN use a different gesture. An unassigned control MUST stay inactive. The HUD and accessible instructions MUST describe the active control.

### Guest play in Origin

Join the public bowl on the web to drive the shared RC car, run, jump, bop and play the Whistlegraph obby.
Both players need handles to score a bop on another player. On the first guest bop or a
blocked action, a three-second alarm in the centre says what needs a handle.

Movement stays live. Press H or select **Get a handle** to open signup after
the @ burst. Escape cancels the burst. Reduced motion shows a still @.

Click or tap the arcade or press F while aiming at it to play. The first
press on a sleeping radio opens the dial. Guests can use the clock and
volume. Changing the station for everyone needs a handle.

Spectators, Prompt previews and FF1 titles keep their controls.

### Golden eye title and pairing

The TV icon appears at the top right on FF1, in console mode or with a detected controller. Guests start on the gold eye. Tap Start to play as a guest when the play hint is visible. Hold Back (View) and Start together for 1.5 seconds to give up the guest body and return to the title.

Scan the QR under raX to sign in. The address stays quiet. While a confirmation is on screen, the game softly reads each character and highlights it. It pauses between groups and waits four seconds before repeating. Start cannot take a seat during confirmation.

On the signed-out title, show @whistlegraph once alongside the live TikTok, Twitch and YouTube destinations. Hide the sign during confirmation and when the camera stops reporting live destinations.

A, R3, B, Enter and Backspace leave the sign-in title in place. Hold Start alone or press Escape for Prompt. Double-tap View or press Shift+P to toggle world glass on WebGPU. Suppress gameplay, targeting and their hints here. Guest cameras never acquire targets. Preserve the player's tracking preference for play.

Keep the guest name and gold eye at bottom left and the Steam logo at bottom right. Both corners stay fixed as the HUD changes. On TV, press X or select the logo to show the Steam QR code. Press B or X to restore sign-in. Show one code at a time. On the web, select the logo to open Steam in a new tab. Hide the Steam control in the Steam launcher and during play.

Show the connected controller above the Steam control when space permits. Mirror both sticks, stick clicks, the D-pad, trigger pressure and buttons. The title uses distinct pixel art for the 8BitDo Ultimate 2 and Xbox, with the saved shell color when set.
The left stick and D-pad move the glass. The right stick adjusts its spread and height.

A button press sounds once and lights the QR frame. Keep the code fixed. With reduced motion, the glass stays still.

Hold L3 + R3 for 600 ms to toggle performance stats. Hold Start for 700 ms to return to Prompt.
For a signed-in player, hold View + Start for 1500 ms to sign out of this screen.
View + D-pad up or down changes density. Hold all four face buttons for fullscreen.

### Gold eye spectator controls

In Origin, a guest with a gold eye can watch the bowl without a seat. The view controls below apply outside TV mode.

| Action | Keyboard and mouse | Standard controller | Touch |
| --- | --- | --- | --- |
| Change view | Click the world or press V | Tap Y | Tap the gold eye or the world |
| Return to Prompt | Press Escape or click the upper-left corner | Hold START | Tap the upper-left corner |

Each press hops to the next view. Turn on Reduce Motion to skip the hop animation. Orbit the first player, follow each active player in turn, then see the bowl from above. The next press returns to orbit. In an empty bowl, alternate between orbit and the view from above.

When the player focuses on a public screen, orbit and follow show that screen. The account mirror and the live camera follow the same rule. The player keeps control. The view from above and the standby camera stay in place.

The SVG crosshair follows a mouse or trackpad. Keep the center clear on touchscreens. On other screens, center the crosshair until the mouse moves.

On touchscreens, show only the gold eye button. Spread two fingers to zoom in. Pinch to zoom out. Each viewer controls their own zoom. The shared eye grows with the highest zoom on that shot.

Show the change-view hint for the mouse and controller. The gold eye MUST leave the mouse free. It MUST NOT take a seat, steer a drone or select a target.

The title, login code, chat, wrist, menus and Prompt take priority. A tap on a link or another control MUST only activate that control. A drag, a pinch or a canceled touch MUST NOT select another camera.

### Player controls and platform layouts

| Action | Xbox | Keyboard and mouse | Phone | Tablet |
| --- | --- | --- | --- | --- |
| Focus a display | Aim + tap RB | Aim + F or E | Aim + focus | Aim + focus |
| Zoom in a display | Click L3 for 2×, squeeze LT | Wheel or hold Z | Tap 2x or 1x | Tap 2x or 1x |
| Press a panel | Right stick + A, R3 or RT | Point + click | Touch the panel | Touch the panel |
| Leave a display | B or RB | Escape or F | Back | Back |
| Use a Gib sample | Aim + X or RT | Click or aim + F or E | Tap the sample | Tap the sample |
| Move between sample options | D-pad | Arrows or Tab | Tap the option | Tap the option |
| Move menu focus | D-pad or left stick | Arrows or Tab | Tap the option | Tap the option |
| Select a menu item | A or R3 | Enter, Space or click | Tap | Tap |
| Inspect the print | X or L3 | Z or click Print | Tap Print | Tap Print |
| Go back one level | B | Escape or Backspace | Back | Back |
| Change jukebox game | LB or RB alone | `[` or `]` | Tap side arrow | Tap side arrow |
| Play an Oskie game | Both sticks and game buttons | Game keys | Touch the game | Touch the game |
| Leave an Oskie game | View | Escape | Back | Back |
| Ride a skateboard | Walk onto it | Walk onto it | Walk onto it | Walk onto it |
| Ollie | A or R3 | Tap S twice | Ollie | Ollie |
| Jump off | Click L3 | Space | Jump off | Jump off |
| Step off | Tap Y | B | — | — |
| Move | Left stick | WASD | Drag the left stick | Drag the left stick |
| Look | Right stick | Mouse or arrows | Swipe right side | Swipe right side |
| Reach or use | RT | F or E | Use | Use |
| Fire | RT | F or E | Fire | Fire |
| Mount or leave a monowheel | Y | B | Ride | Ride |
| Jump | A or R3 | Space | Jump | Jump |
| Catch or release the high bar | A or R3 | Space | Jump | Jump |
| Pump the swing | Left stick forward and back | W and S | Left stick up and down | Left stick up and down |
| Shimmy along the bar | Left stick left or right | A or D | Left stick left or right | Left stick left or right |
| Tuck on the bar | Hold B | Hold Shift, C or Left Ctrl | Hold Duck | Hold Duck |
| Drop from the high bar | X | X | Drop | Drop |
| Dash on foot | Tilt the left stick and click L3 | Tap W, A, S or D twice | — | — |
| Duck on foot | Tap B to toggle | Hold C, Shift or Left Ctrl | Hold Duck | Hold Duck |
| Duck on a skateboard | Hold B | Hold Shift | Hold Duck | Hold Duck |
| Sit still on foot | Hold B for 550 ms | — | — | — |
| Lie flat / go limp | Double / triple tap B | Double / triple tap a duck key | Double / triple tap Duck | Double / triple tap Duck |
| Pull camera back | Y + left stick down | Wheel down past 1× | Pinch together | Pinch together |
| Bring camera in | Y + left stick up | Wheel up | Spread fingers | Spread fingers |
| Drop held item | Tap X | Tap X | Drop | Drop |
| Say something | — | T | Talk | Talk |
| Open equipped wrist | Hold LB | Hold R or tap Tab without a target | Tap the watch | Tap the watch |
| Serve RAX BALL at the west stone | RT | F, O or / | Tap the stone | Tap the stone |
| Make a snowball (holiday bowl, on snow) | RT | Click, F or E | Snowball | Snowball |
| Draw back and throw it | Hold RT, let go | Hold click, F or E, let go | Hold Throw, let go | Hold Throw, let go |
| Pet Raxbear beside you, with empty hands | RT | Click, F or E | Pet | Pet |
| Take a ribbon, let go of it | A | Space | Jump | Jump |
| Focus No Paint | Aim at the picture and press RT | Click the picture or aim and press F | Tap the picture | Tap the picture |
| Choose No or Paint in focus | B or A, or stick and RT | N or P, arrows and Enter, or click | Tap a choice | Tap a choice |
| Draw a Raxette saber at the east wall just south of the radio | RT | Click, F, O or / | Tap the rack | Tap the rack |
| Strike with a saber | RT | Click, F or E | Strike | Strike |
| Parry with a saber | Hold B and press RT | Hold Shift and press F | Hold Duck and tap Strike | Hold Duck and tap Strike |
| Start or join Rocket Fight at the southwest stone | RT | Click, F, O or / | Tap the rocket | Tap the rocket |
| Fire a rocket | RT | Click, F or E | Fire | Fire |
| Return the Rox in solo play | X | X | Drop | Drop |
| Raise OBBY at the butterfly stone | RT | Click, F, O or / | Tap the stone | Tap the stone |
| Start Sad Campfire at the southwest campfire stone | RT | Click, F, O or / | Tap the stone | Tap the stone |
| Jump to the next Campfire pad | A or R3 | Space | Jump | Jump |
| Start or join Freaky Flowers at the south stone | RT | Click, F, O or / | Tap the stone | Tap the stone |
| Start Flying Heads at the northeast head stone | RT | Click, F, O or / | Tap the stone | Tap the stone |
| Step through the Jungle window at the west-northwest palm | RT | Click, F, O or / | Tap the window | Tap the window |
| Fire the jungle shotgun | RT | Click, F or E | Fire | Fire |
| Enter Fungushead's room at the north picture with empty hands | RT | Click, F, O or / | Tap the window | Tap the window |
| Return to Raxbowl through the window on the south wall | RT | Click, F, O or / | Tap the window | Tap the window |
| Switch body and drone | Hold Y for 0.7 s and release | Q or hold Y | — | — |
| Take control while “Just watching” | Hold Y until the hint says Release, then let go | Q | Tap Play here | Tap Play here |
| Focus as a drone | Aim + X | Aim + F | Aim + focus | Aim + focus |
| Return to Prompt | Hold Start | Escape | Tap upper left | Tap upper left |

An em dash means no dedicated control. Close the current display or menu first to return to Prompt.

R3 is a second A button in Rax. A focused Oskie game receives the original stick clicks.

Enter `rax highbar` to walk to the north rim in either practice mode. Steer to cancel the walk.
Jump into reach with empty hands to catch the bar. You can release Jump before you reach it. Hold Duck before contact to skip the catch.

Move left or right to shimmy. Hold Duck to tuck your knees and turn faster. Release Duck to extend your legs.
Switch direction at each high point. When the cue turns gold, hold that direction for giants.

Jump again as you rise to fly off in a layout. Use Drop to let go without a launch. In first person, your view turns with you until you land. You can look as far as either end of the bar until you let go.

Everyone shares one RC car in either bowl mode. Enter `rax rc` to walk to the remote. Tap Y to take it. X also takes it if you wear no gear.

Fire (F, E, click or RT) moves into the car's camera. Use WASD, arrow keys or the left stick to drive. Space or A jumps and Shift or RT boosts. Drive up the dry wall at speed to catch air off the lip.

B, Backspace, Escape or the pad Back button returns to your body. X drops the remote. On touch use Take, Drive, Boost, Jump, Back and Drop. The car goes away during bowl games.

Away from vehicles and the remote, tap Y with empty hands for Build. Click or tap a preset, or use the arrows and Enter. On a pad point the stick at KidLisp and press A. A typed $code and Enter places the piece directly. F enters or leaves the screen.

The Xbox column uses standard gamepad positions. On PlayStation use Cross, Circle, Square and Triangle for A, B, X and Y.
Use R1 for RB and L2 for LT. On a standard Nintendo layout use button positions. The bottom button acts as A.

On an M30, Z focuses, C presses, X + Y gives the L3 click and X + R zooms. Tap X alone to drop.

Guests and signed-in players start in third person in the bowl. The **Pocket POVkite** flies behind you. Reel it in for first person. Pull back from 1× to launch it again. On touch, lift both fingers between launch and adjustment.

The kite drifts and tilts. Zoom in to steady it. Reduce Motion keeps the view steady. Other players see the kite and its string. Shots pass through both. The kite grants no wrist controls or free flight.

Put on a wrist drone to return to first person. While you wear it, the same gestures fly that drone. A protected court or a fixed camera keeps its own view.

A player who pulls the camera back still controls the body. A free drone moves independently.
The wheel is the only direct mouse or keyboard control for third person.

A Y tap uses a nearby vehicle or RC handset first. In the bowl with empty hands, tap Y away from vehicles to build. Outside the bowl the controller tap still changes view. Idle time MUST NOT change your view mode or launch either device. Spectator tours are separate.

This decree covers
- the bindings of the pad, the keys, the mouse and the glass
- the numbers that define the feel
- the rules that a binding must obey
- the places that are reserved for actions that rax does not have

The code obeys this file. If the code and this file disagree, one of them has a defect.

## 2. Versioning Model

- A decree has a year: `'26`, `'27`, `'28`.
- The owner can freeze this edition. Until then, use section 13 to change it.
- A later decree MUST publish the bindings that it adds, moves and removes.

Terms:
- MUST: the code obeys the sentence, and a test can fail on it.
- CAN: the sentence gives a permission.
- NOTE: the sentence gives a reason or a fact. It is not a rule.

## 3. Conformance Levels

A build of rax CAN claim one or more levels:

1. `Pad`: sections 5 and 9 are true for a standard pad.
2. `Keys`: sections 6 and 9 are true for a keyboard and a mouse.
3. `Glass`: sections 7 and 9 are true for a touch screen.
4. `Feel`: each number in section 8 is in the file that the row names.

Claim format: `Rax IO Decree '26: Pad + Keys + Glass + Feel`.

## 4. Words

- A body is a player on foot.
- A drone is the eye of a person who has no body in the room.
- A lock tracks a combat target. Focus a screen directly to use it. Screens and ordinary objects stay outside the target cycle.
- The lens is the zoom. A closed lens is the largest zoom.
- A tap is a press that ends before the hold time.
- A hold is a press that continues for the hold time. A meter shows its progress.
- A latch stays on after the button is released.
- Standalone: rax is the top page. Hosted: rax is in a frame below the AC prompt.

On a fresh visit, the kite follows you down from the sky.
Reduced motion skips the drop. When you return from Prompt, you keep your place.
Roll the mouse wheel up to zoom in and down to zoom out.

A wash can bring one `$tab` drone into the bowl. Walk or swim within 1.5 m to wear it.

Drop other gear first, then press X to pull it off with your right hand.
Step away before you take it again. Another player can take it immediately.

The bowl defaults to `RAX_BOWL_WRIST=pickup`. Use `attached` for a permanent wrist or `off` for none.
In the water, hold X to pull yourself onto the walkway.

**🪞 Just watching** means another screen controls your player. Press **Q**
or tap **Play here** to take control. On a controller, hold **Y** until
the hint says **Release**, then let go. In the bowl, clicking or moving
in the focused tab also takes control.

In the practice bowl, approach the carved figure in the west wall.
When the hatch is ready, click or press **F**, **O** or **/** on a keyboard.
On a controller, it shows **RT** or the equivalent button (**C** on an M30).

Press the indicated button to serve. The hint disappears when the countdown starts or you leave the stone.
RAX BALL and wrist Train share a 3, 2, 1 countdown. Run into the ball to kick it through the hatch.
The last player to touch it scores. Mint arrows track the ball, gold points to the hatch and pink marks opponents.

The blue pointer marks your row. The mint strip follows the last kick and turns gold for a goal.
Land on another player to bop them. Each bop bounces you high enough to chain another. Steer away to land.
The board shows the chain beside your bops. Goals come first and bops break ties.
Both totals carry across serves until you leave. Return to the stone to check the standings and serve again.

With a handle, enter `rax jungle-door` or `rax fungushead-door` to approach a window.
Look through it from the bank or the water. Press **F** or **RT**, click or tap the
window to step through. Use the same control at the window behind you to step home.
Drop a held item with **X** or tap **Drop** before entering the drawing or a battlefield.

Enter `rax jungle` to start the trail directly.
Run over coins to reload your shotgun. When a tiger or panther roars, fire before it pounces.
One bite sends you back to the bowl. Collect all 60 coins and defeat all 7 cats to open the chest.
Each runner collects their own coins. The group shares the cat count.
Walk up to the unlocked chest to put on the gold medallion.
Go around the chest and step into the opening behind it to return to the bowl.

Enter `rax raxette` or walk to the crossed sabers on the east wall in Origin, south of the radio.
Walk or swim up empty-handed. Click, tap or press **F** or **RT** to take one saber.
Press **X** or tap **Drop** to return it while you wait.

A second player takes the other saber. Both players face each other with 100 health.
Wait for the three-count.

Press **F**, click, press **RT** or tap **Strike** to slash.
Move forward as you strike to thrust. Strike in the air to cut down.
Hold Duck and strike to parry before a hit. Strike again after a parry to hit back.

If both blades land together, they clash. Neither player loses health.
When either player dies, the other wins. Both sabers return to the wall.
If either player leaves, the duel ends without a winner.
With the accessible controls, walk to **Raxette saber rack**, then choose **Use**.

Enter `rax rocket-fight` or walk to the rocket between Raxball and Freaky Flower.
Click, tap or press **F** or **RT**. The door slides open and the Rox pops out.

Press **F**, click, press **RT** or tap **Fire** to practice alone.
On the stone floor, fire at your feet to jump. The blast can hurt you.
Rockets bounce off the open trampoline and can hit you or your opponent.
Press **X** or tap **Drop** to return the Rox.

When a second player takes a Rox, both players get full health and five rockets.
Wait for the three-count. Step sideways to dodge. The first knockout wins.
With the accessible controls, walk to **Rocket Fight panel**, then choose **Use**.

Approach the faint Freaky Flowers lettering on the south wall empty-handed.
One press faces you toward First Freak and gives each player without a saber a flower gun.
The FF card shows the flower's number and name.
Hold fire and press Tab to track the three outer parts, the face, then the stem.
When the rising note sounds or the mouth glows, take a short step sideways.
Later flowers send fireballs down both sides. Slip between them. Breaking the face stops new shots.
Each win returns your old item. Press the stone within a minute to fight the next flower.
Press X to sit out and get your item back early.
Press the stone to rejoin or start playing after a late arrival.
If everyone falls, press the stone within a minute to retry that flower.
With the accessible controls, walk to **flower stone**, then choose **Use**.
Choose **Step left** or **Step right** when you hear the warning.

In Origin, press the campfire on the southwest bank to start *Sad Campfire*.
Jump to the pad with the mint rim. The arrows point to it when it’s out of sight.
All 32 pads stay fixed above the bowl. Hold Jump to pull up if you catch a rim.
The first person to land on the last pad gets a torch.

In Origin, press the butterfly etched just right of the north mirror. The first step rises on your right.
Stand on a pad to fill its dark groove with pink. The wall and your score follow the stroke.
Jump over the rim of each stone. Its sides and underside are solid, even at the tips of the stars.
Follow the arrows to the crystal. Release movement to brake and ride the stone. Aim ahead
of the faster stones near the top. Catch a lower stone or risk falling onto the spikes on the pool floor.
Both hands catch the rim if you walk off, run into the side or miss a landing by less than 60 cm.
You can strafe into a catch or fall straight down without steering.
Hold Jump (A, Space or the touch button) to fill the green bar before the gold one runs out.
Release Jump and you slip back down. Press Duck to let go or hold it to slide past.
Jumping away clears the rim on the way up.
The 20 stones follow the Whistlegraph score for *butterfly cosplayer pop!* @jeffrey sings each part in AesthetiVox. Stay on a stone to hold the vowel.
The last foot off a pad plays the sound and stroke backwards. Hop back on to reverse direction again.
Land in the center for a louder voice or near the rim for a soft one. Your count shows the last stone you landed on.
Reach the crystal to win. The spikes sink and the course folds away after the celebration.
Press the butterfly stone again to restart.
When everyone leaves an unfinished climb, the OBBY RESET bar counts down 30 seconds.
Land on a stone or grab its rim to cancel the countdown.
At zero, the spiral folds down from the summit and the spikes sink into the pool.

Choose **Multiplayer** on No Paint or enter `rax nopaint` to reach the shared screen during open practice in Origin.
Spectators can tap, click or scan the QR code to sign in. Playing takes a handle.
Aim at the picture and press **F** to focus, even while swimming. Each round starts on blank paper.
**No** skips the current brush. **Paint** keeps the frame the room is showing.
Press **N** or controller **B** for No. Press **P** or controller **A** for Paint.
You can also tap or click a choice, or select with left and right and confirm with **Enter** or **RT**.
The room plays the original button sound for the first answer. In close-up you also hear the next brush.
Press **Escape** or **View** to step back. From the bowl you can choose directly
by jumping at a button, clicking it, tapping it, or aiming at it and pressing **F** or **RT**.
With accessible controls, walk to **No button** or **Paint button** and choose **Use**.
The screen stays visible to everybody. Walking past a button leaves it alone.
At 37 accepted marks, the next press after ten seconds starts a new painting.

Press F at the jukebox on the southwest wall or enter `rax jukebox`.
The idle display changes games every twelve seconds. Focus holds the game.
Tap the side arrows or use the brackets or bumpers to switch.
Custom `.oskie` files keep their own keys and buttons.

Choose COP or enter `rax cop`.
Fire to start. Click or drag over drones, use arrows and Space, or aim
with either stick and fire with RT. Tag all 24 before the ride ends.
Fire again to replay. Escape or View leaves the stone.
Enter `rax island-crisis` or `rax bell-garden` for those games.

Six other rides use the same controls. Choose one on the jukebox or
enter `rax floss-boss`, `rax egg-moon`, `rax sock-hop`, `rax croak`,
`rax ghost-post` or `rax cow-tow`. Fire to start the 30-second ride.
Release and fire again after the high scores appear to replay.

Walk onto a skateboard or a pair of roller skates to ride.
Waves scatter pickups around the rim. Look for the pink and mint
boots there. Skates turn tighter than a board. Press B to step off.

Nighttime spray waves bring a dark can with mint rings unless someone
already holds one. Its pale green paint glows after dark.
The patterned can alternates between rainbow and zebra. Rainbow fades
through colors. Zebra paints black and white stripes.

Walk over a spray can to pick it up. Drag on the marble with
a mouse or finger. In mouse-look, hold the left button and turn. F, E or
RT also spray. Aim up to send paint over the bowl. It falls and splashes
where it lands, even after you let go.

Hold right-click or Z to aim. Scroll or press up/down to change the width.
Shift-scroll or press left/right to turn the fan. On a pad, hold LT and
use the D-pad. While painting on glass, drag a second finger up/down for
size or left/right to turn. The sight shows the color and shape.
Move closer for a thin line. Hold still to build up color in the drifting mist.
Press X to drop the can. Listen for a foghorn and look offshore. Two blasts warn of burning oil every fourth wave. Jump the flaming edge. Touching it kills you.

Walking and running put two steps on each heartbeat. The second foot plays
the snare. A slow shuffle takes one step per beat.

## 5. Pad

### 5.1 Button table

Press a controller button or move a stick to switch to controller controls and hints. Moving the mouse restores your previous mouse-look or free-cursor mode.

The pad uses the `standard` layout of the Gamepad API. `rax/controller.mjs` reads each index.
`BUTTON` in that file has the same names and the same indexes as this table.
`Field` is the field of the sample that the button sets. `Edge` is the moment when the field is set.

| Button | Index | Field | Edge | Body on foot |
| --- | --- | --- | --- | --- |
| A | 0 | jump | press | Jump on foot. Ollie on a skateboard. Press a screen or a panel. Select the item in focus. |
| B | 1 | cancel | press | Go back one menu level. In Raxette, hold B and press RT to parry. On foot, tap to duck or stand. Hold B for 550 ms at rest to sit cross-legged. Walk or jump to stand. Cancel a build. Tap B to release a lock. With empty hands, aim at your build, hold RB and hold B for 600 ms to remove it. On the skateboard, hold to duck. Duck before an ollie to jump higher. Use **A**, **R3**, a double tap of **S** or the Ollie button. To jump clear, click **L3**, press **Space** or tap the pal above the empty board. The board rolls on. |
| X | 2 | prompt | press | Return a saber or Rox before the duel starts. Use the Gib sample in your sights. Drop one item or, with empty hands, step off the board. Hold RT and press X to throw the item. |
| Y | 3 | cameraRelease | release | Tap to board or leave a vehicle, take a nearby remote or open Build in the bowl. Else switch first/third person. Hold Y and move the left stick to adjust distance. Hold for 0.7 s without adjustment to switch roles when eligible. |
| LB | 4 | wrist | press | Hold to raise the wrist. Tap to close. |
| RB | 5 | focus | press | Tap to enter an aimed display or leave a focused display. Otherwise toggle combat tracking. Tap again within 150 ms to restore your previous aim. Hold for 180 ms to select a nearby enemy or, with a gun, another player. |
| LT | 6 | lt | analog | Squeeze to zoom with any loadout. In third person you zoom through the flying camera. Release for 1x. B cancels aim even with LT held. |
| RT | 7 | rt | analog | Use the Gib sample in your sights. Draw a saber at the rack south of the radio or strike during a duel. Raise OBBY at the butterfly stone, serve RAX BALL at the west stone or start Flying Heads at the northeast stone. Elsewhere, punch when empty on foot (one punch, the right hand). An aimed gun or nade takes priority. With a gun, release and squeeze to fire. With a nade, release after pickup, hold again to draw back and see the path, then release to throw. |
| VIEW | 8 | swap | release | Double-tap to toggle world glass on WebGPU. Hold View alone for 600 ms, then release to toggle fullscreen. Tap to step camera distance in third person or toggle fullscreen in other views. View + D-pad up/down changes density. |
| START | 9 | start | release | Tap to play from the TV title or open the wrist’s `$` tab in play. Hold for Prompt. |
| L3 | 10 | zoomClick | press | Inspect the selected print. Toggle 2× inside a display. Jump off a skateboard with your momentum. On foot, tilt and click to dash. |
| R3 | 11 | jump | press | Same as A for jump, ollie, select, press and hold. With an active FF1 voice connection, a tap acts on release and a 1.2 s hold toggles voice. |
| DUP | 12 | dup | press | Move menu focus up. Open Train in drone mode over the bowl. |
| DDOWN | 13 | ddown | press | Move menu focus down. On foot, reserve this for Ping (section 11). |
| DLEFT | 14 | dleft | press | Move menu focus left. With a lock, select the previous target. Otherwise board a nearby vehicle or step off. |
| DRIGHT | 15 | dright | press | Move menu focus right. Open the wrist’s `$` tab. With a lock, select the next combat target. |
| HOME | 16 | none | none | Nothing. A tap belongs to Slab (rule R9). |

Sticks:
- The left stick moves the body. Its reach selects the pace (section 8.3). With empty hands in third person, WASD and the left stick turn the body toward the direction you move on screen. Press S or pull back to run toward the camera. The right stick orbits independently. You keep your view when you walk. Picking up a weapon restores aimed movement. An empty-handed third-person lock keeps the camera orbit and shows an open targeting diamond.
- The right stick turns the eye.

Chords:
- On WebGPU, press VIEW again within 300 ms of releasing it to toggle world glass. A single tap waits out that window. Other renderers act immediately.
- VIEW held + DUP makes the picture sharper. VIEW held + DDOWN makes it more coarse. That VIEW does not fill the screen when it is released.
- Hold VIEW + START together for 1500 ms. A shorter press of both does nothing. For a TV guest in play, the meter says “title” and the hold releases the seat. For a signed-in player, the meter says “log out”. A television forgets its paired sign-in, as `forget tv` does at the prompt. A page with its own account signs that account out. macOS can take this chord for its own controller shortcuts.
- Hold A + B + X + Y together for 600 ms to toggle full screen once, on the same meter. While all four are down none acts alone (B's remove, X's drop, Y's drone). A browser can refuse full screen from a pad; the log says `full screen refused`.
- Hold L3 + R3 (both sticks pressed in) together for 600 ms to toggle debug once. Release both to rearm. (It was VIEW + START until 2026-11-30, which macOS's own controller shortcuts took.)
- Hold Y and push the left stick up to move from behind the body into first person. Keep pushing to aim down the sights of a held gun. Empty hands stop at 1×. Push down to back through first person and out again. Releasing Y after adjusting keeps the chosen view.

On the balloon stage, squeeze RT, click the left mouse button, or press E or F. The hand reaches up to 2.4 m and grasps the gun after 0.45 s.

Walk within 56 cm for a quick grab in 0.13 s. Release RT and squeeze again to fire.

### Movement tricks

On foot, tilt the left stick and click L3 to dash in that direction. Diagonals have the same speed. A click at centre has no effect.

You can also tap the same direction twice within a quarter second to dash. Release the key or let the stick return to centre between taps.

After a jump or dash, press Space, A or R3 anytime before landing to double jump. Holding the button gives one jump.

After 2.5 seconds without movement, show WASD or the left stick again, even after the guide ends. On a stickless controller, use D-pad up and down for forward and back, and L or R for sideways movement. Flip and link prompts repeat the same movement control.

In the AC app and under the prompt, Ctrl or Cmd with +, − or 0 enlarges pixels, shrinks them or resets the density. The top of the screen briefly shows the new density. Left Ctrl works as a duck key only in a standalone browser.

Hold J to go limp. Your head and first-person view turn with your torso. Release J to straighten and swim or stand.

Double-tap B on the ground to lie prone and crawl. In the air, double-tap B to lay out flat. Triple-tap B to stay limp on the ground or in the air. Tap B again to straighten. C, Shift and left Ctrl use the same gesture on keys. A hard flat or head-first landing costs health, and a fatal impact leaves a ragdoll to watch.

| Move | Xbox | Keyboard |
| --- | --- | --- |
| Slide | Tap B while running. | Press C, Shift or Left Ctrl while running. |
| Air or swimming flip | Hold B and point the left stick. | Hold C, Shift or Left Ctrl and use WASD. |
| Air tuck | In the air, hold B with the left stick centred. | In the air, hold C, Shift or Left Ctrl with WASD released. |
| Wall run and wall jump | Jump alongside a wall and hold the left stick forward along it. Tap A again to kick away. | Jump alongside a wall and hold W along it. Tap Space again to kick away. |

On foot, tap B once to stay down. Tap it again after the trick window to stand.
Hold B at rest for 550 ms to sit. Walk or jump to get up.

On a keyboard or touch screen, hold the duck control and release it to stand.
Two quick presses lie flat. Three go limp. Tap again to stand.
On a skateboard, hold B, Shift or Duck. Release to stand.

Hold duck alone in midair to tuck or in water to dive. In water, hold B with the left stick or C with WASD to link flips. Release either control to finish the series.

Point forward for a frontflip, back for a backflip, or sideways for a sideflip. Diagonal input tilts the axis. Hold both controls through a turn to start another if you have enough airtime. Change direction between turns to mix flips. Centre the stick or release WASD to finish in a tuck.

Hit a wall, floor or ceiling mid-flip for a **self bop**. To hit the floor, start the flip late on the way down. You bounce away, hear a pop and Prutti calls “Self bop!” With a handle you earn one bop per turn. Hard landings can still hurt.

The speedometer reads miles per hour on a skateboard, monowheel, pair of roller skates, boat, balloon, and drone. It includes vertical speed. In drone mode the lower-center dash shows speed in mph, rotor speed in rpm and altitude in feet. A hard floor landing while laid out starts costing health around 28 game mph. Head-first contact starts around 18 mph and can end a run around 35 mph. After a fatal landing, you have four seconds to enter the Gib Room. The trampoline absorbs the fall.

### Tower arrangements

The eye-level screen southwest of the centre changes the game for the whole room. Aim at a row and press **RT** or **E**, or click or tap the row. The active row is marked.

| Arrangement | On the roof |
| --- | --- |
| Sampler | The marble bowl, gun rack, radio, balloons, boards, chalk and small trampoline. |
| Tower Trampoline | A 28 m circular cloth mat. Both loose and equipped guns clear when the mat takes over. Hold **A** or **Space** through contact to spring back up. |
| Flying Heads | Face the Red Head between the mirror and radio with empty hands. Press the stone to start enemy waves for everyone. A team wipe returns the bowl to practice. |

Choosing a different row stops the current arrangement and starts the selected one.

### Office patrol

Walk to the southeast lip of the roof and cross the stair bridge. Follow the stairs down the outside of the building and turn through the doorway on the bottom landing. Entering starts a shared fight with three office soldiers. Teammates can join by walking in. Use your equipped gun, or get close and punch with **RT**, **E**, or a click. Defeat all three to clear the office, then take the same stairs back up. After everyone leaves, entering again starts another patrol. The stairway is open in all three roof arrangements.

### Sidewalk chalk

Jump onto the mint **CLEAN** pad beside the chalk to wipe chalk, blood and skid marks from the shared marble roof.

Choose a stick from the two rows of cream, coral, gold, mint, sky, lilac and rose chalk northwest of the practice bowl’s center. Walk over it or reach with **RT** or keyboard **E**. In Flying Heads the seven sticks ride the center deck. Marks on each of the nine stone tops move with that platform. Aim at nearby marble or stone, squeeze **RT** and move the right stick to draw. A light squeeze leaves a faint line and a full squeeze deposits dense pigment. Mouse and touch draw at full pressure. In mouse-look, hold the primary button and look around. With a free pointer or a touchscreen, drag directly on the bowl. In third person with a free mouse pointer, drag a path across the bowl. Your character runs along it and finishes the stroke after you release. Use a movement key to take over. Lift between strokes. Each stick keeps its pigment and wears independently. Other players can pick up a different color and draw alongside you. Press **X** to drop the chalk.

Chalk settles into the marble grain across the floor, banks and lip. Cross chalk colours to brighten the overlap. Rubber scuffs darken what lies beneath. Footprints, blood and rubber collect in the order they land. Slide on foot to leave two scuffs. Each grounded skateboard wheel leaves a faint track. Hard carves and slides leave darker arcs. A monowheel leaves one tyre track when braking or carving hard. Everyone sees the same painted surface when they enter the bowl, including after a server restart.

### Trampoline

In the open bowl, the centre mat pulls back five seconds after the pool timer reaches zero. Drop through on foot before the drain ends. Swim forward and look down to dive or up to rise. Under the circle of light, tap **Space**, **A** or **Jump** to spring out, even after the mat returns.

Walk up the steps on the west side of the orange-rimmed trampoline northeast of the bowl’s centre. You can also walk underneath the frame. Hold **A** or **Space** as your feet touch the mat. The bar fills as the cloth compresses, and the mat springs back automatically. Catch the start of contact for maximum lift. A later squeeze gives a smaller push. You can keep holding through successive landings to climb higher. Listen for the downward pitch on compression and the wobble on rebound. The centre gives the most lift. Duck on the mat and release duck for a higher starting bounce.

### 5.2 Hold, tap, latch

| Button | Tap | Hold | Hold time |
| --- | --- | --- | --- |
| X, carrying gear or riding a board | drop once | no repeat | — |
| B, on foot without a lock | toggle duck | sit while still | 550 ms |
| B, on a skateboard | — | duck until release | — |
| RB | enter or leave a display, otherwise toggle auto-lock | lock on to the nearest enemy | 180 ms |
| START, standalone | toggle wrist history | go to the prompt | `HOLD_MS.leave` |
| START, guest TV title | play as a guest | go to the prompt | `HOLD_MS.leave` |
| Y | use a vehicle or remote, build in the bowl or change the camera | become a drone; as a drone, take your body back | `HOLD_MS.drone` |

- The trigger of a gun has travel (section 8.5). It is not a tap and not a hold.

### 5.3 Other contexts

| Context | Difference from the body on foot |
| --- | --- |
| Menu | Move focus with the D-pad or left stick. A or R3 selects. B goes back one level. |
| Gib Room | Aim at a sample and press X or RT. Use the D-pad to move focus and A or R3 to select. Both sticks still control your player. X or L3 shows the print. Select Get QR to pay on your phone. |
| Display | Aim at a panel, standing screen or display wall. Tap RB in a body or X as a drone. B or RB leaves an ordinary display. |
| Oskie game | The focused game receives both sticks, stick clicks, D-pad, triggers, bumpers, A, B, X, Y and Menu. In built-in games a single bumper changes titles. Press View to leave. Game controls take priority over Rax shortcuts. |
| Skateboard | A or R3 ollies. L3 jumps off. Y steps off. A display takes priority while focused. |
| Raxette | Press RT to take one saber. After the countdown press RT to slash, move forward with RT to thrust, jump and press RT to cut down, or hold B and press RT to parry. |
| Rocket Fight | Press RT to take a Rox. Release and press RT to fire. Press X to return the Rox in solo play. |
| RAX BALL | At the west stone, press RT to serve when the hatch is ready. The countdown prevents a second serve. |
| Golden eye at the bowl | Tap Start to play or scan the QR to sign in. |
| Drone | Press X to enter or leave a display. Point at a nearby drone and press B to warp to it. From open space, B takes you home. RT boosts forward. Boost into a balloon to pop it. Hold Y and push the left stick to zoom. Hold and release Y with the stick centered to take a body. VIEW fills the screen on windowed devices. Hold L3 + R3 for debug. |
| Lift | DUP and DDOWN select a floor. A hold repeats. VIEW held + D-pad is the density, as on foot. |
| Balloon | Press A beside the string to grab it. Stick forward climbs, back descends and sideways steers. Press A at the knot to vault onto the crown, or lower down to let go. Duck on the crown to hang underneath again. |
| Down | Respawn is automatic. The wrist opens afterward. B closes it. |
| wrist `$` tab | Move the wrist pointer with the left stick. A or RT chooses. B or START closes. |
| Wrist | Left stick points. Right stick walks. LT zooms at the pointer. A or RT pushes. B leaves. Map shows your heading and distance to the roof edge. The $ tab restores builds. |
| Screen (gone into) | Left stick looks around. In Bell Garden it walks the character instead. Right stick moves the pointer. RT or A presses. L3 is a 2x zoom. B or RB leaves. On the tabletop radio, DUP and DDOWN select a station and A or RT tunes it. |
| Build ring | Right stick points. A adds a choice. B undoes. X submits the choices. |
| Chalk mode | RT held draws. X builds. B cancels. |
| Flat scheme (`bop`) | Left stick left and right walks. A or stick up jumps. Stick down ducks. |

- NOTE: Hosted, the prompt page (`system/public/aesthetic.computer/lib/rax-sheet.mjs`) leaves START to rax while the paper is down. START has the same meaning hosted and standalone. A START held for 2 s lifts the paper if rax does not answer.
- NOTE: Standalone (rax.ac, the FF1), held START lays the prompt over the game, and a press of START on that prompt returns to the game, signed in or not (`rax-sheet.mjs` `overGame`).
- NOTE: A pad that has no sticks has its own layout (`PROFILES` in `rax/controller.mjs`). X doubles as a modifier there, so a solo tap drops on release.

### 5.4 Menu focus

Use the game pixel grid for the menu and its focus outline.
One D-pad press or one tilt of the left stick moves focus one step.
Center the stick before the next step. Keep focus at the edge of a row.
A or R3 selects the item in focus. B goes back one level.

A menu owns the controls until it closes. Discard held A and B on exit.
Keep View + D-pad up or down for pixel density. The gold eye title and
a game inside a display keep their own controls.

## 6. Keys and Mouse

### Gib Room

Steer from the first stroke or fall. Use WASD, the arrows or the left stick.
Aim with the mouse or right stick. On touch, move with the left stick and swipe to aim.

In water, swim through the blue ring within four seconds of flatline.
Space or A lifts you. C, Shift, Left Ctrl or B takes you down.

After any other death, move forward through the red ring. C, Shift, Left
Ctrl or B speeds up the fall. Miss the entrance to respawn as usual.

Both rings form the **o** in **gib shop**. They lead to the same shared
room at `0,-4,0`. Hold the stick or keys to walk through the door.
Only you see your print. Visit `rax.ac/~gib` to browse without a print.

Walk or run past the tables to the **o** in **rax bowl** at the far end. Drop through it to
return. Space or A jumps. You can turn back to browse any table.

Click a sample or aim at it and press F, E, X or RT. Its options appear
beside it. Use the arrows, Tab or D-pad to move focus. Press Enter, Space,
A or R3 to select. Walk with WASD or the left stick. Turn away or walk
past the sample to close its controls.

Choose a color and size for the Gib T. The print includes your @handle
and its colors if you have one. Select **Print** or press X, L3 or Z to see the image.
Escape, Backspace or B goes back one step.

Select **Pop** twice to spend 8 banked bops on a lollipop. It disappears
from your shop and stays in your mouth, even after you leave and return.

Select **Sunglasses** on the table past the Gib T. Pick a color, select
**Get** and confirm to spend 16 banked bops for all five colors. Change the
color or close the tag to cancel. After you buy them, select **Wear** or
**Take off** at the table for free. In the shop or bowl, type `/shades` to cycle
or add `rose`, `dark`, `blue`, `yellow`, `orange` or `off`.

Other players can see your eyes through the rose lenses. In first person,
turn to see your face in the glass.

For **Handle colors**, support AC for $8 a month. Select
**Subscribe** or **Get QR**. Sign in to AC on the device you use to pay.
The handle editor opens after you subscribe.

For the shirt, select **Checkout** or **Get QR** to upload the image. On TV,
scan the code with your phone. On desktop, **Checkout** opens Stripe in a
new tab and leaves a link and code beside the sample. On a phone it opens
Stripe directly.

On Steam, select a print to see your local **Gib pic**. Press B or Escape
to return.

### Steam menu

Escape, the upper-left raX control and holding Start open the game menu
where the web version would open the AC prompt. F10 or View + Start
also opens the menu. The in-game build prompt stays on G.

### On foot

| Input | Edge | Body on foot |
| --- | --- | --- |
| W A S D | hold | Move at the full pace. |
| F, O or / | press | Serve RAX BALL at the west stone, take a Rox at the southwest stone, draw a saber south of the radio or start Flying Heads at the northeast stone. At a window, step through to the room you see. Face its south window to step home. In chat, these keys type text. |
| M or tap the mic beside the portrait | press | As @jeffrey, toggle the microphone for private live captions. It starts off. |
| Either Shift | hold | Duck on foot. Release to stand. |
| Mouse | analog | Turn the eye. The pointer must be locked. |
| Arrow keys | hold | Turn and tilt, including while reading the wrist. |
| Space | press | Jump off a skateboard or jump on foot. Held in the air: climb a ledge. |
| Left mouse button | press, hold | On the balloon stage, reach for the gun in view. With an item in hand, use it or fire it. An SMG repeats. |
| Middle mouse button | press | Toggle tracking as a drone or with a gun. Empty-handed clicks leave tracking unchanged. It does not fire. |
| Free mouse look control | Drag or double-click | Drag the mint brackets (the crosshair with a gun) to choose a spot. Double-click anywhere in the world to face that spot and resume mouse-look. |
| Right mouse button | hold | Close the lens. |
| Z | hold | Close the lens. |
| Wheel, first person | latch | Close and open the lens. It stays where you leave it. |
| Wheel, third person | analog | Move the camera in and out. |
| Caps Lock | on / off | Track the nearest eligible combat target. With a gun, you can target enemies and other players. In Flying Heads, you can also track enemies with empty hands or find your raised gun between waves. Office fights and drone training allow their active enemies. Turn Caps Lock off to release. |
| F, E | press | Enter or leave a screen, interact, or use the item in hand. |
| F or E, saber in hand | press | Slash. Move forward to thrust. Strike in the air to cut down. Hold Shift, C or Left Ctrl and strike to parry. |
| X, item in hand | press | Return a saber or Rox before the duel starts. After the second draw, keep it until the duel ends. Drop other items. Hold Use and press X to throw it. |
| X, riding with empty hands | press | Drop the board. |
| Alt / Option | hold with WASD | Walk upright. |
| C or Left Ctrl | hold | Duck on foot. Release to stand. |
| H | press | With Get a handle visible, start signup. Ignore H while typing or choosing a shop option. |
| G | press | Open the build prompt while standing with the gun put away. |
| C | hold | Draw chalk. |
| R | hold | Hold to raise the wrist. Tap to close. It starts on XYZ and remembers the last page. Shift + R plays the last game. |
| Y | press, hold | Tap to board or leave a vehicle, take a nearby remote or open Build in the bowl. Hold 0.7 s to switch roles when eligible. |
| V | press | No action while seated. As a bowl guest, cycle spectator shots. Shift+V requests VR. |
| Q | press | Switch between body and free drone when eligible. |
| B | press | Board or leave a vehicle. |
| T, Enter | press | T opens chat. Enter presses the aimed panel, asks for a floor in the lift, or opens chat. It does not fire a gun. |
| K | press | Toggle the camera and any sharing. In Times Tower or near the trampoline, K controls the announcer unless you chose a sharing mode, opened a facecam address or have an active puppet. Use /facecam to start there. |
| /facecam or tap the puppet | chat or tap | Enter /facecam preview to see the puppet. Tap it or enter /facecam to start or stop the camera. Keep both shoulders in view to track them. |
| /facecam public, /facecam private | chat | Make K share your puppet with spectators, attract screens and stream cameras in this room, or keep it private. Saves your choice for your signed-in handle in this browser and applies it to any active puppet. |
| /facecam live, /facecam on | chat | Share your signed-in puppet or track privately for this session. K stops both. |
| /tiktok or tap the TikTok badge | chat or tap | As @jeffrey in Origin, check the camera and GPU cost. Tap Cancel or type /tiktok off to stop and pause. Use /tiktok on to resume. Tap Center or type /tiktok center to open LIVE Center. |
| /livevoice off, /livevoice on | chat | Mute or resume incoming viewer voices in this tab. The text stays visible. |
| Wheel, swipe, arrows, Page Up / Down | chat | Scroll through the chat received in this tab. Up and down move one row. Home and End jump to the first and latest messages when the input is empty. |
| /wave, /cheer, /point, /clap, /tap | chat | An emote: the body does it with its arms, and everyone in the room sees it. /point points where you look; /tap taps the shoulder of someone just in front of you. Nothing is said in chat. |
| Tab, `$` | press | With a lock on, Tab releases it and stops tracking. With a gun in hand and no lock, Tab hunts: it tracks the nearest target. Otherwise Tab raises or lowers the wrist on its last page (R always does). `$` opens Builds. On a standalone debug server, the time tab sets the shared simulation speed. |
| Delete, Backspace | press | Aim at a build and press twice to remove it. |
| `[`, `]` | press | Standalone: change the density. With a lock, select the previous or next combat target. |
| `?` (Shift + `/`) | press | Show or hide the full list of keys. |
| Backquote | press | Toggle the debug layer. |
| Shift+P | press | Toggle world glass on WebGPU. It starts on, smoothing jagged edges and softening peripheral detail. The HUD stays sharp. |
| Backslash | press | Toggle outline rendering. The world and HUD follow the system light or dark appearance. |
| Shift+Backslash | press in debug | Cycle a standalone debug server through 1×, ½×, ¼×, and ⅛× simulation speed. |
| Escape | press | Open Prompt over the running room. Sound continues. If local Prompt is unavailable, release the mouse and stay in Rax. |

- On a balloon string, W and S climb and descend. A and D steer. Space catches a nearby string, vaults at the knot, or releases elsewhere. Duck on the crown to squash the balloon. Release to rebound, or move backward while ducking to climb down.
- Acquiring a target with Caps Lock, a click or Tab MUST NOT fire. Only a use press repeats an SMG.
- Scrolling back from ADS or in from third person clicks into first person at 1.0×. Start a new scroll to continue through it.
- With the wrist drone equipped, scroll back from 2.5× aim through 1× to raise your watch. Pull slowly to hold a takeoff drawing on the watch face. Keep pulling to launch, or scroll forward through docking into aim. Pause near 1× to settle in first person. Pause at the midpoint of the wrist flight and it eases the rest of the way in the direction you scrolled. Elsewhere it holds its pose, with the propellers idling once unfolded. The meter reads wrist distance to the left and zoom to the right. The wristband’s blip points toward the drone, with an up or down chevron for elevation. The drawings sound a rising chord on takeoff and the same chord in reverse on return.
- As a free drone, scroll in to scan and out to widen the lens.
- As a drone: E is fast, F enters a screen or fills the window, B warps to the drone under the reticle or goes home from open space.
- After a death the body respawns automatically. The wrist then plays the last few seconds with game audio and a close-up of the impact. Tap the film to pause or play, drag to scratch, or seek on the bottom rail. Escape closes the wrist.
- NOTE: A piece that takes the keyboard gets each key before rax. Only Escape and Tab stay with rax.

## 7. Glass

In the Gib Room, tap a sample and choose an option beside it. Tap **Print** to inspect your image. Tap **Checkout**, **Subscribe** or **Get QR** at the sample. Use the left stick to walk away.

Desktop keeps its mouse and keyboard controls when you use a pen display, drawing tablet or touchscreen. Pen strokes still draw on panels.

Phones and tablets use the left stick to move and the right side to look. A tap on the ground leaves you still.

### iPhone and iPad

Use the shorter viewport edge after rotation or split view. Below 600 CSS pixels, use the iPhone layout.
Use 68 pixel squares with a 10 pixel margin on iPhone. Use 80 pixel squares with a 20 pixel margin on iPad.

Keep Play here wide enough for its label.
Change the sprite on press. Keep the pose for 110 ms after release. End the input immediately.

Keep Jump at the lower right and Duck to its left. Use the row above for equipment. Put Talk after the equipment. A tap opens the chat line and the keyboard. Both rows stay above the home indicator and inside the safe area.

If another screen controls your player in the bowl, tap **Play here** to take control. Keep the colors unchanged. Hide the zoom bar and the microphone start hint while you watch.

Keep the center of the view clear. Show a small aim point with a gun.

On foot, tap the pal in the air to jump. Tap Jump again anytime before landing to double jump.

Hold the down arrow to duck and release it to stand. Double-tap Duck to go prone or lay out in the air. Triple-tap Duck to go limp. Tap Duck again to stand after the combo ends.

Show the next moves above the buttons during a press and for three seconds after release.
On a skateboard, tap the rider above the empty board to jump off. If the board was on the ground, tap Jump again to double jump. Tap the rider on the tilted board to ollie. Hold Duck to load the jump.

At the crossed sabers, tap to draw one. Tap Drop to return it while you wait.
When the second player draws, Strike replaces Drop. Hold Duck and tap Strike to parry.

Tap the rocket to take a Rox. Tap Fire to shoot or Drop to return the Rox.
When a second player joins Rocket Fight, hide Drop.

When the player aims at a display, show the Focus eye in place of the Drop hand.

Inside a display show only the Back arrow and the next zoom level in a magnifier. Touch the panel directly to use it.
A button owns its finger until release. Cancel releases held keys and discards taps.
Hide play buttons on the title, in menus and on controller input.

### 7.1 Movement and aim

On a phone or tablet, start in third person. The view rises as you descend
into Origin. A camera swipe takes over at once. Either thumb can go down first.
Each keeps its job even if it crosses the center. A tap or hold on the
ground leaves the player still.

| Input | Body on foot |
| --- | --- |
| Drag on the lower left | Move relative to the camera. Drag farther to run. Lift to stop. |
| Swipe the right or upper part of the screen | Turn and tilt. Lift to stop turning. |
| Jump | Jump or double jump. Land on a player to bop them. |
| Blue hand | Reach for a nearby object or use what you hold. Aim at a stone to activate it. |
| Sight | Fire an equipped gun. Hold for automatic fire on weapons that support it. |
| Drag from Jump, Use or Fire | Aim while holding the button. |
| Ride | Board a nearby vehicle or leave it. Walk onto a skateboard to ride. |
| Two fingers outside the movement area | Pinch to pull the camera back. Spread to bring it closer. |
| Tap your watch | Open the wrist. Tap the open wrist to press there or tap outside to close it. |
| Touch a display | Use the display directly. |
| Top left block | Go to Prompt. |

### 7.2 Drone and spectator

In drone view, touch the world to fly forward. Drag that finger to look as you fly. Lift to release the throttle.
Spectators use the gold eye controls in section 1.

## 8. Numbers

Each row gives the file and the text that holds the number. `rax/test/input-decree.test.mjs` fails if the text is not in the file.

### 8.1 Sticks

| Number | Value | File | Text |
| --- | --- | --- | --- |
| Initial learned dead zones, left and right | 0.10, 0.08 | controller.mjs | `FIRST = [0.1, 0.08]` |
| Wired 8BitDo Ultimate 2, both sticks | 0.005 | controller.mjs | `ULTIMATE_2_USB_DEADZONE = 0.005` |
| Bluetooth 8BitDo Ultimate 2, both sticks | 0.07 | controller.mjs | `ULTIMATE_2_BT_DEADZONE = 0.07` |
| Smallest learned dead zone | 0.03 | controller.mjs | `DEADZONE_MIN = 0.03` |
| Frames at rest before the stick is learned | 90 | controller.mjs | `REST_FRAMES = 90` |
| Outer limit | 0.97 | controller.mjs | `OUTER = 0.97` |
| Look curve exponent | 1.6 | controller.mjs | `LOOK_CURVE = 1.6` |
| Rim for the turn boost | 0.92 | controller.mjs | `TURN_RIM = 0.92` |
| Turn boost and its ramp | +1x in 0.25 s | controller.mjs | `TURN_BOOST = 1, TURN_RAMP = 0.25` |

- A dead zone is a circle. The travel outside it is scaled to the full range.
- The wired Ultimate 2 (2dc8:310b) and the raw Bluetooth mapping use hardware zero on both sticks. A held push never becomes the new center.
- Other sticks learn their rest point after 90 still frames. Their dead zone is twice the noise plus 0.03, capped at the initial value.
- Each stick uses its own dead zone before Rax compares simultaneous controllers.
- The look curve applies to the length of the stick vector, not to each axis.
- No filter smooths a stick.

### 8.2 Look

| Number | Value | File | Text |
| --- | --- | --- | --- |
| Stick yaw | 150 degrees per second | controller.mjs | `stickYaw: 150` |
| Stick pitch | 100 degrees per second | controller.mjs | `stickPitch: 100` |
| Mouse | 0.12 degrees per count | controller.mjs | `mouse: 0.12` |
| Trackpad | 0.14 to 0.27 degrees per count | client.mjs | `0.14 * (1 + 0.9 * smooth(speed / 2.5))` |
| Arrow keys, yaw and pitch | 130 and 90 degrees per second | controller.mjs | `arrowYaw: 130, arrowPitch: 90` |
| Finger | 0.45 degrees per pixel in play | controller.mjs | `finger: 0.45` |
| Wrist drag | 0.25 degrees per pixel | controller.mjs | `drag: 0.25` |
| Free mouse drag | 0.09 degrees per pixel | controller.mjs | `tap: 0.09` |
| Pitch limit | 85 degrees up and down | client.mjs | `gamepad.lookY * LOOK.stickPitch * dt, -85, 85` |

- The yaw doubles after 0.25 s with the stick past the rim. It returns immediately when the stick comes in.
- The pitch has no boost.
- These rates are one table, `LOOK` in controller.mjs. Uni's cockpit reads the same table, so the ship and the body turn alike.
- Rax has no invert-Y and no sensitivity setting (section 11).
- Rax has no `aim assist` (section 11). A lock tracks a selected combat target.

### 8.3 Pace

| Number | Value | File | Text |
| --- | --- | --- | --- |
| Full speed (sprint) | 10 m/s | world.mjs | `runSpeed: 10` |
| Stick walk, to 0.42 of reach | 0.32 of full, 3.2 m/s | controller.mjs | `walk: [0.42, 0.32]` |
| Stick jog, to 0.84 of reach | 0.65 of full, 6.5 m/s | controller.mjs | `run: [0.84, 0.65]` |
| Stick sprint, to the rim | 1.0 of full, 10 m/s | controller.mjs | `sprint: [1, 1]` |
| Blend between two paces | 0.1 of reach | controller.mjs | `GAIT_JOIN = 0.1` |
| Pace while ducking | 5 m/s | ../system/public/aesthetic.computer/lib/pmove.mjs | `walkSpeed: 5` |
| Pace with a gun and a closed lens | 0.45 of pace | client.mjs | `AIM_PACE = 0.45` |
| Zoom at which that pace is reached | 2.2x | client.mjs | `AIM_FULL = 2.2` |
| Ground acceleration | 14 | world.mjs | `groundAccel: 14` |
| Ground friction | 8 | world.mjs | `groundFriction: 8` |
| Air acceleration | 35 | world.mjs | `airAccel: 35` |
| Sprint from rest | 10 m/s in 7 ticks | test/gait.test.mjs | `a sprint is 10 m/s in seven ticks` |
| Stop from a sprint | 0.81 m | test/gait.test.mjs | `stops in 0.81 m` |

- WASD moves at full speed while standing. Alt walks upright. Hold C, Left Ctrl or either Shift to duck.
- Push the left stick to its rim for full speed.
- The pace with a gun applies only when the item in hand is a gun.

### 8.4 Jump

| Number | Value | File | Text |
| --- | --- | --- | --- |
| Jump velocity | 10 m/s | world.mjs | `jumpVelocity: 10` |
| Gravity | 28 m/s² | world.mjs | `gravity: 28` |
| Double jump | 10 m/s upward | footwork.mjs | `airLift: 10` |
| Quick second ground jump | +3 m/s within 0.4 s of takeoff | world.mjs | `doubleJump: 3, doubleWindow: 0.4` |
| Ledge reach | 1.5 m | world.mjs | `LEDGE_REACH = 1.5` |
| Reach of a jump from a sprint | 7 m | test/gait.test.mjs | `a running jump carries 7 m` |

- A jump is a press. A held button MUST NOT jump again when the body lands.
- After a jump or dash on foot, press jump once more anytime before landing. The second jump has full lift even in a long fall. Wings flap instead and a wall run gives a wall kick.
- After a jump off the home roof, steer into the building wall to catch it. Keep pressing inward to climb and pull over the rim. Add sideways movement to traverse. Release or steer away to drop.
- A held jump counts in the air, where it climbs a ledge, and on a monowheel.
- Outside the Botbop arena and active RAX BALL play, hold jump as you land on a head to bounce high enough to bop it again. Release for a normal bounce or steer away to land and bank the combo.
- NOTE: the height of one jump is 10² / (2 x 28) = 1.79 m. This value is calculated, not measured.

### 8.5 Lens and trigger

| Number | Value | File | Text |
| --- | --- | --- | --- |
| Largest zoom | 2.5x | screen-lod.mjs | `MAX_FOCUS_ZOOM = 2.5` |
| LT pressure at which the lens starts | 0.06 | client.mjs | `gamepad.lt > 0.06` |
| Trigger break | 0.62 | controller.mjs | `TRIGGER_BREAK = 0.62` |
| Trigger reset | 0.30 | controller.mjs | `TRIGGER_RESET = 0.3` |
| Time between SMG rounds | 0.09 s | match.mjs | `AUTO_SECONDS = 0.09` |
| Camera distances, third person | 2, 4, 7, 11 m | client.mjs | `BOOM_STEPS = [2, 4, 7, 11]` |

- The lens divides the turn rate of the stick, the mouse, the arrow keys, the finger and the gyro by the zoom.
- The final round leaves an empty gun in hand. The clip flashes `THROW!` until a fresh use press throws it. In Flying Heads, the drop control tosses a loaded gun too. A thrown gun damages the enemy it hits and ends your lock.
- LT is analog. The zoom follows the pressure. Z and the right mouse button give the full pressure.
- A gun fires when RT passes the break. It does not fire again until RT is below the reset.
- An SMG repeats while RT stays above the reset after a break.

### 8.6 Hold and tap

| Number | Value | File | Text |
| --- | --- | --- | --- |
| Hold R or LB to open the wrist | 520 ms | controller.mjs | `wrist: 520` |
| RB + hold B to remove | 600 ms | controller.mjs | `remove: 600` |
| Hold START to leave | 700 ms | controller.mjs | `leave: 700` |
| Hold Y for a drone | 700 ms | controller.mjs | `drone: 700` |
| VIEW double-tap window | 300 ms | controller.mjs | `VIEW_DOUBLE_MS = 300` |
| Hold A + B + X + Y for full screen | 600 ms | controller.mjs | `full: 600` |
| Hold VIEW + START for the title or sign-out | 1500 ms | controller.mjs | `signOut: 1500` |
| Shortest hold that shows the meter | 110 ms | client.mjs | `now - since < 110` |
| Tap on glass, longest time | 280 ms | touch.mjs | `TAP_MS = 280` |
| Tap on glass, longest travel | 12 px | touch.mjs | `TAP_PX = 12` |

### 8.7 Clock and network

| Number | Value | File | Text |
| --- | --- | --- | --- |
| Tick rate | 60 Hz | world.mjs | `HZ = 60` |
| Commands that the client can run ahead | 240 | world.mjs | `HORIZON = 240` |
| Commands in one message | 12 | match.mjs | `INPUT_BATCH = 12` |

- The client samples the pad one time for each picture frame.
- The client makes one command for each tick. A command has a number, the yaw, the pitch, the move and the buttons.
- The client moves its own body with each command immediately. It does not wait for the server.
- The server runs each command one time, in order.
- When the server answers, the client takes the server state and runs again the commands that the server did not see (`reconcile` in `rax/net.mjs`).

## 9. Rules

- R1. The core MUST agree with the genre. The core is this list:
  - Pad: the left stick moves, the right stick looks, LT aims, RT fires, A jumps.
  - Keys: W A S D moves, Space jumps, hold Alt to walk or C to duck, Escape goes back.
  - Mouse: the mouse looks, the left button fires, the right button aims.
- R2. X drops once per press. Holding RB and B to remove your build fills the central meter. Holding START fills its upper-left badge and plays a left-panned ding when the prompt opens.
- R3. Each binding that a legend shows MUST be read by code. Each binding that code reads MUST be in this file.
- R4. An analog control MUST stay analog. LT gives a zoom in proportion. The left stick gives a pace in proportion.
- R5. A tap and a hold of one button MUST NOT have opposite results. The hold is the stronger form of the tap, or the tap does nothing.
- R6. The pad, the keys and the glass MUST each reach each action that a body needs to play: move, look, jump, use, lock, build and leave.
- R7. One trigger has one break and one reset for all guns.
- R8. A control that changes with context MUST be named in section 5.3.
- R9. HOME belongs to Slab. START and VIEW act individually on release. The debug chord is L3 + R3; while it is held neither stick click acts alone.
- R10. The debug layer MUST NOT be on one button of the pad.
- R11. The speed of a player who uses the default controls MUST NOT become slower because of a new binding.

## 10. Comparison

Sources, read 2026-11-29:
- Call of Duty: Black Ops 6 and Warzone: https://www.thegamer.com/call-of-duty-black-ops-6-keybinds-controller-buttons-guide/
- Fortnite, Builder Pro: https://dotesports.com/fortnite/news/the-best-fortnite-controller-settings-and-sensitivity-configuration and https://keymap.io/controls/fortnite/
- Apex Legends: https://help.ea.com/en/articles/apex-legends/pc-and-controller-settings/
- Halo Infinite: https://www.halopedia.org/HINF:Control_schemes
- Destiny 2: https://www.mejoress.com/destiny-2-controls-pc-playstation-xbox/
- Counter-Strike 2: https://www.bisecthosting.com/blog/counter-strike-2-cs2-controls-mouse-keyboard-pc

Pad:

| Action | CoD | Fortnite | Apex | Halo | Destiny 2 | Rax | Verdict |
| --- | --- | --- | --- | --- | --- | --- | --- |
| Move, look | LS, RS | LS, RS | LS, RS | LS, RS | LS, RS | LS, RS | Same |
| Aim | LT | LT | LT | LT | LT | LT, analog | Same |
| Fire | RT | RT | RT | RT | RT | RT | Same |
| Jump | A | A | A | A | A | A or R3 | R3 also jumps. |
| Sprint | L3 | L3 | L3 | L3 | L3 | Left stick rim | Analog |
| Duck | B | R3 | B | B | B | Tap B to toggle on foot | Hold B on a skateboard |
| Reload | X | X | X | X | X | none. X drops gear. | Reserved |
| Melee | R3 | Y | R3 | R3 | RB | none. R3 acts as A. | No melee button |
| Weapon change | Y | LB, RB | Y | Y | Y | none. Y uses a vehicle or remote, builds in the bowl or changes the camera. | Different. Rax has one item in hand and two views. |
| Build | none | B | none | none | none | Y in the bowl | G opens the text prompt. |
| Ping | D-pad up | D-pad left | RB | D-pad up | none | none | Reserved |
| Menu | Menu | Menu | Menu | Menu | Menu | START tap: wrist `$` tab | Same place |
| Map, scores | View | View | View | View | View | Hold LB and select Map or Scores | Requires a wrist. |

Keys and mouse:

| Action | CoD | Fortnite | Apex | Halo | Destiny 2 | CS2 | Rax | Verdict |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| Move | WASD | WASD | WASD | WASD | WASD | WASD | WASD | Same |
| Fire | LMB | LMB | LMB | LMB | LMB | LMB | LMB | Same |
| Aim | RMB | RMB | RMB | RMB | RMB | RMB | RMB, Z | Same |
| Jump | Space | Space | Space | Space | Space | Space | Space | Same |
| Shift | sprint | sprint | sprint | sprint | sprint | walk | duck | Standing uses the top speed. |
| Duck | C | Ctrl | C, Ctrl | Ctrl | Ctrl | Ctrl | C, Shift or Left Ctrl | Hold to duck. |
| Reload | R | R | R | R | R | R | none. R is the wrist. | Different |
| Interact | F | E | E | E | E | E | F, E | Same |
| Melee | V | F | V | F | C | none | none | Reserved |
| Weapon change | wheel, 1 2 | wheel, 1 to 5 | wheel | wheel, V | wheel, 1 2 3 | wheel, 1 to 5 | none. The wheel is the lens. | Different |
| Drop | none | none | none | none | none | G | Tap X | Different |
| Chat | Enter | Enter | Enter | Y | Enter | Y | Enter, T | Same |
| Scores | Tab | Tab | Tab | Tab | Tab | Tab | Hold R, select Scores | On the wrist. |
| Menu | Esc | Esc | Esc | Esc | Esc | Esc | Esc opens Prompt | Different. Rax has no pause. |

- NOTE: some rows of the sources came from memory and not from the page: the hold of LT and RMB in CoD, and VIEW and Menu in CoD. The Fortnite sources disagree on the build keys.

## 11. Reserved Places

Rax does not have these actions. If a later change adds one, it MUST use the place in this table.

| Action | Pad | Keys and mouse | Note |
| --- | --- | --- | --- |
| Reload | X tap, with a gun in hand | R, and the wrist moves to another key | X tap in hand is empty for this. |
| Melee | — | Mouse button 4 | R3 acts as A. |
| Weapon change | DUP next, hold Y is not available | 1 to 5 | The wheel stays the lens. |
| Ping | DDOWN | Middle mouse button | |
| Scores | START tap and Tab, in a scheme that has scores | Tab | The wrist `$` tab stays on DRIGHT and `$`. |
| Invert-Y | a setting, no binding | a setting, no binding | Apply it where section 8.2 has the rates. |
| Sensitivity | a setting, no binding | a setting, no binding | A multiplier on the rates of section 8.2. |
| Aim assist | pad only, off by default | none | Apply it in `client.mjs` where the stick turns the eye. |

## 12. Conformance Test Suite

`rax/test/input-decree.test.mjs` holds the code to this file:
- It reads the table of 5.1 and compares each index with `BUTTON` in `rax/controller.mjs`.
- It presses each button on a `Controller` and checks the field and the edge of the row.
- It reads each table of section 8 and checks that the text is in the file.
- It checks the chords, the latch, the hold times and the trigger.

The legends are in `rax/view.mjs` (`LEGEND`, `DRONE_LEGEND`, `sticklessLegend`, `sticklessDrone`) and in each scheme (`rax/bop.mjs`).

Run `node rax/test/no-paint-browser.mjs` with the No Paint product mounted to try two players, touch, keyboard, RT, simultaneous choices, jumps and late arrival.

Run `node rax/test/rc-browser.mjs` to drive in focused Raxbowl. Set `RAX_BOWL_MODE=open` to check the `rax rc` approach in the open bowl. Set `RAX_PHONE=1` to test touch controls.

Run `node rax/test/high-bar-browser.mjs` to test the catch, tuck, shimmy, drop, two giants and a layout dismount. Set `RAX_PAD=1` for a gamepad or `RAX_PHONE=1` for touch.

Run `node rax/test/raxette-browser.mjs` to play a local Raxette duel.
Set `RAX_ROCKET_FIGHT=1` to test solo play and a two-player Rocket Fight.
Set `RAXETTE_INPUT` to `click`, `pad`, `touch` or `use` for other controls.

Use `node rax/test/gib-t-browser.mjs` for web controls. Set `GIB_T_FF1=1` for the TV and phone test. Set `GIB_T_MOBILE=1` for the touch test. All use a local Stripe fixture.

## 13. How to Change This Decree

1. Name the action, eligible state, gesture and cancellation rule. Check each input path in the player controls table. Change the binding in the code.
2. Change the row in this file in the same commit.
3. Update the HUD, legends, manual and accessible canvas text in the same commit.
4. Change or add the test in the same commit.
5. If the action comes from section 11, move its row to section 5, 6 or 7.
6. Run `node --test rax/test/input-decree.test.mjs`.
7. Run `npm run ste -- rax/INPUT.md`.
8. For camera or wrist changes, run `node rax/test/bowl-wrist-browser.mjs` and `node rax/test/povkite-browser.mjs`.

## 14. Open Items

- A pad that has no sticks drops on a tap of X.
- Keys have no full screen for a body. The pad has no chat.
- No person played this layout before the decree was written. The numbers of section 8 come from the code, not from play.

### Drone practice

The west wall panel serves the ball and receives it. Drone training requires the wrist. Sign in to start a scheme by menu or throw. Hold Y (keyboard Q) for drone mode, open Train with D-pad Up (T), move left/right between fields, change Weapon or Gibs with up/down, then choose Start. The drone approaches in blue, dispenses the weapon in yellow, takes position in orange and turns red to attack. A thrown gun that hits a drone piloted from another screen on your account also starts a scheme with that gun. The scheme headline above the crosshair shows the drone, Gib count and next action when the phase changes. Between events it settles to elapsed time and one action. A body hit scores one Gib. Each fan can be knocked off separately, weakening lift and steering. Losing the last fan also counts as a Gib. Each Gib chimes and brings back the headline. The result shows the final score for six seconds. A winning drone returns and spins in its normal finish. A solo win stows it until you hold Y or press Q. Other pilots keep their drones. When your magazine empties, the drone returns in yellow with a fresh weapon. The kill count carries over. Dying ends the scheme. Reopen Train to restart or finish.

### Skateboards and monowheels

In the full practice setup, two monowheels and a skateboard park on the west side. Walk onto the skateboard. To mount a monowheel, tap **Y**, D-pad left or keyboard **B** nearby.

The view stays as it was: first person, or third person while your device is out. Scroll down to extend the kite or wrist camera. Scroll up to bring it back. Tap **Y**, D-pad left or keyboard **B** to step off either board. A tap on a loose board also walks over and mounts it.

On a monowheel, point the left stick or **WASD** toward your destination on screen. The monowheel carves toward that heading, whatever way the camera faces. Release to coast and orbit with the right stick, mouse or arrow keys. **A** or **Space** jumps.

On a monowheel, hold controller **B** or keyboard **Shift** through a curved bank to pump for speed. Holding more than 7 m/s for 0.9 seconds charges turbo. Full throttle then accelerates toward 89 mph on level ground. The teal dash shows mph and turbo charge. The park motor hum rises an octave in turbo, which carries through jumps. Slowing down on the ground clears turbo.

On the skateboard, hold the left stick forward or **W** to push at a steady cadence on flat ground. Press **X** with empty hands to drop the board. The board points where you look when you mount. The amber dash shows mph and whether you are pushing, rolling, carving, braking or airborne. Center the stick to coast. There is no push in the air or up a steep bank.

The stick tilts the board. Push it left or right to lean and carve. At a standstill, hold left or right to shift weight onto the tail, lift the nose and pivot in short strokes. Rolling turns widen with speed. Pull it back to drag the tail and slow down. Push it forward through a curved bank to pump.

Hold controller **B** or **Shift** to duck. Duck before an ollie to jump higher. Use **A**, **R3**, a double tap of **S** or the Ollie button. To jump clear, click **L3**, press **Space** or tap the pal above the empty board. The board rolls on.

In the air, flick the stick out from the middle to do a trick: left for a kickflip, right for a heelflip, back for a 360 shove-it, forward for a 360 flip. Keyboard **C** also does a kickflip. Land the trick all the way round and it counts. A trick caught half way is a bail: you lose most of your speed and cannot push for a moment.

On the skateboard, go off the lip of the bowl at any angle and the board locks to the bowl. As the climb slows, the rider looks into the landing and the board turns underneath. The nose levels near the apex and points back down the bank on descent. The board carries its sideways speed along the rim. In the air the camera eases toward the landing line. Manual orbit takes priority, and reduced motion keeps the camera manual. Press **A** again in the air to break the lock and fly out over the edge.

On a monowheel, ride straight into a bank with some speed to lock onto a line across the bowl. The board goes straight up at the lip and turns back down the same line when it lands. On a monowheel, stick input along the pipe pushes or brakes. Press **B** or **Shift** during an air to break out and carve freely.

Aim at a parked board to inspect its KidLisp model. Each vehicle has its own room ID. Both monowheels use [Monowheel $6oj](https://aesthetic.computer/$6oj). The skateboard uses [Frog Skateboard $m9o](https://aesthetic.computer/$m9o).

## AC OS and WebGPU spectator

Open `/rax 3d` in Aesel or `/rax/spectate` on the Rax server to watch Origin without taking a seat. WASD flies relative to the camera. Arrow keys turn and tilt it. Flying forward follows the tilt. Esc on AC OS returns to Aesel.
