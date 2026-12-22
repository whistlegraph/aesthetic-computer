// Shared by the public raxdocs page and the game server's HTML and JSON manuals.
export const manual = {
  version: 1,
  sections: [
    {
      id: 'bowl', name: 'The floating bowl', room: 'origin', status: 'current',
      intro: 'Everyone enters the same Origin bowl. Guests can drive the shared RC car in both modes. In focus, swim and build. When the bowl opens, guests can run, jump, bop and play the Whistlegraph obby. Both players need handles for a bop to count. Select Get a handle or press H to count bops, pick up items and start other games. Spectators can switch views with V or the gold eye.',
      entries: [
        { id: 'rc', title: 'RC racing', text: 'Enter rax rc to walk to the remote. Tap Y to take it and F or RT to drive. On touch, tap Take and then Drive. Steer and accelerate with WASD or the left stick. Jump with Space or A and boost with Shift or RT. Drive clockwise around the bowl for a timed lap. Signed-in best times appear in /standings. B, Backspace or Escape leaves the car camera. X drops the remote. The car returns when the court clears.' },
        { title: 'Build on water', text: 'With empty hands away from vehicles and the remote, tap Y. Pick KidLisp or type a $code and press Enter. Aim at the floating piece and press F to step in. Press F again to leave. Sign in to place a piece for one minute. Only the keeper’s pieces stay.' },
        { title: 'Raxbowlpole', text: 'Jump at the mast to grab it. Climb with W or S and spin with A or D. Jump to launch, or duck to let go. Spin a full turn for a sideflip. Watch the water. The ship tips until the bowl spills, then a wave fills it again.' },
        { id: 'skate', title: 'Skateboarding', text: 'Walk onto a board to ride it. Hold forward to push, release to coast and steer across the bank to carve. Hold back to brake, then roll backward. To ollie, tap S twice, press A on a controller or tap the rider on the tilted board. To jump off, press Space, click the left stick or tap the rider jumping clear.' },
        { id: 'raxball', title: 'Raxball', text: 'Enter rax raxball or find the smiling stone in the west wall. Tap it, click, press F, O or /, or squeeze RT (C on an M30) to serve. Get inside before the countdown. The dome closes and the trampoline goes flat. Late arrivals watch from the walk until the next serve. Follow the mint arrows to the ball. Run into it to kick it through the gold hatch. The last player to touch the ball scores. Pink marks opponents. Land on one to score a bop. Goals come first and bops break ties.' },
        { title: 'Dome display', text: 'The screens follow the painted ball live. Press T and enter /dome sky, /dome video, /dome both or /dome glass. Use /dome load for a local sky or video. Only you see your files. Use /dome live to return to the match or /dome reset to restore the sky too.' },
        { title: 'Videotramp', text: 'The ring counts down to the next KidLisp piece. At each drain bell the mat switches between $bop, $roz and $berz. The black and white lines in $berz flash. Reduced motion shows a still. Press T and type /tramp $roz to choose a piece for this tab until the next bell.' },
        { id: 'obby', title: 'Obby', text: 'Tap a carved stone, press F or squeeze RT. The butterfly by the north mirror starts Butterfly Cosplayer. Climb to the crystal for wings. The campfire on the southwest bank starts Sad Campfire with Alex. Jump onto the first stone, then press Jump for each crossing. Steer left or right in the air. Reach the fire to light your torch and ride the last panel home. X drops the torch. Each landing draws a stroke and sings a syllable. Land in the centre for a louder voice. Stand on different stones with friends to play chords. After 30 seconds with nobody aboard, the pads fold away.' },
        { id: 'jungle', title: 'Jungle', text: 'Enter rax jungle to run the trail. Each of the 60 gold coins reloads one shell. Click, tap Fire, press F or squeeze RT to shoot. One bite from a tiger or panther sends you back to the bowl. Walk up to the chest to wear the gold medallion, then step into the hole behind it to go home. The arch at the start lets you leave early.' },
        { title: 'Palm door', text: 'In the open bowl, enter rax jungle-door or face the palm on the west-northwest bank. Click, tap, press F or squeeze RT to open the wall. Walk or swim through within eight seconds.' },
        { id: 'fungushead', title: 'Fungushead', text: 'Enter rax fungushead-door or face the picture between the radio and the Red Head on the north bank. With empty hands, click, tap, press F or squeeze RT to enter the drawing. Walk through the paper door behind you to return.' },
        { title: 'Catch a wave', text: 'During Raxball, look for a striped skimboard by the bank when a wave fills the bowl. Swim into it to ride. Press B to step off. Look for the pink and mint roller skates along the rim. They turn tighter than a skateboard.' },
        { title: 'Spray paint', text: 'Walk over a spray can and drag across the marble with a finger or mouse. In mouse-look, hold the left button and turn. Nighttime waves bring the dark can with mint rings. Its paint glows after dark. Rainbow cans change colour as you paint. Zebra cans leave black and white stripes.' },
        { title: 'Ride the half-pipe', text: 'Approach a bank straight on with some speed. The board locks onto a line across the bowl, rises above the lip and comes back down facing the opposite wall. Press B on the controller or Shift on the keyboard to leave the line.' },
        { title: 'Link flips', text: 'In the air or while swimming, hold B with the left stick or C with WASD. Shift and Left Ctrl also work. Hold duck alone to tuck in air or dive in water. Forward starts a frontflip, back a backflip and sideways a sideflip. Diagonals tilt the axis between them. Keep both held to start another turn with enough airtime. Centre the stick or release WASD to stay tucked. Change direction between turns to mix flips. Release to finish the current turn. Landing counts each completed rotation.' },
        { title: 'Land a trick', text: 'Double-tap duck (B, C, Shift or Left Ctrl) to lie flat. Triple-tap to enter rag mode. Tap again to straighten. Bring your feet under you before the floor. A head-first floor landing starts costing health around 18 game mph and can be fatal around 35 mph. A flat landing starts costing health around 28 mph. The trampoline absorbs the impact. After a fatal landing the camera follows your intact body for four seconds. The speedometer shows miles per hour, including climbs and descents, on boards, skates, boats, balloons and drones.' },
        { title: 'Gib Room', text: 'Enter through the “o” in “gib shop”. In water, swim through the blue ring within four seconds of flatline. After any other death, move forward through the red ring. Miss the ring to respawn as usual. Both rings lead to the shared shop at 0,-4,0. Walk between the two tables. Your print stays on your screen. Visit rax.ac/~gib to browse without a print. Drop through the “o” in “rax bowl” at the far end to return. Stop to browse as long as you like. No purchase is required.' },
        { title: 'Gib shop', text: 'Tap or click a sample, or aim at it and press F, E, X or RT. Choose options beside the item. The D-pad, arrows or Tab move focus. A, R3, Enter or Space selects. B or Escape goes back. Walk away or turn away to close the controls.' },
        { title: 'Gib T', text: 'The shirt shows your @handle and its colors if you have one. Choose a color and size. Select Print or press X, L3 or Z to inspect the image. Only Checkout or Get QR uploads it. On TV, scan the code with your phone. On a phone or computer, Checkout opens Stripe.' },
        { title: 'Handle colors', text: 'Support AC for $8 a month at the keyboard. Select Subscribe or Get QR. Sign in on the device you use to pay. The handle editor opens after you subscribe.' },
        { title: 'Pop', text: 'Choose Get Pop, then Confirm Pop to spend eight banked bops. The lollipop leaves your shop and stays in your mouth, even when you come back.' },
        { title: 'Raxette', text: 'Walk to the two sabers on the east wall in Origin, south of the radio. Each player draws one with F, a click, RT or a tap. X returns a saber while you wait. After the three-count, press F or RT, click or tap Strike to slash. Move forward to thrust, strike in the air to cut down or hold Duck and strike to parry. When either player dies, both sabers return.' },
        { title: 'Rocket Fight', text: 'Enter rax rocket-fight or find the rocket between Raxball and Freaky Flower on the southwest bank. Press F or RT, click or tap. The door slides open and the Rox pops out. Fire with F, RT, a click or the Fire button. On the stone floor, aim at your feet to rocket jump. The blast can hurt you. Rockets bounce off the open trampoline and can hit you or your opponent. In solo play, press X or tap Drop to return the Rox. When a second player takes a Rox, both players get full health and five rockets. After the three-count, one direct hit ends the fight.' },
        { id: 'competitive', title: 'Raxbowl', text: 'When the bowl is focused, you can move, swim, talk and watch. When it opens, start Rocket Fight, Raxette, Raxball, Obby, Flower or Flying Heads at a stone. Rounds with exactly two signed-in players count automatically in Origin. Spectators wait until a verified round ends. Press T and enter /standings for server-verified wins. Where review is enabled, /report privately saves up to 12 seconds of recent play without chat or voice. Reports never decide a win or ban.' },
        { id: 'oskie', title: 'Rail shooters', text: 'Find the six screens beside COP on the southwest bank. Press F at a screen, then fire to start. Aim with a mouse, touch, arrows or either stick. Fire with a click, Space or RT. Try rax ghost-post for the haunted stairs or rax sock-hop for a snowball fight. Each 30-second ride keeps your best score under your @handle.' },
      ],
    },
    {
      id: 'balloons', name: 'Tower arrangements', room: 'origin', status: 'current',
      intro: 'The tower screen sets the arrangement for everyone in the room. In Sampler, the south edge of the circular roof holds the gun rack. Across the circle, the north dispenser inflates balloons, feeds out string and cuts it. The same balloons float past everyone in the room.',
      entries: [
        { title: 'Change the arrangement', text: 'Walk up to the eye-level screen southwest of the centre. Aim at a row and press E or RT, or click or tap the row. The screen marks the current arrangement. Choose Sampler for the rack, radio and balloons. Tower Trampoline replaces them with one shared circular mat across the whole roof and clears everyone’s guns. Choose Flying Heads to start the enemy waves and raised platforms. Return to the screen and select another row to stop the current game.' },
        { title: 'Enter the offices', text: 'Take the stair bridge at the southeast lip of the roof. Follow the outside stairs down, then turn through the doorway at the bottom. The first player inside starts a patrol of three office soldiers. Other players can come downstairs to help while the rooftop game continues above. Bring a gun, or punch up close with RT on a controller, E on the keyboard, or a click. Defeat all three to clear the floor. Once everyone leaves, the next entry starts a fresh patrol.' },
        { title: 'Ride the marble bowl', text: 'The outer edge of the roof curves up from the flat court to a narrow lip. Cross the bank to carve a turn, or jump off the lip into open air. The polished marble reflects the room and the people above it. Look down in first person to see your face.' },
        { title: 'Ride a board', text: 'Two monowheels ($6oj) and a skateboard ($m9o) park on the west side. Aim at a board to inspect its model. Each bowl wave brings three spray cans in different colors, a skateboard and one rotating weapon pickup. Walk onto it to ride. Use Y, D-pad left or keyboard B to mount a monowheel or step off either board. Point the left stick or WASD where you want to ride on screen. Release to coast. Orbit with the right stick, mouse or arrows. On a monowheel, jump with A or Space. Hold controller B or Shift on a curved bank to pump, and press it during a pipe air to exit the line. Sustained speed charges turbo. On the skateboard, hold forward to push, center to coast, lean sideways to carve and hold back to brake and then roll backward. Click L3, press Space or tap the rider jumping clear of the board to jump off. Double-tap back or quickly flick forward then back or back then forward to ollie. Press A or R3 or tap the rider on the tilted board to ollie. Hold Shift, controller B or the down arrow to duck. Flick the stick in the air for a trick. The camera follows your landing unless you orbit manually. Press A again above the lip to leave the bowl. Land it all the way round, or bail and lose your speed.' },
        { title: 'Draw on the bowl', text: 'Choose one of seven colored chalk sticks northwest of centre on the bowl. Walk over it or reach with RT or keyboard E. Aim at nearby marble and squeeze RT to draw. A light squeeze leaves a faint line. Squeeze harder for denser chalk. In mouse-look, hold the primary button and look. With a free pointer or on touch, drag on the bowl. Zoom out and drag with a free mouse pointer to run along a longer line. Release to let the character finish, or press a movement key to take over. Lift to start a separate stroke. Tap X on the keyboard or controller, or tap Drop on touch, to drop the stick and pick up another color. The hand follows the stroke and the writing tip wears back toward the sleeve over 48 metres of drawing. The stick at the bottom of the screen shows how much remains. A worn-out stick crumbles and a fresh one returns after three seconds. Everyone in the room sees the same drawing.' },
        { title: 'Read the marble', text: 'Chalk, blood, shoe tread and rubber build up on the same surface. Cross two chalk colours to lighten the overlap. Rubber darkens earlier marks. Slide on foot for two scuffs. Each grounded skateboard wheel leaves a track. Brake or carve hard for darker scuffs. A monowheel skids on one tyre. The floor, banks and lip keep their marks for other players and after the server restarts.' },
        { title: 'Bounce on the trampoline', text: 'Climb the steps on the west side of the raised orange mat northeast of centre, or walk underneath it. Hold A or Space as your feet meet the mat. The bar fills and the pitch drops while the cloth stretches. It springs back automatically with a wobble. Catch the start of contact for full lift and hold through successive landings to climb higher. A later press gives a smaller push. The centre gives the most lift. Duck and release on the mat for a higher start.' },
        { title: 'Drone target practice', text: 'Sign in and open Train on your wrist. The countdown and progress appear below XYZ. Choose the weapon and goal, then select Start. A body hit takes down the drone in one shot. Clipping a fan knocks it off and weakens flight. An empty magazine brings the drone back with another weapon. On foot, hold X and press RT to throw your gun at a drone piloted from another screen on your account and start a scheme. A solo win stows the drone. A loss ends the drill.' },
        { title: 'Take a gun', text: 'Approach the rack empty-handed. Look at the pistol, SMG, shotgun or railgun and click it or squeeze RT to reach for it. Walking directly over one makes a quicker grab. Release the trigger, then aim at a balloon and fire. Drop the gun to try another.' },
        { title: 'Start Flying Heads', text: 'Face the carved head on the northeast bowl wall with empty hands. Click, tap, press F or squeeze RT. Three reels pick one wave for everyone. Follow the gold arrows to an open wall hatch. Walk up or reach for a gun. Each hatch refills while the round lasts. Follow the pink arrows to the flying heads. Clear all three or lose the whole team and the bowl returns to practice. Press the carving again for a new roll.' },
        { title: 'Throw a nade', text: 'The table just west of the gun rack has three labeled slots. Smoke drifts on the wind and hides what is behind it. Flash lights uncovered views once, strongest when you face it. Reduced motion keeps the amber star. Bang makes nearby surfaces ripple. Its wave pushes loose items and players, breaks rack guns and pops balloons. Solid cover blocks it. Approach empty-handed, aim and press RT (left click or E on keys). Release after pickup. Hold RT, E or the left mouse button again to pull back. The dotted arc follows your aim until the first obstacle or the end of the fuse. Release to throw. Each effect appears where the pickup lands or bursts in the air. Everyone sees it, and its slot refills three seconds after the burst.' },
        { title: 'Read the wind', text: 'The mast stands near the middle of the roof. The free edge of its flag points downwind, the direction a loose balloon will drift. In light wind the cloth sags. A gust stretches it out.' },
        { title: 'Hear the rack', text: 'Fire the pistol once and let the pipe resonance decay. The SMG plays shorter, pitched bursts of that sound. The shotgun excites a metal grate. Listen from the other side of the roof to hear a shot from the rack and the snap of a balloon in different places.' },
        { title: 'Tune the radio', text: 'Find the tabletop radio on the east side. From a drone, face its display and press X or keyboard F. Use D-pad up or down to select a station, then A or RT to tune it for the room. B or RB leaves the screen. The antenna shows the waveform and the speaker cone moves with the bass.' },
        { title: 'Catch a ride', text: 'Jump beside a string to grab it. Move forward to climb toward the balloon or backward to slide down. Steer sideways to lean into the wind. Another player can catch the same balloon. One rider pulls a loose balloon down. A second rider makes it sink faster.' },
        { title: 'Get on top', text: 'Climb to the knot, release jump and press it again to vault onto the crown. Duck on top to press the balloon flat, then stand to let it spring back. Hold duck and move backward to slip onto the string. Jump from the crown or lower string to let go.' },
        { title: 'Pop and repeat', text: 'Jump into the underside to bat it up, or land on the crown to squash it. Hit its round body with a shot to pop it and drop its riders. Popping a balloon still on the nozzle frees the dispenser for the next one. A drone can nudge one with a slow pass or pop it by boosting into it with RT. On the keyboard, fly forward with W and hold E to boost.' },
      ],
    },
    {
      id: 'controls', name: 'Controls',
      columns: ['Action', 'Keyboard and mouse', 'Standard controller'],
      rows: [
        ['Change view as a gold eye', 'Click the world or press V', 'Tap Y'],
        ['Take control while “Just watching”', 'Press Q', 'Hold Y until the hint says Release, then let go'],
        ['Move and look', 'WASD and mouse', 'Left and right sticks'],
        ['Serve RAX BALL at the west stone', 'F, O or /', 'RT (C on an M30)'],
        ['Punch empty-handed', '—', 'RT punches. It takes a pickup or presses a switch when aimed at it within reach.'],
        ['Board or leave a vehicle', 'B', 'Tap Y or D-pad left'],
        ['Build away from vehicles in the bowl', 'Y', 'Tap Y'],
        ['Take or drop a remote', 'Y to take, X to drop', 'Y to take, X to drop'],
        ['Drive a car or return to your body', 'F to drive, B to return', 'RT to drive, B to return'],
        ['Take a gun or nade', 'Left click, E or F beside the item you face', 'Squeeze RT beside the item you face'],
        ['Aim and throw a nade', 'Hold left mouse or E, then release', 'Hold RT for the arc, release to throw'],
        ['Aim / fire', 'Right mouse or Z / left mouse', 'LT / RT'],
        ['Drop held item', 'Tap X', 'Tap X'],
        ['Skateboard ollie / jump off', 'Tap S twice / Space', 'A or R3 / click L3'],
        ['Focus an aimed display on foot', 'F or E', 'Tap RB'],
        ['Zoom in a display', 'Wheel or hold Z', 'LT, click L3 for an extra 2×'],
        ['Leave a display', 'Escape or F', 'B or RB'],
        ['Use a Gib sample', 'Click or aim + F or E', 'Aim + X or RT'],
        ['Move between sample options', 'Arrow keys or Tab', 'D-pad'],
        ['Move menu focus', 'Arrow keys or Tab', 'D-pad or left stick'],
        ['Select / back', 'Enter or Space / Escape', 'A or R3 / B'],
        ['Inspect the print', 'Z or click Print', 'X or L3'],
        ['Leave an Oskie game', 'Escape', 'View. The game uses both sticks and the other game buttons.'],
        ['Duck on foot', 'Hold C, Shift or Left Ctrl', 'Tap B to toggle. Hold B still for 550 ms to sit.'],
        ['Duck on a skateboard', 'Hold Shift', 'Hold B'],
        ['Jump / catch rope / vault / release', 'Space', 'A or R3'],
        ['Dash on foot', 'Tap the same WASD key twice', 'Tilt the left stick and click L3'],
        ['Climb / descend while hanging', 'W / S', 'Left stick forward / back'],
        ['Steer on the string', 'A / D', 'Left stick left / right'],
        ['Duck on the crown', 'Hold C, Shift or Left Ctrl', 'Tap B to duck'],
        ['Lower from crown to string', 'Duck and press S', 'Duck and pull the left stick back'],
        ['Track a combat target', 'Caps Lock or Tab with a gun. Tab releases', 'Tap RB and release'],
        ['Previous / next target while locked', '[ / ]', 'D-pad left / right'],
        ['Enter a screen as a drone', 'F', 'X'],
        ['Warp to the drone in your sights', 'B', 'B'],
        ['Change camera with a wrist drone', 'Scroll down to pull back, up to return', 'Hold Y and move the left stick'],
        ['Zoom through first person into gun sights', 'Scroll in or out', 'Hold Y + left stick up or down'],
        ['Open wrist radio', 'Tab or hold R', 'Hold LB'],
      ],
      entries: [
        { title: 'TikTok LIVE', text: 'As @jeffrey in Origin, keep playing while the four steps fill. Tap the badge for cost and controls or press T and type /tiktok. Cancel or /tiktok off stops the camera and pauses auto start. Use /tiktok on to resume. In preview, tap Center or type /tiktok center to finish going live. If the room stays live, end it there.' },
        { title: 'Gold eye', text: 'On the TV title, tap Start to play as a guest or scan the QR to sign in. Each character lights up as the screen reads the confirmation code. Outside TV mode, tap the gold eye or the world, click the world, press V or tap Y to cycle through orbit, each player and the whole bowl. Pinch to zoom. Press Escape, hold Start or tap the upper-left corner to return to Prompt.' },
        { title: 'Watch Origin from AC OS', text: 'In Aesel, enter /rax for the overhead map or /rax 3d for the rooftop camera. Use WASD to fly and the arrow keys to look. Look up or down while flying forward to change height. The colored X, Y and Z coordinates track the camera. Esc returns to Aesel. The WebGPU spectator at /rax/spectate uses the same controls and watches the same room.' },
        { title: 'Microphone', text: 'As @jeffrey, press M or tap the mic beside your portrait to start private live captions. Press or tap again to stop. The mic starts off and turns off when you hide Rax or sign out.' },
        { title: 'Face puppet', text: 'Press K to start or stop. Keep both shoulders in view. While signed in, type /facecam public in chat to share with spectators, TV screens and streams whenever you use K. This browser remembers your choice for your handle. Use /facecam private to stop sharing and restore the private default. Use /facecam live to share once. Only puppet movements leave your device. The camera uses no mic. Preview with rax facecam at the prompt.' },
        { title: 'Walk empty-handed', text: 'A $tab drone can wash ashore. Walk or swim up to wear it. With empty hands, press X to pull it off. Scroll down or hold Y and pull the left stick back to move the camera behind you. Walking and idle time keep your view. Use WASD or the left stick to move relative to the camera. Press S or pull the stick back to turn and run toward the camera. Release the controls to keep facing that direction while you look around. If a wall comes between the camera and your character, a small opening follows your body. Scroll up or hold Y and push the stick forward for first person. The crosshair appears when you equip a gun. Picking up a weapon brings back aimed movement.' },
        { title: 'Control hints', text: 'The opening guide lasts 14 seconds. Afterward, the lower right shows the controls you use. Move, look and boost together to see all three. The LS and RS dots follow your sticks, and the LT and RT bars fill as you squeeze. A released tap lingers briefly.' },
        { title: 'FF1 controllers and sign-in', text: 'Open Rax in the FF1 standalone Chromium console and press A on each paired pad. The status bar names each controller the browser sees. A second pad opens split screen. Scan the QR under raX with your phone, or open the address beneath it and enter the confirmation code.' },
        { title: 'Touch', text: 'Drag the left stick to walk or run. Lift to stop. Swipe on the right to look. Jump and land on someone to bop them. Aim and press the blue hand above Jump to take or use an item. With a gun, hold Fire and drag to aim. Pinch with two fingers on the right to pull the camera back.' },
        { title: 'Movement tricks', text: 'Hold Alt (Option on Mac) with WASD to walk upright. Hold C, Shift or Left Ctrl to duck. On touch, hold Duck. On foot, tap B to toggle duck. Tap duck while running to slide. After falling off the stage, you respawn high above your landing spot, looking down. You can steer and look around as you drop. In midair or while swimming, use B with the left stick or C with WASD to flip. Hold duck in midair with no direction to tuck. In first person the view rolls toward your jump and the crosshair stays upright. Jump alongside a wall, hold forward along it and jump again to kick away.' },
        { title: 'Locking onto a target', text: 'With a gun, press Caps Lock or tap RB to track an enemy or another player. In Flying Heads, empty hands track the nearest available gun. Once armed, you can track flying heads. Focus screens directly. Aim at balloons by hand.' },
        { title: 'Cleaning the marble', text: 'Jump onto the mint CLEAN pad beside the chalk sticks to wipe the shared rooftop drawing surface. New marks can go down as soon as you land.' },
        { title: 'First-person wrist', text: 'Your left hand rests until you raise the wrist. Other players can see the selected face on the watch. After a death, you look down as the replay opens on your wrist. It stays open as you come back. Close it to return to your previous view. On the radio home face, small amber-to-red lights point toward enemies within 14 metres. The radio draws its left channel in cyan and its right in pink over a faded $roz background. Tap Tab or hold LB to bring it closer. The second line shows the track title and scrolls long names. Choose Scores for room kills and deaths and your signed-in lifetime death count.' },
        { title: 'Watching from a drone', text: 'Use F or X on a controller to focus a display. Point at a nearby drone in the same room and press B on the keyboard or controller. You arrive just behind it facing its way. The other pilot keeps flying. With open space in the reticle, B takes you home. If your drone crashes or gets shot down, you watch the impact for two seconds before returning home. Only body deaths make wrist tapes. Signed in with an AC handle, hold and release Y or press Q as a drone to take your body. Hold Y and push the left stick up to zoom in or down to zoom out.' },
      ],
    },
    {
      id: 'world', name: 'Around Rax',
      entries: [
        { title: 'Places', text: 'Type rax in the AC prompt for the floating bowl. Type rax plaza to visit the plaza. At its communal Notepat, aim and press F to play the keys. Everyone nearby hears the board.' },
        { title: 'Travel from Raxbowl', text: 'Find Foundry and Silt on the east bank. A green face starts Zombies. A red crosshair leads to PvP. Sign in with a handle and face the stone with empty hands. Click, tap, press F or squeeze RT. You can also press T, type /foundry or /silt and press Enter. Use /maps for the commands or /bowl to return.' },
        { title: 'Zombies', text: 'Use /zombies for the current map, or /zombies foundry or /zombies silt from anywhere. At the AC prompt type rax zombies for Foundry or rax silt-zombies for Silt. Join the same room to survive five waves together. Click or press F to fire. Shots pass through teammates. Step out of the green rings. Clearing a wave restores up to 30 health. You respawn while a teammate lives.' },
        { title: 'Foundry', text: 'Type rax foundry to play with Rox rockets. Climb the stairs to the galleries or hold jump on the centre of the trampoline. Steer towards the bridge as you rise. Rockets bounce off the mat.' },
        { title: 'Silt', text: 'Type rax silt to play with SMGs and shotguns. Cross through either tiled arch or drop through the market square. Follow the blue lines under the bridges to the stairs.' },
        { title: 'Leave Rax', text: 'When you close your last Rax window, players in the room see your handle linger in a rocket trail and a short message that you left. Opening the prompt on rax.ac keeps you in the room.' },
        { title: 'Butterfly wings', text: 'Walk over the wing bag on the roof to wear it alongside a gun. Jump, then press jump again in the air to flap. Hold jump to flutter and glide. Hits weaken the wings. Drop your gun first, then drop the bag.' },
        { title: 'Headphones', text: 'Walk up to the gear table east of the gun rack to put on a pair of headphones. A cord plugs them into your watch. Your wrist radio plays louder and in wide stereo. Enemy warnings come from further away and sound deeper. A loud radio shakes your head about, so it is harder to hit. Drop the gun, then the bag, then the headphones.' },
        { title: 'Botbop', text: 'Type botbop at the AC prompt for the side-on arena. Land on a head to bounce. Chain bops before your feet touch the ground to build a combo.' },
        { title: 'Ad links', text: 'On a marked link, Rax counts focused opens, first controls and first jumps by video and whether this browser already had a Rax save. The daily totals last up to 35 days and contain no player names, identifiers or links. Do Not Track and Global Privacy Control turn these counts off.' },
        { title: 'Shared motion and tapes', text: 'The room advances the balloons, ropes and riders together. Two players can look at the same knot from opposite sides. The wrist can replay a recent fall with game audio. The tape archive holds finished wave games from the earlier roof.' },
      ],
    },
    {
      id: 'agents', name: 'Bring Claude or another agent into Rax',
      intro: 'An agent can announce its presence beside your handle, read the world through the browser, or play through the controls of a seated client. Choose the screen and handle you want it to use.',
      entries: [
        { title: 'Link a session', text: 'Open Rax signed in. From this repository, enable the acin MCP server listed in .mcp.json. For a client with manual setup, use node toolchain/mcp/acin-mcp.mjs over stdio. Ask “Claude in to my existing Rax screen as @myhandle.” Supply your own handle. The call below links the session to that handle. Rax shows the agent mark beside your name on hosted screens. acin_status reads the link and acin_out ends it.', code: 'acin_in({ handle: "myhandle", label: "claude", open: false })' },
        { title: 'Sign in a screen', text: 'If the TV or Mac shows a pairing QR, scan it with your AC account. An agent with acin_pair and the local AC login can instead pair that screen from a fresh QR capture. For a dedicated signed-in Chrome window on macOS, acin_in also accepts open: true and url: "https://aesthetic.computer/rax/". That path needs Chrome, the repository dependencies and an active ac-login session.' },
        { title: 'Sign out a screen', text: 'Hold Back and Start together for a second and a half. A guest returns to the gold eye. A paired TV forgets its sign-in and shows its pairing code again. A page signed in with its own account signs that account out.' },
        { title: 'Let an agent play', text: 'Give your agent browser access to the Rax tab. Open /rax/ directly, or select the game frame under the prompt. Ask “Tell me what is nearby, then walk to the pistol and pick it up.” The buttons in the “Rax, in words” region and window.rax both use the player’s ordinary inputs. Read connected and you.seated before asking for a grab or a jump. An agent looking on can move its drone.', code: 'const s = window.rax.state();\nconst pistol = s.nearby.find(t => t.kind === "thing" && /pistol/i.test(t.name));\nif (s.connected && s.you.seated && pistol) {\n  const result = await rax.walkTo(pistol.id, { within: 1.2 });\n  if (result.arrived) {\n    rax.look(pistol.id);\n    rax.use();\n  }\n}\nrax.describe();' },
        { title: 'Guide by words', text: 'Read the nearby list for object IDs, directions and distances in metres. walkTo returns an arrival or a reason it stopped. Call look with yaw and pitch to turn, move for a timed stick input, jump to press jump, and stop to cancel a walk. Presence and movement have separate controls. The browser tab supplies the player input.' },
      ],
    },
    {
      id: 'aesel', name: 'Build with Aesel',
      entries: [
        { title: 'In the world', text: 'Enter a room where you can build, with a body and empty hands. Press G, type “add a low blue staircase” and press Enter. The Aesel builder streams a preview. When the room accepts the geometry, everyone sees and can walk on the stairs. Aim at your stairs and press G again to ask for a revision. The origin rooftop normally keeps general building closed.' },
        { title: 'At a terminal', text: 'Start the Aesel TUI with a in your project directory. Use /login and /whoami to check your AC handle. /backend and /model select the engine for that terminal conversation. To try the Rax builder from the repository, run npm run rax:studio and open the studio room on the printed local server. The server starts its own Aesel workers. They use the builder’s AC session for hosted inference. Changing the model in the TUI affects that conversation.' },
        { title: 'Bring a sketch to a room', text: 'Use Aesel to make a KidLisp sketch, save it to AC and copy its $code. In a buildable Rax room, press G and enter the bare $code. Rax places a screen with that sketch. The code identifies the saved piece so other players can load it too.' },
      ],
    },
    {
      id: 'flying-heads', name: 'Flying heads', room: 'origin', status: 'retired', retired: '2026-12-04',
      intro: 'Retired rooftop scheme, December 4, 2026. Each gun elevator raised one gun at a time from a pool of pistols, SMGs, shotguns and railguns. The first pickup started a three-second countdown shared by everyone on the roof.',
      entries: [
        { text: 'Heads flew in from beyond the rim and pursued living players. Red heads sought the nearest body, Gnats weaved and Ribbon Kites swooped. Anvil Jaws drifted overhead, Toll Bells pulsed and Glass Bishops orbited. A Brass Molar closed every third wave. Its shell cracked and its core broke free before the wave ended.' },
        { text: 'When every body fell, the sky cleared and the wave count reset. “Best wave” in the tape table belongs to this scheme. The balloon stage has a rack, shared wind and floating targets.' },
      ],
    },
  ],
};

const entities = { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' };
const escape = value => String(value).replace(/[&<>"']/g, ch => entities[ch]);

function bindingsTable(columns, rows) {
  const headings = columns.map(label => `<th scope="col">${escape(label)}</th>`).join('');
  const bindings = rows.map(([action, keys, pad]) => `<tr><th scope="row">${escape(action)}</th><td>${escape(keys)}</td><td>${escape(pad)}</td></tr>`);
  return `<table class="bindings"><thead><tr>${headings}</tr></thead><tbody>${bindings.join('')}</tbody></table>`;
}

export function renderManual() {
  return manual.sections.map(section => {
    const table = section.rows ? bindingsTable(section.columns, section.rows) : '';
    const entries = section.entries.map(({ id, title, text, code }) => {
      const anchor = id ? ` id="${escape(id)}"` : '';
      const heading = title ? `<h3${anchor}>${escape(title)}</h3>` : '';
      const example = code ? `<pre><code>${escape(code)}</code></pre>` : '';
      return `${heading}<p>${escape(text)}</p>${example}`;
    }).join('');
    const intro = section.intro ? `<p>${escape(section.intro)}</p>` : '';
    return `<section id="${escape(section.id)}"><h2>${escape(section.name)}</h2>${intro}${table}${entries}</section>`;
  }).join('\n');
}
