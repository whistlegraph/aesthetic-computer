// Shared by the public raxdocs page and the game server's HTML and JSON manuals.
export const manual = {
  version: 1,
  sections: [
    {
      id: 'balloons', name: 'Balloon stage', room: 'origin', status: 'current',
      intro: 'The south edge of the circular roof holds the gun rack. Across the circle, the north dispenser inflates balloons, feeds out string and cuts it. The same balloons float past everyone in the room.',
      entries: [
        { title: 'Take a gun', text: 'Approach the rack empty-handed. Look at the pistol, SMG, shotgun or railgun and squeeze RT to reach for it. Walking directly over one makes a quicker grab. Release the trigger, then aim at a balloon and fire. Drop the gun to try another.' },
        { title: 'Hear the rack', text: 'Fire the pistol once and let the pipe resonance decay. The SMG plays shorter, pitched bursts of that sound. The shotgun excites a metal grate. Listen from the other side of the roof to hear a shot from the rack and the snap of a balloon in different places.' },
        { title: 'Tune the radio', text: 'On the east side of the roof, use the station screen on the tabletop radio. The waveform runs down into the antenna and the speaker cone beside the screen moves with the bass.' },
        { title: 'Catch a ride', text: 'Jump beside a string to grab it. Move forward to climb toward the balloon or backward to slide down. Steer sideways to lean into the wind. Another player can catch the same balloon. One rider pulls a loose balloon down. A second rider makes it sink faster.' },
        { title: 'Get on top', text: 'Climb to the knot, release jump and press it again to vault onto the crown. Crouch on top to press the balloon flat, then stand to let it spring back. Hold crouch and move backward to slip onto the string. Jump from the crown or lower string to let go.' },
        { title: 'Pop and repeat', text: 'Jump into the underside to bat it up, or land on the crown to squash it. Hit its round body with a shot to pop it and drop its riders. Popping a balloon still on the nozzle frees the dispenser for the next one. Loose balloons drift with the wind.' },
      ],
    },
    {
      id: 'controls', name: 'Controls',
      columns: ['Action', 'Keyboard and mouse', 'Standard controller'],
      rows: [
        ['Move and look', 'WASD and mouse', 'Left and right sticks'],
        ['Take a rack gun', 'Left click, E or F beside the gun you face', 'Squeeze RT beside the gun you face'],
        ['Aim / fire', 'Right mouse or Z / left mouse or Enter', 'LT / RT'],
        ['Drop held item', 'Q', 'Hold X'],
        ['Jump / catch rope / vault / release', 'Space', 'A'],
        ['Climb / descend while hanging', 'W / S', 'Left stick forward / back'],
        ['Steer on the string', 'A / D', 'Left stick left / right'],
        ['Crouch / lower from crown', 'Shift or Left Ctrl', 'Tap B'],
        ['Change camera', 'V', 'Tap Y'],
        ['Open wrist radio', 'Tab', 'LB'],
      ],
      entries: [
        { title: 'Touch', text: 'Tap the ground to walk, hold to run and drag to look. Tap a loose gun to walk to it. With a gun in hand, tap in the air to aim and fire, or hold a third finger to repeat.' },
        { title: 'Movement tricks', text: 'Run and jump again as you land for a double or triple jump. Tap crouch while running to slide. Crouch, hold back and jump to backflip. Jump alongside a wall, hold forward along it and jump again to kick away.' },
        { title: 'Watching from a drone', text: 'A player has a body and can grab a string. A drone can fly around the stage and watch. Signed in with an AC handle, press P or L3 as a drone to take your body.' },
      ],
    },
    {
      id: 'world', name: 'Around Rax',
      entries: [
        { title: 'Places', text: 'Type rax in the AC prompt for the rooftop. Type rax plaza to visit the plaza. At its communal Notepat, aim and press F to play the keys. Everyone nearby hears the board.' },
        { title: 'Butterfly wings', text: 'Walk over the wing bag on the roof to wear it alongside a gun. Jump, then press jump again in the air to flap. Hold jump to flutter and glide. Hits weaken the wings. Drop your gun first, then drop the bag.' },
        { title: 'Bike', text: 'Press B beside an available cabin bike, or D-pad left on a controller. Steer with your movement controls. Space or A lifts the bike, Shift or B lowers it. Press the boarding button again to jump out.' },
        { title: 'Botbop', text: 'Type botbop at the AC prompt for the side-on arena. Land on a head to bounce. Chain bops before your feet touch the ground to build a combo.' },
        { title: 'Shared motion and tapes', text: 'The room advances the balloons, ropes and riders together. Two players can look at the same knot from opposite sides. The wrist can replay a recent fall with game audio. The tape archive holds finished wave games from the earlier roof.' },
      ],
    },
    {
      id: 'agents', name: 'Bring Claude or another agent into Rax',
      intro: 'An agent can announce its presence beside your handle, read the world through the browser, or play through the controls of a seated client. Choose the screen and handle you want it to use.',
      entries: [
        { title: 'Link a session', text: 'Open Rax signed in. From this repository, enable the acin MCP server listed in .mcp.json. For a client with manual setup, use node toolchain/mcp/acin-mcp.mjs over stdio. Ask “Claude in to my existing Rax screen as @myhandle.” Supply your own handle. The call below links the session to that handle. Rax shows the agent mark beside your name on hosted screens. acin_status reads the link and acin_out ends it.', code: 'acin_in({ handle: "myhandle", label: "claude", open: false })' },
        { title: 'Sign in a screen', text: 'If the TV or Mac shows a pairing QR, scan it with your AC account. An agent with acin_pair and the local AC login can instead pair that screen from a fresh QR capture. For a dedicated signed-in Chrome window on macOS, acin_in also accepts open: true and url: "https://aesthetic.computer/rax/". That path needs Chrome, the repository dependencies and an active ac-login session.' },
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
    const entries = section.entries.map(({ title, text, code }) => {
      const heading = title ? `<h3>${escape(title)}</h3>` : '';
      const example = code ? `<pre><code>${escape(code)}</code></pre>` : '';
      return `${heading}<p>${escape(text)}</p>${example}`;
    }).join('');
    const intro = section.intro ? `<p>${escape(section.intro)}</p>` : '';
    return `<section id="${escape(section.id)}"><h2>${escape(section.name)}</h2>${intro}${table}${entries}</section>`;
  }).join('\n');
}
