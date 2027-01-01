---
ste: true
---

# The Rax UI Decree '26

Status: Required for all screens, open for revision
Audience: Rax maintainers, authors of other Rax clients
Canonical file: `rax/SCREEN.md`
Related file: `rax/INPUT.md`

## 1. Purpose

`The Rax UI Decree '26` defines what a Rax screen shows and where.

Every client that draws Rax MUST follow this decree. This includes the web game (`rax/view.mjs`), the Roblox room (`roblox/titles/rax`) and each later port. `rax/INPUT.md` defines the controls. This file defines what the player sees.

A change to a rule here MUST change each client in the same commit, or record the difference in section 10.

## 2. Conformance Levels

- **Web**: the reference. `rax/view.mjs`, `rax/hud-strips.mjs` and `rax/paint.mjs` hold the code.
- **Port**: a client on a different engine. A port MUST follow sections 3 to 8. It CAN omit a part that has no data on its platform, and MUST then leave the space of that part empty.

## 3. Grid

1. All lengths are HUD pixels. One HUD pixel is `unit` screen pixels. `unit` is a whole number, 2 or more. A port uses `max(2, floor(height / 360))`.
2. Measure each part from the safe margins, not from the screen edge. A port on a television uses margins of `max(8 unit, 4% of width)` and `max(6 unit, 4% of height)`.
3. Each pixel of type and each icon has a shadow: the same shape, 1 pixel right and 1 pixel down, in ink `181818`.
4. Paper is `ffffff`. Dim text is `8b90a0`. Pale text is `d0d4e0`.

## 4. Type

| Face | Source | Size | Use |
|---|---|---|---|
| text | font_1, `rax/handle-font.mjs` | 6 wide, 10 high | names, the place, the keys |
| small | MatrixChunky8, `lib/chunky-font.mjs` | 8 high, width by letter | each reading |
| bold | YWFT Processing Bold, `rax/ywft-bold.mjs` | 32 high | a handle |

A client MUST draw these faces as pixels. It MUST NOT replace them with a system font.

## 5. Corners

| Corner | Contents |
|---|---|
| Top left | the place, then the release line below it |
| Top right | one line: version, frame chart, fps, link, ping, clock |
| Bottom left | the name, the hearts, the face, and the readings next to the face |
| Bottom right | the keys |

### 5.1 Top left

- The place is `x,y,z` in metres with one decimal. The axes are `ff6b6b`, `3fb950`, `6bb6ff`. The commas are dim.
- The release line starts 13 pixels below the top margin. It reads `New in Rax. <subject>.` in `8fffd4`. Each line stays for 7 seconds. It shows only after a new build arrives.

### 5.2 Top right

The line is aligned to the right margin. The parts, from the left:

1. **Version.** The build of the client.
2. **Frame chart.** A plate of 16 by 7 in `1c222b`. One column for each frame, 14 columns, newest on the right. Column height is `clamp(round(ms / 16.67 × 3), 1, 7)`. The fps follows after a gap of 2.
3. **Link.** A plate of 12 by 6 in ink with two tracks in `343943`, each 2 high. The top track is delay. The bottom track is unevenness. Each is lit for `round((1 − loss) × 12)` columns. A track is `75d3a9` when its loss is below 0.1. Above that, delay is `ffbd73` and unevenness is `70bdea`. The ping follows after a gap of 2, as `42 ms`.
4. **Clock.** `h:mm:ss` and `am` or `pm`. The hour is paper, the minutes pale, the seconds dim. `am` or `pm` is `ffb86b` from 6 to 18 hours and `b46bff` at night.

The link measures, where `s(v, floor, span)` is `(v − floor) / span` kept in 0 to 1:

```
rtt    = rtt + (trip − rtt) × 0.15          one probe each second
jitter = jitter + (|trip − rtt| − jitter) × 0.15
delay  = s(rtt, 60, 460) × 0.85
uneven = s(jitter, 12, 125)
bars   = max(1, round(4 × (1 − max(delay, uneven))))
```

The ping text is `3fb950` with 3 bars or more, `ffe066` with 2, and `ff6b6b` with less. The web client adds snapshot age, echo age and queue length to `delay` (`rax/connection.mjs`).

### 5.3 Bottom left

From the bottom margin up:

1. **Name.** In the text face, paper, 10 high.
2. **Hearts.** Four hearts, each 5 by 5, 6 apart, left edges on the left edge of the face. The shape is `.#.#. / ##### / ##### / .###. / ..#..`.
   - Health is 0 to 100. Each heart holds 25. Each column of a heart holds 5.
   - A column is lit when health is more than the health below it. Damage empties the hearts from the right. There are no half hearts.
   - Lit is `ff496e`, with the second row `ff9cad`. Empty is `49303d`.
   - The hearts do not pulse.
3. **Face.** The portrait, 24 by 24, in a rim of 1. The rim is `5a5f70`. It is `ff6b6b` for 350 ms after a hit.
   - A hit flashes the face red: `(1 − age / 350) × 0.55`.
   - Below 35 health the face pulses red: `(0.5 + 0.5 sin(ms / 160)) × 0.25 × (1 − health / 35)`.
   - A dead face is grey.
4. **Readings.** One row in the small face, 33 pixels right of the left margin and 25 above the bottom margin. Each item is an icon and a number. The order is microphone, braincells, rounds, pulse.
   - Rounds: the icon is `ffc400`. The number is `ffe066`, or `ff6b6b` with 3 or fewer.
   - Pulse: a 5 by 5 heart and the beats each minute. See section 6.

There are no bars for stamina, speed or breath.

### 5.4 Bottom right

- The keys are rows in the text face. The row step is 14, or 11 on a short screen. The rows are centred on the widest row.
- A key is a cap. The cap and its verb have the colour of the action:

| Action | Colour |
|---|---|
| move | `6bb6ff` |
| look, zoom | `8fd3ff` |
| jump | `3fb950` |
| camera | `b46bff` |
| fire | `ff9f43` |
| dash | `ffe066` |

- A cap is lit while its control is down.
- A client MUST name the controls of the device in hand. On a PlayStation pad the face buttons are ✕ ○ □ △ and the triggers are L2 and R2.
- The keys show while the body is still for 2.5 seconds, and for 14 seconds after the player takes an item.

### 5.5 Middle

The crosshair shows while the player holds a gun. Lengths are from the middle of the screen.

- **Corners.** Four corners in `00ffff`. Each corner has two arms, 4 long and 1 thick, that point inward.
  - The corners are `half` from the middle. `half = 7 + round(speed × 5 × (1 − zoom))`, with speed in metres each second and `zoom = (lens − 1) / 1.2` kept in 0 to 1.
  - A shot adds 3 to `half` and makes the corners `ffffff` for 100 ms.
- **Point.** A square of 2 by 2 on a square of ink, 4 by 4. It is `ffffff` with a pad. It is `ff3b3b` on a threat.
- **Sight.** In first person with `zoom` above 0.12 there are no corners. The point is `ff2020`.
- A client MUST NOT draw a different reticle, and MUST hide the reticle of the platform.

## 6. Pulse

Each body has a pulse. `rax/gait.mjs` `stepVitals` is the reference.

```
rest   = 66 + (seat mod 4) × 2
thrill = 1 while a shot is less than 400 ms old, else thrill × exp(−dt / 2.6)
effort = min(1, speed / 7)                  speed in metres each second
target = rest + 12 if armed + 38 × effort + 30 × thrill + 14 × (1 − health / 100)
bpm    = bpm + (target − bpm) × (1 − exp(−dt / τ))    τ = 1.15 up, 5.5 down
phase  = phase + dt × bpm / 60
```

- The small heart is `ff797e` for the first fifth of each beat and `ad525f` for the rest. The number is `f4bcc2`.
- The number keeps space for three digits.
- A dead body has a pulse of 0. The heart becomes a flat line of 5 pixels.
- The web client also plays the beat as sound and steps the feet on it.

## 7. Arrivals

When a player arrives, the screen shows the name in the bold face, centred, for 4 seconds.

## 8. Rules

1. A part MUST NOT move when its number changes width. Keep space for the widest value.
2. A part with no data MUST leave its space empty. It MUST NOT show a false value.
3. Colour carries meaning. A client MUST NOT use a colour from this file for a different meaning.
4. A client MUST hide each part that the platform draws: its reticle, health bar, item bar, player list and name tags.
5. Words in the world MUST use the faces of section 4. This includes signs and walls.

## 9. How to Change This Decree

Change this file and the web client in one commit. Then change each port, or record the difference in section 10.

## 10. Conformance of the Roblox room

`roblox/titles/rax/src/client/Hud.luau` and `Gun.luau`, version 19.

| Part | State |
|---|---|
| Grid, type, shadows | conforms |
| Place | conforms |
| Release line | conforms. The words come from `titles.mjs publish`, not from `/health` |
| Version | plain text `v13`. The web badge is not ported |
| Frame chart, fps | conforms. Column colours are `77dda2`, `ffcf69`, `ff8580` by frame time |
| Link, ping | `delay` uses the round trip only |
| Clock | conforms |
| Name, hearts, face | conforms. The face is the Roblox headshot |
| Pulse | conforms. No sound |
| Rounds | conforms |
| Microphone, braincells | not built |
| Keys | conforms |
| Crosshair | conforms. No lock bracket, and the corners do not go orange after a shot |
| Platform parts | health bar, player list, item bar, emotes and name tags are hidden. The Roblox menu button and chat stay |
| Words in the world | the word signs use the text face |

## 11. Open Items

1. The colours of the web frame chart and the pixels of the version badge are in `ac/lib/frame-chart.mjs` and `ac/lib/release-badge.mjs`. Add them to section 5.2.
2. The battery, volume and pad parts of the top right line are not in this file.
3. The lock bracket, the colour of a hot gun and the offer text below the crosshair are not in section 5.5.
