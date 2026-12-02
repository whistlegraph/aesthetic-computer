# rax bots

> **2026-12-02: proposal, not built.** Started from Artur asking to build a mecha
> in rax. Bots are designed by players, and every bot fits the bike.

## The pod

The cabin bike (`bike.mjs`) is everyone's pod: the shell a body sits in when it
is not on foot. It flies where the eye looks and has the player's colors. It goes
with its rider from machine to machine.

## The socket

The bike's measurements (`BIKE`: cabin, seat, footprint) are one fixed size,
**the socket**. Every bot is built around at least one bay that takes it.

- A build whose main noun is a vehicle (mecha, mech, ship, tank, walker,
  hovercraft…) is a bot. The words are read as `item-words.mjs` reads guns.
- Aesel is given the socket size along with the prompt. It builds the hull
  around a bay and marks where the bay is in the source.
- A new version keeps its bays, so a redesign never strands a bike.
- A docked bike stays visible in its bay, as the bot's core.

## Bots

A bot's features come from its design:

- **Movement**: by noun. Ships fly with the bike's flight; mechs and tanks walk
  or roll on the ground.
- **Size**: the bounding box sets speed, turn rate, mass, cockpit eye height
  and health.
- **Weapons**: guns named in the prompt are mounted, using the existing gun
  types (`shoot`, `auto`, `scatter`).

## What the socket gives

- **Docking**: fly into a bay and press B. B again undocks.
- **Ejection**: when a bot is destroyed, its bays open and the bikes fall or
  fly out. In space or high air the pod keeps you alive. When a pod is
  destroyed, its rider dies and respawns as now.
- **Hangars**: a hangar is a room or build with bays. A pod flies in, docks,
  and goes on to another room or block. Travel is pod-to-bay, not
  walk-to-door.
- **Multi-seat**: a bot can have more than one bay, each with a role: pilot,
  gunner or passenger. The pilot steers and the gunners aim their own mounts.
- **Group aviation**: bots fly in formation. A carrier has bays sized for
  bots, not bikes, so bots dock into bigger bots in the same way: the socket
  nests.

## The lab: the penthouse

**Modelled 2026-12-02, local only.** The top storey of the round tower under
the home roof (`world.mjs` `LAB`, `labBoxes`; `view.mjs` buildCity `'lab'`).

- Triple height: floor 8.4 m under the roof, 13.4 m in radius, inside the
  tower's own wall (96 pillars as solids; glass band drawn inside and out).
- Hangar mouth: open full height on the south, 0.45 rad either side, striped
  jambs. A bot leaves in one piece.
- Four socket bays on the floor (`LAB_BAYS`): yellow frames with the bike's
  footprint in blue.
- Apron outside the mouth, and a 32-step stair round the outside of the tower
  from the apron up to the roof's edge, so it can be walked as well as flown.
- It is in the home room, so `ONE_ROOM` needs no exception. The tower's
  shaft, its window figures and the heads' solid now start under the lab.
- Still to do: building in the lab (objects need a `y`; today they stand at
  `{ x, z }` on the roof), and its permission: @jeffrey and @dreamdealer
  build there and builds stay, while the rest of the origin stays closed.
- Lower storeys come later, each a lab or hangar of its own.

## How it fits the code

- `match.mjs` already keeps bikes as `{ id, x, y, z, yaw, rider }` and sends
  them in each snapshot. A bot is a similar record: `{ id, objectId, stats,
  bays: [{ role, at, rider }] }`.
- The flight in `bike.mjs` is pure. A flying bot runs it with its own stats on
  the page and on the server.
- The page draws the bot from its build's geometry, with each docked bike
  drawn at its bay.

## First version

1. Vehicle nouns make a build a bot, with one pilot bay that fits the bike.
2. Fly in and press B to dock; B undocks.
3. Flight from `bike.mjs`, scaled by size.
4. Kept on its builder's tower floor. A direct floor link skips `ONE_ROOM`.

After that: walking mechs, mounted guns, ejection on destruction, extra bays
(gunner, passenger), hangars, then carriers.

## Permissions

- Anyone can dock in an empty bot: sit in the bay, look around, undock.
- Only its builder can start the engine. For anyone else the bot stays still,
  and the bay says whose bot it is.
- Later, a handle can give other handles engine rights (and, with multi-seat,
  rights per role). The server checks permission per handle per bot.

## Open decisions

- Should walking mechs come in the first version? Artur asked for a mecha.
- Where do bots stay while `ONE_ROOM` is on: only on floors, or in the plaza
  for the keeper?
