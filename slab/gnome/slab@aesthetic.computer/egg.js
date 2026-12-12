// The prox egg each session's terminal wears: a port of Slab's flat rock sigil
// (SigilRenderer.image), drawn from the same seed with the same draws, so a
// session's rock here is the rock the Macs would draw for it.
import Clutter from 'gi://Clutter';
import GLib from 'gi://GLib';
import St from 'gi://St';

const SIZE = 56;
const MASK = (1n << 64n) - 1n;
// Seconds per turn; negative turns the other way. Calm states rest.
const spin = {working: 8, rendering: 8, awaiting: -4};

function splitMix(seed) {
    let state = seed & MASK;
    const next = () => {
        state = (state + 0x9e3779b97f4a7c15n) & MASK;
        let z = state;
        z = ((z ^ (z >> 30n)) * 0xbf58476d1ce4e5b9n) & MASK;
        z = ((z ^ (z >> 27n)) * 0x94d049bb133111ebn) & MASK;
        return z ^ (z >> 31n);
    };
    return {
        unit: () => Number(next() >> 11n) / 2 ** 53,
        int: (low, high) => low + Number(next() % BigInt(high - low + 1)),
    };
}

function hsb(h, s, b) {
    return [5, 3, 1].map(offset => {
        const k = (offset + ((h % 1) + 1) % 1 * 6) % 6;
        return b - b * s * Math.max(0, Math.min(k, 4 - k, 1));
    });
}

const clamp = (value, low, high) => Math.max(low, Math.min(high, value));

// Every rng draw below is in SigilRenderer's order: change one and the rock changes.
export function drawRock(cr, seed) {
    const rng = splitMix(seed);
    const centre = SIZE / 2;
    const outer = SIZE * 0.42;
    // AppKit draws with y up; flip so the rock is not a mirror image of the Mac's.
    cr.translate(0, SIZE);
    cr.scale(1, -1);

    const aspect = 0.55 + 0.45 * rng.unit();
    const rMin = 0.78 - 0.42 * rng.unit();
    const dip = (rng.unit() - 0.5) * 2.2;
    const satMood = 0.66 + 0.34 * rng.unit();
    const briMood = 0.34 + 0.24 * rng.unit();

    // Silhouette: hashed radii joined by a closed Catmull-Rom curve.
    const count = rng.int(5, 9);
    const turn = rng.unit() * 2 * Math.PI;
    const points = [];
    for (let k = 0; k < count; k++) {
        const r = outer * (rMin + (1 - rMin) * rng.unit());
        const angle = turn + 2 * Math.PI * k / count;
        points.push([centre + r * Math.cos(angle) * aspect, centre + r * Math.sin(angle)]);
    }
    const at = i => points[(i + count) % count];
    cr.moveTo(...points[0]);
    for (let i = 0; i < count; i++) {
        const [p0, p1, p2, p3] = [at(i - 1), at(i), at(i + 1), at(i + 2)];
        cr.curveTo(p1[0] + (p2[0] - p0[0]) / 6, p1[1] + (p2[1] - p0[1]) / 6,
            p2[0] - (p3[0] - p1[0]) / 6, p2[1] - (p3[1] - p1[1]) / 6, ...p2);
    }
    cr.closePath();
    cr.clip();

    const h0 = rng.unit();
    const fan = 0.10 + 0.40 * rng.unit();
    const veinHue = h0 + 0.5;

    // The beds tilt as a set inside the fixed silhouette.
    cr.translate(centre, centre);
    cr.rotate(dip);
    cr.translate(-centre, -centre);
    const reach = outer * 1.9;
    const [left, right, bottom, top] = [centre - reach, centre + reach, centre - reach, centre + reach];
    const amp = reach * 0.10 * rng.unit();
    const freq = (0.6 + 2.2 * rng.unit()) * Math.PI / reach;
    const phase = rng.unit() * 2 * Math.PI;
    const wave = x => amp * Math.sin(freq * x + phase);

    const bedCount = rng.int(3, 6);
    const weights = Array.from({length: bedCount}, () => 0.5 + rng.unit());
    const total = weights.reduce((a, b) => a + b, 0);
    const beds = [];
    let edge = 0;
    for (let i = 0; i < bedCount; i++) {
        const s = clamp(satMood + (rng.unit() - 0.5) * 0.16, 0, 1);
        const b = clamp(briMood * (i % 2 ? 1.06 : 0.68) + (rng.unit() - 0.5) * 0.10, 0.16, 1);
        edge += weights[i] / total;
        beds.push({h: h0 + fan * rng.int(0, 2), s, b, edge});
    }

    // Fine folded striations, coloured by the bed they fall in, with neon flecks.
    const span = top - bottom;
    const striation = Math.max(0.7, span * 0.012);
    for (let y = bottom; y < top; y += striation) {
        const bed = beds.find(candidate => (y - bottom) / span <= candidate.edge) ?? beds[bedCount - 1];
        let color;
        if (rng.unit() < 0.09) {
            color = hsb(veinHue + 0.5 * rng.unit(), 1, 1);
        } else {
            const grain = (rng.unit() - 0.5) * 0.20;
            const drift = (rng.unit() - 0.5) * 0.015;
            color = hsb(bed.h + drift + 1, bed.s, clamp(bed.b + grain, 0.10, 1));
        }
        cr.setSourceRGB(...color);
        cr.moveTo(left, y + wave(left));
        for (let x = left; x <= right; x += 2)
            cr.lineTo(x, y + wave(x));
        cr.lineTo(right, y + wave(right));
        const high = y + striation + 0.5;
        cr.lineTo(right, high + wave(right));
        for (let x = right; x >= left; x -= 2)
            cr.lineTo(x, high + wave(x));
        cr.lineTo(left, high + wave(left));
        cr.closePath();
        cr.fill();
    }

    // Gashes: a few neon or quartz fractures across the rock.
    cr.setLineCap(1);
    for (let gashes = rng.int(0, 3); gashes > 0; gashes--) {
        const angle = rng.unit() * 2 * Math.PI;
        const offset = (rng.unit() - 0.5) * outer * 1.3;
        const [dx, dy] = [Math.cos(angle), Math.sin(angle)];
        cr.setLineWidth(0.7 + 1.4 * rng.unit());
        if (rng.unit() < 0.5)
            cr.setSourceRGBA(...hsb(rng.unit(), 1, 1), 0.95);
        else
            cr.setSourceRGBA(0.96, 0.96, 0.96, 0.9);
        cr.moveTo(centre - dy * offset - dx * reach, centre + dx * offset - dy * reach);
        cr.lineTo(centre - dy * offset + dx * reach, centre + dx * offset + dy * reach);
        cr.stroke();
    }
}

function egg(session) {
    let seed = '';
    let status = '';
    const rock = new St.DrawingArea({width: SIZE, height: SIZE});
    rock.set_pivot_point(0.5, 0.5);
    rock.connect('repaint', () => {
        const cr = rock.get_context();
        drawRock(cr, BigInt('0x' + seed));
        cr.$dispose();
    });
    const label = new St.Label({
        x_align: Clutter.ActorAlign.CENTER,
        style: 'font-size: 10px; font-weight: bold; color: white; text-shadow: 0 1px 2px black;',
    });
    const actor = new St.BoxLayout({orientation: Clutter.Orientation.VERTICAL, reactive: false});
    actor.add_child(rock);
    actor.add_child(label);
    return {
        actor,
        update(next) {
            label.text = next.name;
            if (next.seed !== seed) {
                seed = next.seed;
                rock.queue_repaint();
            }
            if (next.status === status)
                return;
            status = next.status;
            rock.remove_all_transitions();
            const seconds = spin[status];
            if (seconds) {
                rock.ease({
                    rotation_angle_z: rock.rotation_angle_z + Math.sign(seconds) * 360,
                    duration: Math.abs(seconds) * 1000,
                    mode: Clutter.AnimationMode.LINEAR,
                    repeatCount: -1,
                });
            }
        },
    };
}

// Parks an egg in the top right of each session's window, under the title bar.
export function eggs(windows) {
    const bound = new Map(); // session id -> {window, egg, signals}
    let sessions = [];
    let search = 0;

    function release(id) {
        const entry = bound.get(id);
        for (const signal of entry.signals)
            entry.window.disconnect(signal);
        entry.egg.actor.destroy();
        bound.delete(id);
    }

    function place({window, egg}) {
        const frame = window.get_frame_rect();
        const buffer = window.get_buffer_rect();
        egg.actor.set_position(frame.x - buffer.x + frame.width - SIZE - 26, frame.y - buffer.y + 52);
    }

    function find(session) {
        const taken = new Set(Array.from(bound.values(), entry => entry.window));
        const free = windows().filter(window => !taken.has(window));
        const byTitle = free.find(window => (window.get_title() ?? '').includes(session.token));
        if (byTitle)
            return byTitle;
        // One window per terminal process (foot): the session's ancestor owns it.
        const mine = free.filter(window => session.pids.includes(window.get_pid()));
        return mine.length === 1 && windows().filter(w => w.get_pid() === mine[0].get_pid()).length === 1 ? mine[0] : null;
    }

    function sync() {
        const live = new Set(sessions.map(session => session.id));
        for (const id of bound.keys()) {
            if (!live.has(id))
                release(id);
        }
        let missing = 0;
        for (const session of sessions) {
            if (!bound.has(session.id)) {
                const window = find(session);
                const parent = window?.get_compositor_private();
                if (!parent) {
                    missing++;
                    continue;
                }
                const entry = {window, egg: egg(session), signals: []};
                parent.add_child(entry.egg.actor);
                entry.signals.push(window.connect('size-changed', () => place(entry)),
                    window.connect('unmanaging', () => release(session.id)));
                bound.set(session.id, entry);
                place(entry);
            }
            bound.get(session.id).egg.update(session);
        }
        return missing;
    }

    return {
        set(value) {
            sessions = value;
            // A new session shows its name in its window title for two seconds; look for it then.
            let tries = 0;
            if (search)
                GLib.Source.remove(search);
            search = 0;
            if (sync()) {
                search = GLib.timeout_add(GLib.PRIORITY_DEFAULT, 250, () => {
                    if (sync() && ++tries < 16)
                        return GLib.SOURCE_CONTINUE;
                    search = 0;
                    return GLib.SOURCE_REMOVE;
                });
            }
        },
        stop() {
            if (search)
                GLib.Source.remove(search);
            search = 0;
            for (const id of [...bound.keys()])
                release(id);
        },
    };
}
