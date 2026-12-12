// Port of Slab's IconRenderer: one edge per session, coloured by that session's status.
import Clutter from 'gi://Clutter';
import GLib from 'gi://GLib';
import St from 'gi://St';

const SIZE = 22;
const RADIUS = 9.5;
const MAX_SIDES = 8;
// The dark status palettes' cursor channel from AppDelegate.statusDecor (the top bar is always dark).
const colors = {
    blank: [50000, 50000, 50000], working: [14000, 62000, 30000], rendering: [58000, 18000, 40000],
    complete: [24000, 40000, 64000], awaiting: [65535, 46000, 10000], interrupted: [40000, 22000, 60000],
    stale: [65535, 20000, 20000],
};
const mix = (color, target, amount) => color.map(channel => channel + (target - channel) * amount);

function edgeColor({status, agentType}, phase) {
    const cool = agentType === 'codex' || agentType === 'aesel';
    let [r, g, b] = colors[status] ?? colors.blank;
    if (cool && status === 'complete')
        [r, g, b] = [65535, 15000, 14000];
    else if (cool)
        [r, g, b] = [r * 0.86, g, Math.min(65535, b * 1.14 + 2600)];
    const color = [r / 65535, g / 65535, b / 65535];
    if (status === 'awaiting')
        return mix(color, 1, 0.15 + 0.15 * Math.cos(phase * Math.PI * 4));
    if (status === 'stale')
        return mix(color, 0.1, 0.25 - 0.25 * Math.cos(phase * Math.PI * 2));
    return color;
}

function hue(h) {
    return [5, 3, 1].map(offset => {
        const k = (offset + h * 6) % 6;
        return 1 - 0.85 * Math.max(0, Math.min(k, 4 - k, 1));
    });
}

function stroke(cr, color, x0, y0, x1, y1) {
    cr.setSourceRGB(...color);
    cr.moveTo(x0, y0);
    cr.lineTo(x1, y1);
    cr.stroke();
}

export function draw(cr, sessions, phase, rotation) {
    const centre = SIZE / 2;
    const [dx, dy] = [Math.cos(rotation), -Math.sin(rotation)];
    const shown = sessions.slice(0, MAX_SIDES);
    cr.setLineCap(1);
    cr.setLineWidth(1.6);
    if (!shown.length) {
        // Idle: a slow line with a rainbow flowing along it, dimmer at the ends.
        cr.setLineWidth(1.8);
        for (let i = 0; i < 20; i++) {
            const [from, to] = [i / 10 - 1, (i + 1) / 10 - 1].map(t => t * RADIUS);
            const taper = 0.55 + 0.45 * Math.sin(i / 20 * Math.PI);
            stroke(cr, hue((phase + i * 0.03) % 1).map(channel => channel * taper),
                centre + dx * from, centre + dy * from, centre + dx * to, centre + dy * to);
        }
    } else if (shown.length < 3) {
        // One line, or two parallel bars that tilt as a rigid pair.
        const [half, offset] = shown.length === 1 ? [RADIUS, 0] : [8.5, 3.5];
        shown.forEach((session, i) => {
            const [x, y] = [centre - dy * offset * (1 - 2 * i), centre + dx * offset * (1 - 2 * i)];
            stroke(cr, edgeColor(session, phase), x - dx * half, y - dy * half, x + dx * half, y + dy * half);
        });
    } else {
        // Offset by half an edge so triangles point up and squares sit flat.
        const corner = k => {
            const angle = Math.PI / 2 - Math.PI / shown.length + 2 * Math.PI * k / shown.length - rotation;
            return [centre + RADIUS * Math.cos(angle), centre + RADIUS * Math.sin(angle)];
        };
        shown.forEach((session, k) => stroke(cr, edgeColor(session, phase), ...corner(k), ...corner(k + 1)));
    }
    if (sessions.length > MAX_SIDES) {
        cr.setSourceRGB(1, 1, 1);
        cr.rectangle(centre - 1.5, centre - 0.5, 3, 1);
        cr.rectangle(centre - 0.5, centre - 1.5, 1, 3);
        cr.fill();
    }
}

// Returns the actor plus a setter for the sessions it draws and a stop function.
export function polygon() {
    let sessions = [];
    let phase = 0;
    let rotation = 0;
    let timer = 0;
    let interval = 0;
    const area = new St.DrawingArea({width: SIZE, height: SIZE, y_align: Clutter.ActorAlign.CENTER});
    area.connect('repaint', () => {
        const cr = area.get_context();
        draw(cr, sessions, phase, rotation);
        cr.$dispose();
    });
    function tick() {
        const idle = !sessions.length;
        const scale = interval / 80;
        phase = (phase + (idle ? 0.006 : 0.025) * scale) % 1;
        if (idle)
            rotation += 0.010 * scale;
        else if (sessions.some(session => session.status !== 'stale'))
            rotation += 0.004 + 0.012 * sessions.filter(session => session.status === 'awaiting').length;
        area.queue_repaint();
        return GLib.SOURCE_CONTINUE;
    }
    function schedule() {
        const wanted = sessions.length ? 80 : 500;
        if (wanted === interval)
            return;
        if (timer)
            GLib.Source.remove(timer);
        interval = wanted;
        timer = GLib.timeout_add(GLib.PRIORITY_DEFAULT_IDLE, interval, tick);
    }
    schedule();
    return {
        area,
        set(value) {
            sessions = value;
            schedule();
            area.queue_repaint();
        },
        stop() {
            if (timer)
                GLib.Source.remove(timer);
            timer = 0;
        },
    };
}
