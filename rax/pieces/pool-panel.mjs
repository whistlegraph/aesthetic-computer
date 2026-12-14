// The room shares a station. Each visitor has their own wrist controls,
// volume and tab. Only a private ticket feed can open the Aesel page.
import { wristPiece, wristRadioRows } from '../wrist.mjs';
import { ticketQueue, paint as paintTickets } from './tickets.mjs';

const apps = [{ id:'radio', label:'Radio' }, { id:'clock', label:'Clock' }];
const privateApps = [...apps, { id:'tickets', label:'Aesel' }];
const back = (x,y) => x >= 75 && x < 133 && y >= 0 && y < 20;

export function poolPiece(radio) {
  const queue = ticketQueue();
  let tab = 'radio', privateFeed = false, returning = false, volume = 100;
  let dirty = true, next = 0;
  const face = wristPiece({ press(id) {
    if (id.startsWith('tune:')) {
      const station = id.slice(5);
      radio.tune(station === radio.current()?.id ? null : station);
    } else if (id === 'volume-up' || id === 'volume-down') {
      volume = Math.max(0, Math.min(100, volume + (id === 'volume-up' ? 10 : -10)));
    } else if (id === 'clock' || id === 'radio' || (privateFeed && id === 'tickets')) {
      tab = id;
    }
  }});
  return {
    get volume() { return volume / 100; },
    receive(board, now) {
      queue.receive(board, now);
      if (!!board !== privateFeed) {
        privateFeed = !!board;
        tab = privateFeed ? 'tickets' : 'radio';
        returning = false;
        dirty = true;
      }
    },
    act(api) {
      const e = api.event;
      if (tab === 'tickets') {
        if (e.is('touch')) returning = back(e.x,e.y);
        if (e.is('lift')) {
          if (returning && back(e.x,e.y)) tab = 'radio';
          returning = false;
          dirty = true;
        }
      } else {
        face.act(api);
        if (e.is('touch') || e.is('lift')) dirty = true;
      }
    },
    paint(api) {
      if (tab === 'tickets') {
        const changed = paintTickets({ ...api, queue, force:dirty });
        dirty = false;
        if (changed === false) return false;
        api.ink('#271f46').box(75, 0, 58, 20);
        api.ink('#ffffff').write('Radio', { center:'x', y:6 });
        return;
      }
      const now = performance.now();
      if (!dirty && now < next) return false;
      next = now + 100;
      dirty = false;
      const selected = radio.current();
      const date = new Date(radio.clock());
      face.set({ items:privateFeed ? privateApps : apps, tab, overlayCursor:true,
        time:{ h:date.getUTCHours(), m:date.getUTCMinutes() },
        rows:tab === 'radio' ? wristRadioRows(radio.stations(), selected) : [],
        radioStatus:'Pool ' + (selected && !volume ? selected.label : radio.status()) + ' ' + volume + '%',
        ...(tab === 'radio' ? radio.signal() : {}),
      });
      face.paint(api);
    },
  };
}
