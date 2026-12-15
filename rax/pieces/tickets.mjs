import { ASKS } from '../ask-word.mjs';

// The private feed of Aesel asks has no deadlines. Learn a typical run from
// this tab's last five observed starts and finishes, once per batch.
const minute = 60000;
const running = status => status === 'working' || status === 'retrying';
const estimate = ms => ms <= 0 ? 'past estimate' :
  ms < minute ? '<1m left' : '~' + Math.ceil(ms / minute) + 'm left';

export function ticketQueue() {
  let board, current, samples = [], lastSecond;
  return {
    receive(next, now) {
      if (!next) {
        current = board = lastSecond = undefined;
        samples = [];
        return;
      }
      const lead = next.tickets.find(t => running(t.status));
      if (current && current.id !== lead?.id) {
        const ended = next.tickets.find(t => t.id === current.id);
        if (ended?.status === 'done' && current.observed && now > current.start)
          samples = [...samples.slice(-4), now - current.start];
        current = null;
      }
      if (lead && !current) {
        const previous = board?.tickets.find(t => t.id === lead.id);
        current = { id:lead.id, start:now, observed:!!board && (!previous || previous.status === 'queued') };
      }
      board = next;
      lastSecond = undefined;
    },
    read(now, force = false) {
      const second = Math.floor(now / 1000);
      if (!board || (!force && lastSecond === second)) return;
      lastSecond = second;
      const typical = [...samples].sort((a,b)=>a-b)[Math.floor(samples.length/2)] ?? 6 * minute;
      const left = current ? typical - (now - current.start) : 0;
      const blocked = board.tickets.some(t => t.status === 'approval' || t.status === 'paused');
      let ahead = 0;
      return { waiting:board.waiting, tickets:board.tickets.map(({ id, status, summary }) => {
        let time = '';
        if (running(status)) time = estimate(left);
        if (status === 'queued') {
          ahead++;
          time = blocked || (current && left <= 0) ? 'in line ' + ahead : estimate(left + ahead * typical);
        }
        return { id, status, summary, time };
      }) };
    },
  };
}

const colors = { working:'#71ebff', done:'#73efaa', failed:'#ff797c', stopped:'#ff967d' };
export function paint({ screen, wipe, ink, text, queue, force }) {
  const data = queue?.read(performance.now(), force);
  if (queue && !data) return false;
  const { tickets = [], waiting = 0 } = data || {};
  const w = screen.width, h = screen.height;
  wipe('#101424');
  ink('#c3afff').box(0,0,w,20);
  ink('#15102a').write('Aesel', { x:6, y:2, size:2 });
  const count = waiting + ' queued';
  ink('#15102a').write(count, { x:w-6-text.width(count), y:6 });
  if (!tickets.length) ink('#d4dbff').write('No ' + ASKS, { center:'xy' });
  const stride = Math.floor((h-20)/5);
  tickets.forEach(({id,status,time,summary}, i) => {
    const y = 20+i*stride;
    const color = colors[status] || '#ffcd76';
    if (i%2) ink('#1b2136').box(0,y,w,stride);
    ink(color).box(0,y+2,2,stride-4);
    const top = y + (summary ? 1 : Math.floor((stride-text.height(1))/2));
    ink('#bac4e8').write(id, { x:6, y:top });
    ink(color).write(status, { x:40, y:top });
    ink(color).write(time, { x:w-6-text.width(time), y:top });
    if (!summary) return;
    const title = summary;
    let cut = title.length;
    while (cut && text.width(title.slice(0,cut)) > w-12) cut--;
    if (cut < title.length) cut = title.lastIndexOf(' ',cut) > 12 ? title.lastIndexOf(' ',cut) : cut;
    ink('#ffffff').write(title.slice(0,cut), { x:6, y:y+10 });
    if (cut < title.length) ink('#ffffff').write(title.slice(cut).trim(), { x:6, y:y+18 });
  });
}
