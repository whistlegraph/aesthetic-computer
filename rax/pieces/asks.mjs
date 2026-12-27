import { ASKS } from '../ask-word.mjs';

// The private feed of Aesel asks has no deadlines. Learn a typical run from
// this tab's last five observed starts and finishes, once per batch.
const minute = 60000;
const running = status => status === 'working' || status === 'retrying';
const estimate = ms => ms <= 0 ? 'past estimate' :
  ms < minute ? '<1m left' : '~' + Math.ceil(ms / minute) + 'm left';

export function askQueue() {
  let board, current, samples = [], lastSecond;
  return {
    receive(next, now) {
      if (!next) {
        current = board = lastSecond = undefined;
        samples = [];
        return;
      }
      const lead = next.asks.find(t => !t.prox && running(t.status));
      if (current && current.id !== lead?.id) {
        const ended = next.asks.find(t => t.id === current.id);
        if (ended?.status === 'done' && current.observed && now > current.start)
          samples = [...samples.slice(-4), now - current.start];
        current = null;
      }
      if (lead && !current) {
        const previous = board?.asks.find(t => t.id === lead.id);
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
      const blocked = board.asks.some(t => !t.prox && ['approval','paused','testing','deploying'].includes(t.status));
      let ahead = 0;
      return { machine:board.machine, waiting:board.waiting, asks:board.asks.map(({ id, project, prox, status, summary, change, checks, revision, reason }) => {
        // Parallel slots do not share the release worker's ETA or queue.
        if (prox) return {id,status,summary:project.toUpperCase()+' '+prox,time:reason || '',checks};
        let time = '';
        if (running(status)) time = estimate(left);
        if (status === 'queued' && !['offline','paused'].includes(board.machine)) {
          ahead++;
          time = blocked || (current && left <= 0) ? 'in line ' + ahead : estimate(left + ahead * typical);
        }
        if (reason || revision) time = reason || revision;
        return { id, status, summary, time, change, checks };
      }) };
    },
  };
}

const colors = { working:'#71ebff', testing:'#71ebff', deploying:'#71ebff', claimed:'#71ebff',
  ready:'#73efaa', live:'#73efaa', done:'#73efaa', failed:'#ff797c', stopped:'#ff967d' };

function titleLines(title, width, measure) {
  const lines = [];
  while (title && lines.length < 2) {
    let cut = title.length;
    while (cut && measure(title.slice(0,cut)) > width) cut--;
    if (!cut) break;
    const space = title.lastIndexOf(' ', cut);
    if (cut < title.length && space > 12 && !lines.length) cut = space;
    let line = title.slice(0,cut);
    if (lines.length && cut < title.length) {
      while (line && measure(line+'...') > width) line = line.slice(0,-1);
      line += '...';
    }
    lines.push(line);
    title = title.slice(cut).trim();
  }
  return lines;
}

export function paint({ screen, wipe, ink, text, queue, force }) {
  const data = queue?.read(performance.now(), force);
  if (queue && !data) return false;
  const { asks = [], waiting = 0, machine } = data || {};
  const w = screen.width, h = screen.height;
  wipe('#101424');
  ink('#c3afff').box(0,0,w,20);
  ink('#15102a').write('Aesel', { x:6, y:2, size:2 });
  const count = machine && (!waiting || machine === 'offline' || machine === 'paused') && text.width(machine)<w-68
    ? machine : waiting + ' queued';
  ink('#15102a').write(count, { x:w-6-text.width(count), y:6 });
  if (!asks.length) ink('#d4dbff').write('No ' + ASKS, { center:'xy' });
  const stride = Math.floor((h-20)/5);
  const detail = asks[0]?.change;
  asks.slice(0,detail ? 4 : 5).forEach(({id,status,time,summary,checks}, i) => {
    const y = 20+(detail && i ? i+1 : i)*stride;
    const color = colors[status] || '#ffcd76';
    if (i%2) ink('#1b2136').box(0,y,w,stride);
    ink(color).box(0,y+2,2,stride-4);
    const top = y + (summary ? 1 : Math.floor((stride-text.height(1))/2));
    ink('#bac4e8').write(id, { x:6, y:top });
    ink(color).write(status, { x:40, y:top });
    ink(color).write(time, { x:w-6-text.width(time), y:top });
    if (!i && detail) {
      ink('#c3afff').write(detail.name,{x:6,y:y+stride+1});
      if (checks) {
        const passed = text.width(detail.name)+text.width(checks+' passed')<=w-17 ? checks+' passed' : checks+' ok';
        ink('#73efaa').write(passed,{x:w-6-text.width(passed),y:y+stride+1});
      }
      if (detail.colors) {
        const half = Math.floor(w/2);
        detail.colors.forEach((rgb,j) => {
          const left = j*half + 6;
          ink(rgb).box(left,y+stride+11,14,12);
          ink('#ffffff').write(rgb,{x:left+18,y:y+stride+13});
        });
      } else ink('#ffffff').write(detail.values,{x:6,y:y+stride+10,size:text.width(detail.values,2)<=w-12?2:1});
    }
    if (!summary) return;
    titleLines(summary,w-12,s=>text.width(s)).forEach((line,j) =>
      ink('#ffffff').write(line,{x:6,y:y+10+8*j}));
  });
}
