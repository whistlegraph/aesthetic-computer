import test from 'node:test';
import assert from 'node:assert/strict';
import {createPanel, painter} from '../panel.mjs';
import * as piece from '../pieces/tickets.mjs';

const minute = 60000;
const board = (...states) => ({
  waiting:states.filter(s => s === 'queued').length,
  tickets:states.map((status,i) => ({id:'abcde'+i, status, summary:'Task '+i})),
});

test('an active batch shares one estimate, independent of repeated updates', () => {
  const queue = piece.ticketQueue();
  const times = now => queue.read(now).tickets.map(t => t.time);
  queue.receive(board('queued','queued','queued'), 0);
  const work = board('working','working','queued');
  queue.receive(work, minute);
  assert.deepEqual(times(minute), ['~6m left','~6m left','~12m left']);
  queue.receive(work, 2*minute);
  assert.deepEqual(times(2*minute), ['~5m left','~5m left','~11m left']);
  queue.receive(board('done','done','working'), 4*minute);
  assert.deepEqual(times(4*minute), ['','','~3m left']);
  queue.receive(board('done','done','working','queued'), 7*minute);
  assert.deepEqual(times(7*minute).slice(2), ['past estimate','in line 1']);
});

test('blocked work has no countdown and a disconnected feed clears its history', () => {
  const queue = piece.ticketQueue();
  queue.receive(board('approval','queued'), 0);
  assert.deepEqual(queue.read(0).tickets.map(t => t.time), ['','in line 1']);
  queue.receive(board('working'), minute);
  queue.receive(board('done'), 2*minute);
  queue.receive(null, 3*minute);
  assert.equal(queue.read(3*minute), undefined);
  queue.receive(board('working'), 4*minute);
  assert.equal(queue.read(4*minute).tickets[0].time, '~6m left');
});

test('an older ticket without a title keeps its status and estimate without a placeholder', () => {
  const queue = piece.ticketQueue(), data = board('working','queued');
  delete data.tickets[0].summary;
  queue.receive(data, performance.now());
  const lines = [], g = painter(208,156);
  g.write = value => lines.push(value);
  piece.paint({...g, queue});
  assert.deepEqual(lines, ['Aesel','1 queued','abcde0','working','~6m left','abcde1','queued','~12m left','Task 1']);
});

test('the side panel fits five summaries and repaints only when pixels change', () => {
  const queue = piece.ticketQueue(), data = board('working','queued','queued','stopped','done');
  data.tickets[4].summary = 'W'.repeat(48);
  const g = painter(208,156), lines = [];
  g.write = (value,{x,y,size=1}) => {
    assert.ok(x>=0 && x+g.text.width(value,size)<=208);
    assert.ok(y>=0 && y+g.text.height(size)<=156);
    lines.push(value);
  };
  queue.receive(data, performance.now());
  piece.paint({...g, queue});
  assert.ok(lines.includes('Task 0') && lines.includes('Task 3'));
  assert.equal(lines.slice(-2).join(''),data.tickets[4].summary);
  const panel = createPanel({id:'tickets', cols:208, rows:156, piece, host:{queue}});
  queue.receive(data, performance.now());
  panel.step();
  assert.equal(panel.frame,1);
  panel.step();
  assert.equal(panel.frame,1);
  queue.receive(board('done'), performance.now());
  panel.step();
  assert.equal(panel.frame,2);
});
