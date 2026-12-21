import test from 'node:test';
import assert from 'node:assert/strict';
import { reportSchedule, lithReports } from './report-schedule.mjs';

test('SSH reports share one slot even after failure, local work runs independently', async () => {
  const schedule = reportSchedule();
  let busy = 0,
    peak = 0,
    resume;
  const block = new Promise((resolve) => {
    resume = resolve;
  });
  const started = [];
  const jobs = lithReports.map((name) =>
    schedule(name, async () => {
      started.push(name);
      peak = Math.max(peak, ++busy);
      await block;
      busy--;
      if (name === 'visits') throw new Error('offline');
      return name;
    }),
  );
  await schedule('social', async () => {});
  assert.deepEqual(started, ['visits']);
  resume();
  const result = await Promise.allSettled(jobs);
  assert.equal(result[0].status, 'rejected');
  assert.equal(peak, 1);
  assert.deepEqual(started, lithReports);
  assert.equal(result.at(-1).value, 'iosUsage');
});
