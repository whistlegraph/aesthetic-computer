// 💥 A take for a changelog token: take the drone, climb, tip the eye down
// (nose up and forward: a drone climbs by flying where it looks), then
// dive at the land at full boost, so it goes up (client.mjs droneHit).
export default async function droneCrash(page, { delay }) {
  await page.mouse.click(640, 360);
  await delay(2200); // (the arrival, typed in)
  await page.evaluate(() => window.rax.spectate());
  await delay(1200);
  await page.evaluate(() => window.rax.look({ pitch: 30 }));
  await page.keyboard.down('KeyW'); await delay(2000); await page.keyboard.up('KeyW');
  await page.evaluate(() => window.rax.look({ pitch: -40 }));
  await delay(600);
  await page.keyboard.down('KeyE'); await page.keyboard.down('KeyW');
  await delay(3500);
  await page.keyboard.up('KeyW'); await page.keyboard.up('KeyE');
}
