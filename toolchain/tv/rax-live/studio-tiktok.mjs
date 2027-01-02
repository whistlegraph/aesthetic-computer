// Press LIVE Center's two buttons from a headless browser. A stream key only
// reaches TikTok's preview. Going public and ending both take a click by the
// signed-in creator. Never print page text, the stream key or a cookie.
import { chromium } from "playwright-core";
import { mkdir, writeFile } from "node:fs/promises";
import { homedir } from "node:os";
import { join } from "node:path";

const producer = "https://livecenter.tiktok.com/producer";
export const profilePath = () =>
  process.env.RAX_TV_TIKTOK_PROFILE || join(homedir(), ".local/share/rax-tiktok-center");

async function open(headless = true) {
  const context = await chromium.launchPersistentContext(profilePath(), {
    headless, channel: "chrome", viewport: { width: 1440, height: 900 },
    args: ["--mute-audio"],
  });
  const page = context.pages()[0] || (await context.newPage());
  return { context, page };
}

// Signed in means LIVE Center stays on its own page. It shows the stream key
// when idle, Go LIVE at a preview and a timer during a show. A signed-out
// browser is sent to the login page.
async function signedIn(page) {
  await page.goto(producer, { waitUntil: "domcontentloaded", timeout: 30000 });
  const own = page.getByRole("button", { name: /^(copy stream key|go live|server url and stream key|\d{1,2}:\d\d:\d\d)$/i });
  const seen = await own.first().waitFor({ timeout: 25000 }).then(() => true, () => false);
  return seen && page.url().startsWith("https://livecenter.tiktok.com/");
}

const button = (scope, name) => scope.getByRole("button", { name, exact: true });

export async function tiktok(action, { shot, title, topic } = {}) {
  if (title !== undefined && !/^[a-zA-Z0-9][a-zA-Z0-9 .!?_#-]{1,30}$/.test(title)) throw Error("Invalid title");
  // The topic a show is filed under, by the words TikTok lists it with: a show of a named game is found by
  // people looking for that game. Without one, or if TikTok has none by that name, it is "Gaming | Others".
  if (topic !== undefined && !/^[a-zA-Z0-9][a-zA-Z0-9 |&.:'!-]{1,40}$/.test(topic)) throw Error("Invalid topic");
  if (!["check", "publish", "stop"].includes(action)) throw Error("Unknown LIVE Center action");
  const { context, page } = await open();
  try {
    const ready = await signedIn(page);
    if (shot) await page.screenshot({ path: shot });
    if (!ready) return "signed out";
    if (action === "check") return "signed in";
    if (action === "publish") {
      // The button only appears once TikTok shows the incoming feed as ready.
      // A click on a page that is still loading opens nothing. Press again.
      const dialog = page.getByRole("dialog").first();
      const end = Date.now() + 60000;
      for (;;) {
        await button(page, "Go LIVE").first().click({ timeout: 45000 });
        if (await dialog.waitFor({ timeout: 4000 }).then(() => true, () => false)) break;
        if (Date.now() > end) throw Error("The Go LIVE settings did not open");
      }
      if (title) await dialog.locator("textarea").first().fill(title, { timeout: 5000 });
      // TikTok forgets the topic between shows. A show still starts without one.
      const filed = await button(dialog, "Add topic").click({ timeout: 4000 }).then(async () => {
        if (topic) {
          // Its own search box, if it has one, then the entry by its exact words.
          await page.getByPlaceholder(/search/i).last().fill(topic, { timeout: 2500 }).catch(() => {});
          if (await page.getByText(topic, { exact: true }).first().click({ timeout: 4000 }).then(() => true, () => false)) return topic;
          await page.getByPlaceholder(/search/i).last().fill("", { timeout: 2500 }).catch(() => {});
        }
        await page.getByText("Gaming | Others", { exact: true }).first().click({ timeout: 4000 });
        return "Gaming | Others";
      }).catch(() => "none");
      if (shot) await page.screenshot({ path: shot }).catch(() => {});
      await button(dialog, "Go LIVE").click({ timeout: 8000 });
      await dialog.waitFor({ state: "hidden", timeout: 20000 });
      return topic ? `live, filed under ${filed}` : "live";
    }
    // The running timer opens the panel that holds End now. A click on a
    // page that is still loading opens nothing, so press again.
    const timer = page.getByRole("button", { name: /^\d{1,2}:\d\d:\d\d$/ }).first();
    const end = page.getByRole("dialog").getByRole("button", { name: /^end( live| now)?$/i }).first();
    const limit = Date.now() + 40000;
    for (;;) {
      await timer.click({ timeout: 15000 });
      if (await end.waitFor({ timeout: 4000 }).then(() => true, () => false)) break;
      if (Date.now() > limit) throw Error("The End panel did not open");
    }
    await end.click({ timeout: 8000 });
    // Closing the browser at once drops the request. TikTok shows the
    // show's summary when it has ended the room. The timer cannot tell: the
    // open panel hides it from the page's roles.
    await page.getByRole("button", { name: /^(got it|view analytics)$/i }).first().waitFor({ timeout: 25000 });
    return "ended";
  } catch (error) {
    // Leave a private picture of where the page stopped. Never print it.
    const folder = join(homedir(), ".cache/rax-tv");
    await mkdir(folder, { recursive: true, mode: 0o700 }).catch(() => {});
    await page.screenshot({ path: join(folder, "tiktok-" + action + ".png") }).catch(() => {});
    await writeFile(join(folder, "tiktok-error"), String(error?.message).split("\n")[0].slice(0, 200) + "\n", { mode: 0o600 }).catch(() => {});
    throw error;
  } finally {
    await context.close();
  }
}

if (import.meta.main) {
  try {
    const info = process.env.RAX_TV_DASHBOARD && JSON.parse(process.env.RAX_TV_DASHBOARD);
    console.log(await tiktok(process.argv[2], { shot: process.env.RAX_TV_TIKTOK_SHOT, title: info?.title, topic: info?.topic }));
  } catch {
    console.error("LIVE Center action did not complete. Private details suppressed.");
    process.exitCode = 1;
  }
}
