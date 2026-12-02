import { setTimeout as sleep } from "node:timers/promises";

// One reader per station. A short MP3 prefix lets a new decoder find its first
// frame immediately. Drop old bytes when the source reconnects.
export class WarmRelay {
  clients = new Set();
  recent = Buffer.alloc(0);

  constructor(url) {
    this.url = url;
  }

  async run() {
    let delay = 1000;
    let disconnected;
    for (;;) {
      const controller = new AbortController();
      const watchdog = setTimeout(() => controller.abort(), 15000);
      try {
        const source = await fetch(this.url, { signal: controller.signal,
          headers: { "Icy-MetaData": "0", "Accept": "audio/mpeg" } });
        if (!source.ok || !source.headers.get("content-type")?.startsWith("audio/mpeg")) {
          throw new Error(`invalid audio response (${source.status})`);
        }
        for await (const data of source.body) {
          watchdog.refresh();
          clearTimeout(disconnected);
          disconnected = undefined;
          delay = 1000;
          const chunk = Buffer.from(data);
          this.recent = Buffer.concat([this.recent, chunk]).subarray(-16384);
          for (const res of this.clients) {
            if (res.writableLength > 128 * 1024) res.destroy();
            else res.write(chunk);
          }
        }
      } catch (error) {
        console.warn(`Radio upstream ${this.url}: ${error.message}`);
      } finally {
        controller.abort();
        clearTimeout(watchdog);
        this.recent = Buffer.alloc(0);
        // Keep downstream decoders attached through a brief upstream restart.
        disconnected ??= setTimeout(() => {
          for (const res of this.clients) res.end();
          this.clients.clear();
        }, 15000);
      }
      await sleep(delay);
      delay = Math.min(delay * 2, 30000);
    }
  }

  listen(req, res) {
    if (!this.recent.length) {
      res.writeHead(503, { "Retry-After": "2" }).end("Station reconnecting");
      return;
    }
    res.writeHead(200, { "Content-Type": "audio/mpeg", "X-Accel-Buffering": "no" });
    if (req.method === "HEAD") return res.end();
    res.write(this.recent);
    this.clients.add(res);
    res.once("close", () => this.clients.delete(res));
  }
}
