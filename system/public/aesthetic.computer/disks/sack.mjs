// Sack's file controls live in the DOM so the browser can expose their names,
// focus order, and state to assistive technology.
export function meta({ params }) {
  return {
    title: params[0] ? `sack ${params[0]} - aesthetic.computer` : "sack - aesthetic.computer",
    desc: "A shareable directory of files that do not expire.",
  };
}

export function boot({ params, dom: { html } }) {
  const code = /^[a-z0-9]{1,12}$/i.test(params[0] || "") ? params[0] : "";
  html`
    <link rel="stylesheet" href="/aesthetic.computer/sack/style.css">
    <main id="sack" lang="en" data-native-controls tabindex="-1" data-code="${code}" aria-labelledby="sack-title">
      <div class="sack-wrap">
        <nav aria-label="Sack navigation">
          <a class="sack-brand" href="/sack"><span aria-hidden="true" class="sack-icon"></span>Sack</a>
          <a href="/prompt">AC prompt</a>
        </nav>
        <header>
          <h1 id="sack-title" tabindex="-1">Sack</h1>
          <p id="sack-meta"></p>
          <div class="actions" id="sack-tools"></div>
        </header>
        <p role="status" id="sack-status">Opening Sack…</p>
        <p role="alert" id="sack-error"></p>
        <section id="sack-upload" aria-label="Upload files" hidden>
          <button type="button" class="upload">Upload files</button>
          <span id="sack-drop-hint"></span>
          <input type="file" multiple hidden>
        </section>
        <ul id="sack-transfers" aria-label="Uploads"></ul>
        <section id="sack-files" aria-labelledby="sack-files-title" hidden>
          <h2 id="sack-files-title">Files</h2>
          <ul class="file-list"></ul>
        </section>
        <section id="sack-storage" aria-labelledby="sack-storage-title" hidden>
          <h2 id="sack-storage-title">Your space</h2>
          <p></p><meter aria-label="Storage used"></meter>
          <ul aria-label="Your other sacks"></ul>
        </section>
        <div id="sack-manage"></div>
      </div>
    </main>
    <script src="/aesthetic.computer/sack/ui.mjs"></script>
  `;
}

export function paint({ wipe }) { wipe(25, 24, 30); }

export function act({ event, net, hud, jump, store }) {
  if (!event.is("signal")) return;
  for (const message of event.signal) {
    if (message.type === "sack:created") {
      net.rewrite("sack~" + message.code);
      hud.label("sack " + message.code, "white");
    } else if (message.type === "sack:login") {
      store["prompt:splash"] = true;
      jump("prompt");
    }
  }
}
