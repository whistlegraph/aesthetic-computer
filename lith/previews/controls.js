(() => {
  const button = document.querySelector("#ac-preview button");
  if (!button) return;
  const options = { cache: "no-store", redirect: "error" };
  const away = () => location.replace("/_preview/open#signed-out");
  let active = false;
  const channel = typeof BroadcastChannel === "function" ? new BroadcastChannel("ac-preview-access") : null;
  if (channel)
    channel.onmessage = (e) => {
      if (active && e.data === "logout") away();
    };
  async function verify() {
    try {
      const response = await fetch("/_preview/session", options);
      if (!response.ok) return;
      const data = await response.json();
      if (active && !data.active) return away();
      active = !!data.active;
      button.hidden = !active;
    } catch {
      /* Connectivity changes never create a session. */
    }
  }
  verify();
  addEventListener("pageshow", (e) => {
    if (e.persisted) verify();
  });
  document.addEventListener("visibilitychange", () => {
    if (active && !document.hidden) verify();
  });
  button.addEventListener("click", async () => {
    button.disabled = true;
    try {
      const response = await fetch("/_preview/logout", {
        ...options,
        method: "POST",
        headers: { "Content-Type": "application/json" },
        body: "{}",
      });
      if (!response.ok) throw Error();
      channel?.postMessage("logout");
      away();
    } catch {
      button.disabled = false;
      button.textContent = "Retry sign out";
    }
  });
})();
