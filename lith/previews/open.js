(() => {
  // Remove the fragment before displaying the page. Never send it on a GET,
  // including to link scanners, analytics, referrers or the server access log.
  const takeToken = () => {
    const token = location.hash.slice(1);
    history.replaceState(null, "", location.pathname);
    return token;
  };
  let first = takeToken();
  addEventListener(
    "DOMContentLoaded",
    () => {
      render(first);
      first = "";
      // Same-tab links after logout only change the fragment.
      addEventListener("hashchange", () => render(takeToken()));
    },
    { once: true },
  );
  function render(token) {
    const intro = document.querySelector("#intro");
    const hint = document.querySelector("#hint");
    const button = document.querySelector("button");
    button.hidden = true;
    button.disabled = false;
    button.onclick = null;
    button.textContent = "Open preview";
    intro.textContent = "Private preview";
    hint.textContent = "Open the invitation from your email.";
    const signedOut = token === "signed-out";
    if (signedOut) {
      intro.textContent = "Signed out";
      hint.textContent = "Use a new invitation to return to this preview.";
      return;
    }
    if (!/^[A-Za-z0-9_-]{43}$/.test(token)) {
      if (token) hint.textContent = "This link is incomplete. Open the original invitation from your email.";
      return;
    }
    intro.textContent = "You’re invited to preview";
    hint.textContent = "This link works once. You’ll stay signed in for 7 days on this device.";
    button.hidden = false;
    button.onclick = async () => {
      if (button.disabled) return;
      button.disabled = true;
      button.textContent = "Opening…";
      try {
        const result = await fetch("/_preview/redeem", {
          method: "POST",
          redirect: "error",
          cache: "no-store",
          headers: { "Content-Type": "application/json" },
          body: JSON.stringify({ token }),
        });
        if (result.status === 403) {
          token = "";
          const current = await fetch("/_preview/session", { cache: "no-store", redirect: "error" });
          if (current.ok) {
            const { active, destination } = await current.json();
            if (active && destination && new URL(destination, location.origin).origin === location.origin) {
              location.replace(destination);
              return;
            }
          }
          intro.textContent = "Private preview";
          button.hidden = true;
          hint.textContent = "This invitation has expired or was already used. Ask for a new link.";
          return;
        }
        if (!result.ok) throw Error();
        const { destination } = await result.json();
        const next = new URL(destination, location.origin);
        if (next.origin !== location.origin) throw Error();
        const check = await fetch("/_preview/session", { cache: "no-store", redirect: "error" });
        if (!check.ok || !(await check.json()).active) {
          button.hidden = true;
          hint.textContent =
            "This browser couldn’t keep you signed in. Enable cookies and ask for a new link.";
          return;
        }
        token = "";
        location.replace(next.href);
      } catch {
        button.disabled = false;
        button.textContent = "Try again";
        hint.textContent = "The preview didn’t open. Check your connection and try again.";
      }
    };
  }
})();
