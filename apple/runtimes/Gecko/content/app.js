// This local window owns the menu shortcuts. Only the isolated content
// process sees the page. No privileged objects are exported to it.
window.addEventListener('load', () => {
  const page = document.getElementById('ac');
  const open = url => page.loadURI(Services.io.newURI(url), {
    triggeringPrincipal: Services.scriptSecurityManager.createNullPrincipal({}),
  });
  const target = Services.env.get('AC_GECKO_PAGE');
  const test = /^http:\/\/127\.0\.0\.1:\d+\/[0-9a-f-]{36}\/$/i.test(target);
  if (!test && !target.startsWith('https://aesthetic.computer/')) {
    Services.startup.quit(Ci.nsIAppStartup.eAttemptQuit);
    return;
  }
  document.title = Services.env.get('AC_GECKO_NIGHTLY') === '1'
    ? 'Aesthetic.Computer · Gecko Nightly' : 'Aesthetic.Computer · Gecko';
  window.addEventListener('keydown', event => {
    if (!event.metaKey || event.altKey || event.ctrlKey) return;
    switch (event.key.toLowerCase()) {
      case 'q': case 'w': Services.startup.quit(Ci.nsIAppStartup.eAttemptQuit); break;
      case 'r': page.reload(); break;
      case 'l': open('https://aesthetic.computer/prompt'); break;
      default: return;
    }
    event.preventDefault();
  }, true);
  open(target);
  if (test && Services.env.get('AC_BOWL_SMALL') === '1') {
    window.resizeTo(480, 330);
    window.moveTo(screen.availLeft + screen.availWidth - 480, screen.availTop);
  } else window.focus();
  page.focus();
  if (test) {
    const pulse = setInterval(() => {
      if (page.contentTitle === 'AC · Bowl complete') {
        clearInterval(pulse);
        Services.startup.quit(Ci.nsIAppStartup.eAttemptQuit);
      }
    }, 500);
  }
}, { once: true });
