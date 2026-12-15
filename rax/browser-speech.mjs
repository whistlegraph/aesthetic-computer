// Use an installed English speech pack when available. Phones and embedded
// browsers can instead run Vosk in a Web Worker. Only /voice cloud may use
// the browser's remote speech service.
const runtime = 'https://cdn.jsdelivr.net/npm/vosk-browser@0.0.8/dist/vosk.js';
const integrity = 'sha384-nqyY8clHf93uBYFkgkACShMTuvE3U57yXSJaf0Ws+XgzcoUe6OB/1BiOfHqKOWeg';
const english = 'https://raw.githubusercontent.com/ccoreilly/vosk-browser/49772cd2fb0da14645cb73cea431a2ce6c6e90d0/models/vosk-model-small-en-us-0.15.tar.gz';
let loading;
function loadVosk() {
  return loading ??= new Promise((resolve, reject) => {
    const script = document.createElement('script');
    function finish(vosk) {
      clearTimeout(timeout);
      script.remove();
      if (vosk?.Model) resolve(vosk);
      else reject(new Error('Speech runtime unavailable'));
    }
    const timeout = setTimeout(finish, 45000);
    Object.assign(script, { src: runtime, integrity, crossOrigin: 'anonymous', referrerPolicy: 'no-referrer' });
    script.onload = () => finish(globalThis.Vosk);
    script.onerror = () => finish();
    document.head.append(script);
  }).catch(error => { loading = null; throw error; });
}

// Vosk caches the model in IndexedDB. Discard the worker, recognizer and
// pending results on every stop. No audio is posted to a server.
async function localSpeech({ rate, signal, onWords, onReady, onError }) {
  const Vosk = await loadVosk();
  if (signal.aborted) return;
  const model = new Vosk.Model(english, -1);
  const fail = () => { if (!signal.aborted) onError('speech failed'); };
  const timeout = setTimeout(fail, 120000);
  signal.addEventListener('abort', () => {
    clearTimeout(timeout);
    model.worker.terminate();
  }, { once: true });
  model.worker.addEventListener('error', fail);
  model.addEventListener('error', fail);
  model.on('load', ({ result }) => {
    if (signal.aborted) return;
    if (!result) return fail();
    clearTimeout(timeout);
    let rec;
    try { rec = new model.KaldiRecognizer(rate); }
    catch { return fail(); }
    let previous = '';
    rec.on('partialresult', ({ result }) => {
      if (signal.aborted || !result.partial || previous === result.partial) return;
      previous = result.partial;
      onWords(previous, false);
    });
    rec.on('result', ({ result }) => {
      if (signal.aborted) return;
      previous = '';
      onWords(result.text, true);
    });
    rec.addEventListener('error', fail);
    onReady(samples => {
      if (signal.aborted) return;
      try { rec.acceptWaveformFloat(samples, rate); } catch { fail(); }
    });
  });
}

export async function recognizeSpeech(options) {
  const { track, cloud, signal, onReady, onWords, onError, onLoading } = options;
  const Recognition = globalThis.SpeechRecognition || globalThis.webkitSpeechRecognition;
  const lang = 'en-US';
  let local = false;
  if (!cloud && Recognition?.available) {
    try { local = await Recognition.available({ langs: [lang], processLocally: true }) === 'available'; }
    catch { /* The browser has no local pack or the frame cannot use it. */ }
  }
  if (signal.aborted) return;
  let rec, retry, failures = 0;
  const clear = () => {
    clearTimeout(retry);
    const old = rec;
    rec = null;
    try { old?.abort(); } catch {}
  };
  signal.addEventListener('abort', clear, { once: true });
  const fallback = () => {
    clear();
    if (cloud) return onError('speech failed');
    onLoading();
    void localSpeech(options).catch(() => { if (!signal.aborted) onError('speech failed'); });
  };
  function start() {
    if (signal.aborted) return;
    try {
      const next = rec = new Recognition();
      if (local) {
        if (!('processLocally' in next)) return fallback();
        next.processLocally = true;
        if (!next.processLocally) return fallback();
      }
      const started = performance.now();
      Object.assign(next, { continuous: true, interimResults: true, lang, maxAlternatives: 1 });
      next.onstart = () => { if (rec === next) onReady(); };
      next.onresult = e => {
        if (rec !== next) return;
        failures = 0;
        // Continuous results include all previously final phrases. Feed each
        // changed phrase once so old captions and requests can't reappear.
        for (let i = e.resultIndex || 0; i < e.results.length; i++) {
          const result = e.results[i];
          onWords(result[0]?.transcript || '', !!result.isFinal);
        }
      };
      next.onerror = e => {
        if (rec !== next || e.error === 'no-speech') return;
        if (e.error === 'not-allowed') onError('denied');
        else fallback();
      };
      next.onend = () => {
        if (rec !== next) return;
        rec = null;
        // A browser can end the session in silence. Stop a tight failure
        // loop if the service keeps dropping without a single word.
        if (performance.now() - started > 3000) failures = 0;
        if (++failures > 3) return fallback();
        retry = setTimeout(start, failures * 250);
      };
      next.start(track);
    } catch { fallback(); }
  }
  if (Recognition && (local || cloud)) start();
  else fallback();
}
