// Every finished object is a KidLisp program, so each version gets a $code
// from AC's KidLisp store (identical source returns the same code).
const STORE = 'https://aesthetic.computer/api/store-kidlisp';

export function kidlispPublisher({ url = STORE, fetch = globalThis.fetch } = {}) {
  // (`parent`, 2026-11-29: the $code this source was made from, kept by the
  // store on a new code so a variation is a version of its piece.)
  return async (source, token = null, parent = null) => {
    const response = await fetch(url, {
      method: 'POST',
      headers: { 'Content-Type': 'application/json', ...(token ? { authorization: `Bearer ${token}` } : {}) },
      body: JSON.stringify({ source, ...(parent ? { parent } : {}) }),
      signal: AbortSignal.timeout(8000),
    });
    if (!response.ok) throw Error(`KidLisp store returned ${response.status}`);
    const { code } = await response.json();
    if (typeof code !== 'string' || !/^[A-Za-z0-9]{2,16}$/.test(code))
      throw Error('KidLisp store returned no code');
    return code;
  };
}
