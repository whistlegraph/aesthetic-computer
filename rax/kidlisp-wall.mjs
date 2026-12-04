import { createKidLispScreen } from './ac/lib/kidlisp-screen.mjs';

export async function kidlispWall(code, { width = 96, height = 54, source: given = null, logical } = {}) {
  let source = given;
  if (!source) {
    const response = await fetch(new URL(`./kidlisp-source?code=${encodeURIComponent(code)}`, import.meta.url));
    if (!response.ok) throw Error(`no KidLisp for $${code}`);
    ({ source } = await response.json());
  }
  return createKidLispScreen(source, { width, height, logical, tolerateErrors: true });
}
