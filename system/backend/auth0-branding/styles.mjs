import { readFile } from 'node:fs/promises';

export const cardFile = new URL('../../public/auth0/card.css', import.meta.url);

export async function loginCSS() {
  const sheets = await Promise.all([cardFile, new URL('./login.css', import.meta.url)]
    .map(file => readFile(file, 'utf8')));
  return sheets.join('\n');
}
