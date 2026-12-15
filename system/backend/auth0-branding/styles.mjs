import { readFile } from 'node:fs/promises';

export const cardFile = new URL('../../public/auth0/card.css', import.meta.url);
export const handleFile = new URL('handle.css', cardFile);

export async function loginCSS() {
  const sheets = await Promise.all([cardFile, handleFile, new URL('./login.css', import.meta.url)]
    .map(file => readFile(file, 'utf8')));
  return sheets.join('\n');
}
