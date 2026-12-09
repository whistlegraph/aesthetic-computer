export const AC_ORIGIN = /(^|\.)aesthetic\.computer$/.test(globalThis.location?.hostname || '')
  ? ''
  : 'https://aesthetic.computer';

// (The name a signed-in upload is kept under in its owner's folder: the time, dotted, with no '-', as the prompt's are.)
export const tapeName = (at = new Date()) =>
  at.toISOString().replace(/[-:]/g, '.').replace('T', '.').replace('Z', '').split('.').slice(0, 7).join('.') +
  '.zip';

// → { code, slug, url } of the posted tape.
export async function postTape(
  tape,
  { token = null, seconds = 0, source = 'rax-demo', origin = AC_ORIGIN } = {},
) {
  if (!token) throw Error('Sign in to post your replay');
  const headers = { Authorization: `Bearer ${token}` };
  if (!tape.uploadedSlug) {
    const ask = await fetch(`${origin}/presigned-upload-url/zip/${tapeName()}/user`, { headers });
    if (!ask.ok) throw new Error(`no place to put the tape (${ask.status})`);
    const { uploadURL, slug: given, error } = await ask.json();
    if (error || !uploadURL) throw new Error(error || 'no place to put the tape');
    const name = new URL(uploadURL, origin || globalThis.location?.origin).pathname.split('/').pop();
    const slug = given ? given.replace(/\.[^.]+$/, '') : name.slice(0, name.lastIndexOf('.'));
    const put = await fetch(uploadURL, {
      method: 'PUT',
      body: tape.file,
      headers: {
        'Content-Type': 'application/zip',
        'Content-Disposition': 'inline',
        'x-amz-acl': 'public-read',
      },
    });
    if (!put.ok) throw new Error(`the tape did not upload (${put.status})`);
    tape.uploadedSlug = slug;
  }
  const slug = tape.uploadedSlug;
  const track = await fetch(`${origin}/api/track-tape`, {
    method: 'POST',
    headers: { 'Content-Type': 'application/json', ...headers },
    body: JSON.stringify({ slug, ext: 'zip', metadata: { totalDuration: seconds, source } }),
  });
  const done = await track.json().catch(() => ({}));
  if (!track.ok || !done.code)
    throw new Error(done.message || done.error || `no !code came back (${track.status})`);
  return { code: done.code, slug: done.slug || slug, url: `https://aesthetic.computer/!${done.code}` };
}
