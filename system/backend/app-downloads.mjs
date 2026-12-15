// Fixed release hosts and exact filenames only; never redirect an arbitrary URL.
const releases = [
  ['slab', /^Slab-(\d+(?:\.\d+){1,2})\.dmg$/, 'https://assets.aesthetic.computer/slab/'],
  ['nccd', /^NCCd-(\d+(?:\.\d+){1,2})\.dmg$/, 'https://assets.aesthetic.computer/nccd/'],
  ['nccd', /^nccd-(\d+(?:\.\d+){1,2})-\d+\.fc\d+\.x86_64\.rpm$/, 'https://assets.aesthetic.computer/nccd/linux/'],
  ['aesel', /^aesel-(\d+(?:\.\d+){1,2})-arm64\.dmg$/, 'https://releases.aesthetic.computer/aesel/mac/'],
  ['aesel', /^aesel-(\d+(?:\.\d+){1,2})-windows-x64-setup\.exe$/, 'https://releases.aesthetic.computer/aesel/windows/'],
];
export function resolveAppDownload(app, file) {
  if (typeof app !== 'string' || typeof file !== 'string') return null;
  for (const [name, pattern, base] of releases) {
    const match = app === name && file.match(pattern);
    if (match) return {version:match[1], location:base+file};
  }
  return null;
}

// Resolve at click time. The public manifests name files, never redirect URLs.
export async function latestAeselFile(platform, request = fetch) {
  if (platform !== 'mac' && platform !== 'windows') return null;
  const base = 'https://releases.aesthetic.computer/aesel/' + platform + '/';
  const response = await request(base + 'latest.json', {signal: AbortSignal.timeout(5000)});
  if (!response.ok) throw new Error('Release manifest unavailable');
  const manifest = await response.json();
  const file = platform === 'mac' ? manifest.dmg : manifest.file;
  const release = resolveAppDownload('aesel', file);
  if (!release || release.location !== base + file || release.version !== manifest.version)
    throw new Error('Invalid release manifest');
  return file;
}
