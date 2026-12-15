import {test} from 'node:test';
import assert from 'node:assert/strict';
import {latestAeselFile, resolveAppDownload} from '../system/backend/app-downloads.mjs';
test('existing Mac releases keep their destinations',()=>{
  assert.equal(resolveAppDownload('aesel','aesel-0.8.3-arm64.dmg').location,'https://releases.aesthetic.computer/aesel/mac/aesel-0.8.3-arm64.dmg');
  assert.equal(resolveAppDownload('slab','Slab-1.1.dmg').version,'1.1');
});
test('Windows Aesel has its own release prefix',()=>{
  assert.deepEqual(resolveAppDownload('aesel','aesel-0.8.19-windows-x64-setup.exe'),{version:'0.8.19',location:'https://releases.aesthetic.computer/aesel/windows/aesel-0.8.19-windows-x64-setup.exe'});
});
test('NCCd for Linux is an RPM under its own prefix',()=>{
  assert.deepEqual(resolveAppDownload('nccd','nccd-0.1.0-1.fc45.x86_64.rpm'),{version:'0.1.0',location:'https://assets.aesthetic.computer/nccd/linux/nccd-0.1.0-1.fc45.x86_64.rpm'});
  assert.equal(resolveAppDownload('nccd','NCCd-0.3.22.dmg').location,'https://assets.aesthetic.computer/nccd/NCCd-0.3.22.dmg');
  for(const file of ['nccd-0.1.0-1.fc45.aarch64.rpm','../nccd-0.1.0-1.fc45.x86_64.rpm','nccd-0.1.0-1.fc45.x86_64.rpm\n','nccd-0.1.0.rpm']) assert.equal(resolveAppDownload('nccd',file),null);
});
test('unknown apps, architectures and URL/path injection do not redirect',()=>{
  for(const app of ['__proto__','constructor','unknown',null,{}]) assert.equal(resolveAppDownload(app,'aesel-0.8.19-windows-x64-setup.exe'),null);
  for(const file of [null,{},'../aesel-0.8.19-windows-x64-setup.exe','https://evil.test/aesel-0.8.19-windows-x64-setup.exe','aesel-0.8.19-windows-arm64-setup.exe','aesel-0.8.19-windows-x64-setup.exe?url=https://evil.test','aesel-0.8.19-windows-x64-setup.exe\n']) assert.equal(resolveAppDownload('aesel',file),null);
});

test('latest Aesel downloads stay on the requested platform and version', async () => {
  const dmg = 'aesel-0.8.26-arm64.dmg';
  const file = 'aesel-0.8.26-windows-x64-setup.exe';
  const manifest = data => async () => Response.json({version: '0.8.26', ...data});
  assert.equal(await latestAeselFile('mac', manifest({dmg})), dmg);
  assert.equal(await latestAeselFile('windows', manifest({file})), file);
  assert.equal(await latestAeselFile('../mac', () => assert.fail()), null);
  for (const data of [{}, {dmg: file}, {dmg: '../' + dmg}, {dmg, version: '1.0.0'}])
    await assert.rejects(latestAeselFile('mac', manifest(data)), /Invalid release/);
  await assert.rejects(latestAeselFile('windows', () => new Response('', {status: 404})), /unavailable/);
});
