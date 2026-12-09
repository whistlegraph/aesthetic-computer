import {test} from 'node:test';
import assert from 'node:assert/strict';
import {resolveAppDownload} from '../system/backend/app-downloads.mjs';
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
