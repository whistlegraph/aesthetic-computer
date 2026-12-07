// Parse the new TUI and its source modules without executing them. Called in a
// separate Node process so broken edits cannot take down the running session.
import {readdir, readFile} from 'node:fs/promises';
import {join, resolve} from 'node:path';
import {pathToFileURL, fileURLToPath} from 'node:url';
import {SourceTextModule} from 'node:vm';

const modules = new Map();

async function check(directory) {
  for (const entry of await readdir(directory, {withFileTypes: true})) {
    const file = join(directory, entry.name);
    if (entry.isDirectory()) await check(file);
    else if (entry.name.endsWith('.mjs') && entry.name!=='.tui-built.mjs') {
      try { modules.set(file, new SourceTextModule(await readFile(file, 'utf8'), {identifier: file})); }
      catch (error) { throw new Error(`${file}: ${error.message}`); }
    }
  }
}
// Only follow imports reachable from the TUI. A release can omit optional
// development modules that a different entry point would load.
async function checkImports(file, seen) {
  if (seen.has(file)) return;
  seen.add(file);
  const module = modules.get(file) || new SourceTextModule(await readFile(file, 'utf8'), {identifier: file});
  for (const specifier of module.dependencySpecifiers) {
    if (!specifier.startsWith('./') && !specifier.startsWith('../')) continue;
    const target = fileURLToPath(new URL(specifier, pathToFileURL(file)));
    if (target.endsWith('.mjs') || target.endsWith('.js')) {
      try { await checkImports(target, seen); }
      catch (error) { throw new Error(`${file} imports ${specifier}: ${error.message}`); }
    } else {
      await readFile(target);
    }
  }
}

try {
  const dir = resolve(process.argv[2]);
  await check(dir);
  await checkImports(join(dir, 'tui.mjs'), new Set());
}
catch (error) { console.error(error.message); process.exitCode = 1; }
