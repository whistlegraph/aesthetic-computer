// Run explicitly after editing the pickup. The first edition keeps its name.
import { freshSession } from '../shared/ac-token.mjs';
import { kidlispPublisher } from './kidlisp-code.mjs';
import { sourceGeometry } from './object-language.mjs';
import { WRIST_CODE, WRIST_SOURCE } from './wrist-pickup.mjs';

sourceGeometry({ name: WRIST_CODE, source: WRIST_SOURCE });
const root = await fetch('https://aesthetic.computer/api/store-kidlisp?code=' + WRIST_CODE);
if (!root.ok) throw Error('Cannot read $' + WRIST_CODE);
const {source} = await root.json();
if (source === WRIST_SOURCE) {
  console.log('$' + WRIST_CODE + ' is current.');
} else {
  const {access_token} = await freshSession();
  if (!access_token) throw Error('Sign in with ac-login first');
  const code = await kidlispPublisher()(WRIST_SOURCE, access_token, WRIST_CODE);
  console.log('$' + WRIST_CODE + ' → $' + code);
}
