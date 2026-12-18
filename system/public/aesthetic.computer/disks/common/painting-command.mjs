// Only a submitted prompt line may change a painting. Do not route these
// lines through sketch, prompt-log or a URL's !autorun.
export function isPaintingCommand(text) {
  return /^\s*(hide|unhide|nuke)(?:\s|~|$)/i.test(text);
}

let confirmation;
export function cancelPaintingCommand() {
  confirmation = undefined;
}

export async function paintingCommand({ user, net, notice, store }, text) {
  const pending = confirmation;
  cancelPaintingCommand();
  const [verb, target, confirm, ...extra] = text.trim().split(/[\s~]+/);
  const action = verb.toLowerCase();
  const code = target?.match(/^#([a-zA-Z0-9]{1,12})$/)?.[1];
  const warn = message => notice(message, ["yellow", "maroon"]);
  if (!code || extra.length || (confirm && (action !== "nuke" || confirm !== "confirm"))) {
    warn(`Use ${action} #code`);
    return;
  }
  if (!user?.sub) {
    warn("Sign in first");
    return;
  }

  const body = { ext: "png", action, code };
  if (action === "nuke") {
    if (!confirm) {
      confirmation = { code, user: user.sub, expires: Date.now() + 30000 };
      warn(`Unlist #${code} and delete its ATProto record?\nnuke #${code} confirm`);
      return;
    }
    if (pending?.code !== code || pending.user !== user.sub || Date.now() >= pending.expires) {
      return warn(`Enter nuke #${code} first`);
    }
    body.confirmed = true;
  }

  let result;
  try {
    result = await net.userRequest("PUT", "/api/track-media", body);
  } catch {
    return warn(`Could not ${action} #${code}`);
  }
  if (result?.status === 401 || result?.message === "unauthorized") return warn("Sign in again");
  if (result?.status === 404) return warn(`No painting #${code} on your account`);
  if (result?.status !== 200 || result.code !== code || typeof result.hidden !== "boolean") {
    return warn(`Could not ${action} #${code}`);
  }

  const key = `painting-code:${code}`;
  if (store[key]) store[key] = { ...store[key], nuked: result.hidden };
  if (result.mirror === "failed") warn(`#${code} unlisted. ATProto deletion failed`);
  else notice(`#${code} ${result.hidden ? "unlisted" : "listed"}${result.mirror === "removed" ? ". ATProto record removed" : ""}`);
  return true;
}

// Forwarding pieces prefill a line, never a confirmation or a live action.
export function prefillPaintingCommand({ params, hash, jump }, verb) {
  const code = (params[0] || hash || "").replace(/^(?:#|%23)/, "");
  jump(`prompt~${verb}` + (/^[a-zA-Z0-9]{1,12}$/.test(code) ? ` #${code}` : ""));
}
