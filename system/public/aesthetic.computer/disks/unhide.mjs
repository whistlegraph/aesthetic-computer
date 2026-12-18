import { prefillPaintingCommand } from "./common/painting-command.mjs";

export function boot(api) {
  prefillPaintingCommand(api, "unhide");
}
