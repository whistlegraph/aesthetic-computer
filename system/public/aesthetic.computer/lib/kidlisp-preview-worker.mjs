// One selected program per worker. Its graph buffers and evaluator belong to it.
import { getCachedCodeMultiLevel } from "./kidlisp.mjs";
import { createKidLispScreen } from "./kidlisp-screen.mjs";

let screen;
self.onmessage = async ({ data }) => {
  try {
    if (data.code) {
      const source = data.source || await getCachedCodeMultiLevel(data.code);
      if (!source) throw Error("Missing source");
      screen = await createKidLispScreen(source, { width: data.width, height: data.height });
    } else if (data.point) {
      screen?.point(...data.point);
      return;
    }
    screen.sim();
    // The evaluator keeps its feedback buffer. Only transfer the display copy.
    const output = screen.step(data.output || new Uint8ClampedArray(screen.width * screen.height * 4));
    self.postMessage(output, [output.buffer]);
  } catch (error) {
    self.postMessage({ error: String(error) });
  }
};
