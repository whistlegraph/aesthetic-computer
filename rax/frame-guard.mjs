// 🩹 A frame that throws is caught, and the next one throws again: the picture
// stands still while the page is alive, which reads as a frozen build
// (2026-11-29: the debugging layer called a name its own function had
// shadowed, sixty times a second, and the setting was kept across reloads).
// This counts frames that fail in a row. After `shedAfter` it asks the client
// to put down what is optional (`shed`); if frames still fail at `alertAfter`
// it asks for the person to be told (`alert`). One good frame ends the run:
// `recovered` says what was shed, or `clear` takes the alert down.
export function frameGuard({ shed, recovered, alert, clear, shedAfter = 30, alertAfter = 150 }) {
  let streak = 0, shedWhat = null, alerted = false;
  return {
    get streak() { return streak; },
    ok() {
      if (!streak) return;
      if (alerted) clear?.();
      else if (shedWhat) recovered?.(shedWhat);
      streak = 0; shedWhat = null; alerted = false;
    },
    // True when this failure is worth a line in the console: the first of a run, then one in 300.
    failed(error) {
      streak++;
      if (streak === shedAfter) shedWhat = { what: shed?.(error) || null, error };
      if (streak === alertAfter) { alerted = true; alert?.(error); }
      return streak === 1 || streak % 300 === 0;
    },
  };
}
