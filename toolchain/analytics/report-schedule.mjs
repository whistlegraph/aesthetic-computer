// Only the SSH reports share the game host. Queue the actual work so a
// caller's deadline cannot release the slot while its process is still busy.
export const lithReports = ["visits", "referrers", "pieces", "audience", "rax", "handles", "braincells", "nopaint", "iosUsage"];

export function reportSchedule() {
  let idle = Promise.resolve();
  return (name, build) => {
    if (!lithReports.includes(name)) return build();
    const work = idle.then(build);
    idle = work.catch(() => {});
    return work;
  };
}
