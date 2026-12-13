// 🗺️ A film may be set in a region rax keeps hidden from players (partitions.mjs: a region with a `debug` name is up only when
// RAX_DEBUG_REGIONS names it; the cliffs went hidden for launch on 2026-12-12). The film's own server turns them all on, unless the
// shoot was told which. Imported by shoot.mjs before the server, so partitions.mjs reads it when it first loads.
process.env.RAX_DEBUG_REGIONS ||= 'all';
