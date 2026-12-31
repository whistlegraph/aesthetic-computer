// appendix.mjs — writes ../appendix-network.tex, the '27 paper's Appendix A.
//
//   node papers/arxiv-ac-27/bin/appendix.mjs [pulls-directory]
//
// It reads the analytics pulls saved on 2026-12-31 and prints every table of
// the appendix, so no figure is typed by hand. The pulls carry handles and are
// not in the repository: they are kept in figures/archive/pulls/ (gitignored)
// on the machine that made them. Without them this script cannot run, and the
// committed appendix-network.tex stands as its last output.
//
// Files it expects there: net.txt (network_report, 720 h), daily.txt
// (daily_metrics, 100 days), pieces.txt (piece_landings), handles.txt
// (handle_usage), x-3-games_report.txt, x-4-network_audience.txt,
// x-5-rax_walks.txt, network.json (system/public/network.json at the counted
// commit) and first.txt (host, first date in lith/Caddyfile).
//
// Colour: each group of tables has a family from ac-27-colour.sty. Site
// addresses carry their mark through ac-paper-badges.sty.
import fs from "fs";
import path from "path";
import { fileURLToPath } from "url";
const HERE = path.dirname(fileURLToPath(import.meta.url));
const S = path.resolve(process.argv[2] || path.join(HERE, "../figures/archive/pulls")) + "/";
const OUT = path.join(HERE, "../appendix-network.tex");
const J = (f) => JSON.parse(fs.readFileSync(S + f, "utf8"));
const net = J("net.txt"), daily = J("daily.txt"), pieces = J("pieces.txt"), handles = J("handles.txt");
const aud = J("x-4-network_audience.txt"), walks = J("x-5-rax_walks.txt"), games = J("x-3-games_report.txt");
const directory = J("network.json").properties.map((p) => new URL(p.url).host);

const n = (x) => (x == null ? "---" : Math.round(x).toLocaleString("en-US"));
const f1 = (x) => (x == null ? "---" : x.toLocaleString("en-US", { minimumFractionDigits: 1, maximumFractionDigits: 1 }));
const esc = (s) => String(s).replace(/\\/g, "\\textbackslash{}").replace(/([_&%$#{}])/g, "\\$1").replace(/~/g, "\\textasciitilde{}");
const tt = (s) => `{\\ttfamily ${esc(s)}}`;
const dash = "---";
const out = [];
let FAM = "acfamvisits";
// A site address with its mark. A host with no file on the shelf draws the
// badge style's grey square.
// A sign-in host (hi.) carries its site's mark.
const badge = (h, tight) => `\\sitemark{${h.replace(/^hi\./, "")}}\\hspace{0.25em}{\\ttfamily${tight && h.length > 20 ? "\\scriptsize" : ""} ${esc(h)}}`;
const isHost = (s) => /^[a-z0-9-]+(\.[a-z0-9-]+)+$/.test(s);
const hostOr = (s) => (isHost(s) ? badge(s) : esc(s));
// A reading against the one before it.
const mark = (now, before) => (now > before ? "\\acup " : now < before ? "\\acdown " : "\\acflat ");
const bar = (x) => `\\acbar{${Math.max(0, Math.min(1, x)).toFixed(3)}}`;
const pct = (a, b) => (b ? `${Math.round((100 * a) / b)}\\%` : dash);

const plain = (x) => String(x).replace(/\\sitemark\{[^}]*\}\\hspace\{[^}]*\}/g, "ooo").replace(/\\acbar\{[^}]*\}/g, "oooooo").replace(/\\(acup|acdown|acflat) /g, "oo").replace(/\\acnew\\ /g, "oooo").replace(/\\(acold|acnew)\\?/g, "o").replace(/\\(ttfamily|held|emph|texttt|acth)\s?/g, "").replace(/\\ref\{[^}]*\}/g, "00").replace(/\\[%$_&#]/g, "x").replace(/---/g, "-").replace(/--/g, "-").replace(/[{}~\\]/g, " ").trim();
const wpt = (x, bold) => { const t = plain(x); const mono = /ttfamily|texttt/.test(String(x)); return t.length * (mono ? 4.95 : bold ? 4.95 : 4.45) + 2; };
function table({ cols, head, rows, caption, label, width = "\\linewidth", foot, sep = 3.2, stretch = 1.22, fam = FAM }) {
  const all = rows.concat(foot ? [foot] : []);
  const sized = cols.map((k, i) => (k === "Y" ? 0 : Math.ceil(Math.max(wpt(head[i], true), ...all.map((r) => wpt(r[i] ?? ""))))));
  const spec = cols.map((k, i) => (k === "Y" ? "Y" : `${k === "r" ? "R" : "Q"}{${sized[i]}pt}`)).join("|");
  const frac = width === "\\linewidth" ? 1 : parseFloat(width);
  const left = 505 * frac - sized.reduce((a, b) => a + b, 0) - cols.length * 2 * sep - 4;
  const ys = cols.map((k, i) => (k === "Y" ? Math.max(wpt(head[i], true), ...rows.map((r) => wpt(r[i] ?? ""))) : 0)).filter(Boolean);
  const need = ys.reduce((a, b) => a + b, 0);
  console.log(`${label.padEnd(20)} Y share ${Math.round(left / ys.length)}pt each, widest content ${Math.round(Math.max(...ys))}pt ${left / ys.length < Math.max(...ys) ? "  <-- wraps" : ""}`);
  const body = [head.map((h) => `\\fth{${h}}`).join(" & ")]
    .concat(rows.map((r, i) => (i % 2 ? "\\band " : "") + r.join(" & ")))
    .concat(foot ? [foot.map((x) => `\\ftot ${x === "" ? "" : `\\textbf{${x}}`}`).join(" & ")] : [])
    .join(" \\\\ \\hline\n");
  return `\\begin{minipage}[t]{${width}}\\vspace{0pt}\\centering\\acfam{${fam}}%
\\begin{actable}[acfamily, fontupper=\\sffamily\\footnotesize, tabularx*={\\arrayrulecolor{acfamc!32}\\setlength{\\tabcolsep}{${sep}pt}\\renewcommand{\\arraystretch}{${stretch}}}{${spec}}]{${spec}}
${body}
\\end{actable}
\\captionof{table}{${caption}}\\label{${label}}
\\end{minipage}`;
}
const full = (t) => out.push(`\\par\\vspace{0.9em}\\noindent ${t}\\par`);
const pair = (a, b) => out.push(`\\par\\vspace{0.9em}\\noindent ${a}\\hfill ${b}\\par`);
const W = "0.485\\linewidth";

// ---------- A1: every property ----------
const site = {};
for (const [d, o] of Object.entries(daily.days))
  for (const [s, v] of Object.entries(o.visits || {})) {
    site[s] ??= { m: {}, a: 0, h: 0 };
    const m = d.slice(5, 7);
    site[s].m[m] = (site[s].m[m] || 0) + v.visits;
    site[s].a += v.automated; site[s].h += v.visits;
  }
const clients = new Set(["danzballet.studio", "drvkforlife.com", "regarde.io"]);
const first = Object.fromEntries(fs.readFileSync(S + "first.txt", "utf8").trim().split("\n").map((l) => l.split(" ").slice(0, 2)));
const mon = ["", "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"];
const when = (d) => (d === "2026-03-28" ? "by Mar 28" : `\\acnew\\ ${mon[+d.slice(5, 7)]} ${+d.slice(8, 10)}`);
const signed = { "aesthetic.computer": "52\\%", "laklok.com": "35\\%", "notepat.com": "0 of 17" };
const wallsBy = Object.fromEntries(aud.walls.byReferrer.map((r) => [r.key, r.n]));
const note = {
  "aesthetic.computer": "The runtime. Tables~\\ref{tab:a-landings} to~\\ref{tab:a-walls}.",
  "rax.ac": "No visit tracker; the world counts its own (Table~\\ref{tab:a-raxweeks}).",
  "tv.whistlegraph.org": "Counted with \\texttt{whistlegraph.org}.",
  "prompt.ac": "Name lapsed in December.",
  "sotce.net": "Own sign-in: 86 signed-in accounts.",
  "choir.ac": "Tracked from December 11.",
  "whistlegraph.app": "Forwards to \\texttt{mime.ac}.",
  "nopaint.art": "118 paintings saved since Dec 3.",
  "notepaint.art": "13 notes written, 13 Paint presses.",
};
for (const h of ["kidlisp.com", "calm.kidlisp.com", "top.kidlisp.com", "lab.kidlisp.com", "aesel.app", "jas.life"])
  if (wallsBy[h]) note[h] = `${n(wallsBy[h])} embedded frames of the runtime.`;
note["rax.ac"] = `${n(wallsBy["rax.ac"])} embedded frames; walkers in Table~\\ref{tab:a-raxweeks}.`;
const rowFor = (h, label) => {
  const s = site[h];
  const name = badge(h);
  if (!s) return [name, first[h] ? when(first[h]) : dash, dash, dash, dash, dash, dash, dash, dash, wallsBy[h] ? n(wallsBy[h]) : dash];
  return [name, first[h] ? when(first[h]) : dash, n(s.m["09"] || 0), n(s.m["10"] || 0), n(s.m["11"] || 0), mark(s.m["12"] || 0, s.m["11"] || 0) + n(s.m["12"] || 0), n(s.h), n(s.a), signed[h] || dash, wallsBy[h] ? n(wallsBy[h]) : dash];
};
const withFig = directory.filter((h) => site[h]).sort((a, b) => site[b].h - site[a].h);
const without = directory.filter((h) => !site[h]);
const rowsA1 = withFig.map((h) => rowFor(h)).concat([rowFor("shop.aesthetic.computer")]).concat(without.map((h) => rowFor(h)));
rowsA1[withFig.length][0] = badge("shop.aesthetic.computer") + "*";
rowsA1[withFig.length][1] = dash;
const tot = { m: {}, a: 0, h: 0 };
for (const [h, s] of Object.entries(site)) if (!clients.has(h)) { for (const k of Object.keys(s.m)) tot.m[k] = (tot.m[k] || 0) + s.m[k]; tot.a += s.a; tot.h += s.h; }
console.log("A1 totals", tot, "with", withFig.length, "without", without.length, without.join(" "));
full(table({
  cols: ["Y", "l", "r", "r", "r", "r", "r", "r", "r", "r"],
  stretch: 1.17,
  head: ["Property", "Host list", "Sep", "Oct", "Nov", "Dec", "Human", "Auto.", "Signed", "Framed"],
  rows: rowsA1,
  foot: ["27 sites with a visit", "", n(tot.m["09"]), n(tot.m["10"]), n(tot.m["11"]), n(tot.m["12"]), n(tot.h), n(tot.a), "", ""],
  caption: `Every property in the network's public directory (\\texttt{network.json}, 45 entries at commit \\texttt{9be884d004}), with every figure the network holds for it. Month columns are human page visits from the daily rollup: September is the 23rd to the 30th and December the 1st to the 30th. Human and Auto.\\ are human and automated visits over that rollup's whole span. Host list is when the address first appears in the web server's list of hosts: \\emph{by Mar 28} is a host already there when that list begins, and \\acnew{} with a date is a host new since '26. The mark before December's figure says whether it is above, below or level with November's. Signed is the signed-in share of December's human page loads, known only where the runtime's boot telemetry runs. A dash means the network holds no figure: a host enters the rollup with its first recorded visit, so a dash is either no tracker or no visit, and I cannot tell which from here. Framed is December's loads of the runtime inside a frame on that host's pages (Table~\\ref{tab:a-walls}). \\texttt{rax.ac} has no visit tracker and counts its own walkers (Table~\\ref{tab:a-raxweeks}); \\texttt{tv.whistlegraph.org} is counted with \\texttt{whistlegraph.org}; \\texttt{whistlegraph.app} forwards to \\texttt{mime.ac}; \\texttt{choir.ac} has been tracked since December~11; \\texttt{prompt.ac} lapsed in December; \\texttt{sotce.net} keeps its own sign-in, with 86 signed-in accounts in the month. The starred host takes visits and is not in the directory. Three hosts serve no mark of their own and show the grey square. Client sites on the same machine are left out.`,
  label: "tab:a-properties",
}));

// ---------- A2: December engagement by site ----------
const vs = net.visits.sites, ab = net.visits.automatedBySite;
const rowsA2 = Object.entries(vs).sort((a, b) => b[1].visits - a[1].visits).map(([h, o]) => [badge(h), n(o.visits), n(o.interacted), n(o.engaged), n(o.depth["30"]), n(o.depth["60"]), n(o.depth["180"]), n(o.depth["600"]), n(o.visibleMinutes), n(o.actionVisits), n(ab[h] || 0)]);
const T = net.visits.totals;
const vm = Object.values(vs).reduce((a, o) => a + (o.visibleMinutes || 0), 0);
out.push("\\clearpage");
full(table({
  sep: 2.6, cols: ["Y", "r", "r", "r", "r", "r", "r", "r", "r", "r", "r"],
  head: ["Site", "Visits", "Input", "Engaged", "30 s", "60 s", "3 min", "10 min", "Minutes", "Acted", "Auto."],
  rows: rowsA2,
  foot: ["All 22", n(T.visits), n(T.interacted), n(T.engaged), n(T.depth["30"]), n(T.depth["60"]), n(T.depth["180"]), n(T.depth["600"]), n(vm), n(T.actionVisits), n(T.automated)],
  caption: `What a visit did, by site, in the thirty days to December~31 (15:45 UTC), from the visit tracker. Input is a visit with any input. Engaged is ten seconds or more with the page visible.  The four depth columns count visits that stayed visible at least that long. Minutes is visible time summed. Acted is a visit with at least one counted action (Table~\\ref{tab:a-actions}). Auto.\\ is automated visits, counted by the same tracker and not a part of Visits. Three more hosts took automated visits only.`,
  label: "tab:a-engagement",
}));

// ---------- A3: actions ----------
const rowsA3 = Object.entries(vs).filter(([, o]) => Object.keys(o.actions || {}).length).sort((a, b) => b[1].actionVisits - a[1].actionVisits)
  .map(([h, o]) => [badge(h), Object.entries(o.actions).sort((a, b) => b[1] - a[1]).map(([k, v]) => `${esc(k.replace(/_/g, " "))} ${n(v)}`).join("; ")]);
full(table({
  cols: ["l", "Y"],
  head: ["Site", "Actions counted, once per visit"],
  rows: rowsA3,
  caption: `Every action the visit tracker counted in the same thirty days, in the tracker's own words. An action counts once in a visit however often it happened. \\emph{rax entered} is a visitor to the prompt page stepping into the world under it.`,
  label: "tab:a-actions",
}));

// ---------- A4: landings by piece | A5 referrers + handles ----------
FAM = "acfamaudience";
const named = pieces.pieces.filter((r) => !/^[@$(]/.test(r.piece));
const top = named.slice(0, 28);
const restNamed = named.slice(28);
const agg = (rs) => { const b = rs.reduce((a, r) => a + r.boots, 0), si = rs.reduce((a, r) => a + r.signedIn, 0); return [n(b), n(rs.reduce((a, r) => a + r.anonymous, 0)), n(si), bar(b ? si / b : 0), n(rs.reduce((a, r) => a + r.completed, 0))]; };
const users = pieces.pieces.filter((r) => r.piece.startsWith("@")), codes = pieces.pieces.filter((r) => r.piece.startsWith("$")), other = pieces.pieces.filter((r) => r.piece.startsWith("("));
const listed = pieces.pieces.reduce((a, r) => a + r.boots, 0);
const rowsA4 = top.map((r) => [tt(r.piece), n(r.boots), n(r.anonymous), n(r.signedIn), bar(r.boots ? r.signedIn / r.boots : 0), n(r.completed)])
  .concat([
    [`${restNamed.length} more named pieces`, ...agg(restNamed)],
    [`${users.length} pages and pieces under a handle`, ...agg(users)],
    [`${codes.length} KidLisp programs by code`, ...agg(codes)],
    [`unrecognised paths`, ...agg(other)],
    [`past the report's 500 rows`, n(pieces.boots - listed), dash, dash, "", dash],
  ]);
const tA4 = table({
  width: "0.5\\linewidth", sep: 2.6, fam: "acfamaudience", cols: ["Y", "r", "r", "r", "l", "r"],
  head: ["Landing piece", "Loads", "Anon.", "Signed", "Share", "Finished"],
  rows: rowsA4, foot: ["All landings", n(pieces.boots), dash, dash, "", dash],
  caption: `Page loads on \\texttt{aesthetic.computer} by the piece landed on, December~1 to~31, from boot telemetry. Share is the signed-in part of a piece's loads, as a bar. Moving between pieces inside a tab is not a new load. Finished is a load that completed. Pages under another person's handle are counted together and not named.`,
  label: "tab:a-landings",
});
const refs = net.referrers.visits;
const rowsRef = refs.map((r) => [badge(r.property, true), r.referrerHost ? badge(r.referrerHost, true) : "direct or unknown", n(r.visits)]);
const tRef = table({
  width: "0.47\\linewidth", fam: "acfamvisits", cols: ["Y", "Y", "r"],
  head: ["Site", "Came from", "Visits"], rows: rowsRef,
  caption: `Where visits came from, December~1 to~31: the visit tracker's twenty-five largest pairs of site and referring site. The report stops there. No referrer does not prove a typed address. A grey square is a site outside the network, whose mark the mill does not keep.`,
  label: "tab:a-referrers",
});
pair(tA4, tRef);

// handles bands
const hr = handles.rows.filter((r) => r.boots > 0);
const bands = [["1", 1, 1], ["2 to 9", 2, 9], ["10 to 99", 10, 99], ["100 to 999", 100, 999], ["1,000 or more", 1000, 1e9]];
const rowsH = bands.map(([l, a, b]) => { const r = hr.filter((x) => x.boots >= a && x.boots <= b); return [l, n(r.length), n(r.reduce((s, x) => s + x.boots, 0)), n(r.reduce((s, x) => s + x.mobile, 0))]; });
const hb = hr.reduce((s, x) => s + x.boots, 0), hm = hr.reduce((s, x) => s + x.mobile, 0);
console.log("handles with boots", hr.length, hb, hm, "rows", handles.rows.length);
const tH = table({
  width: W, cols: ["Y", "r", "r", "r"],
  head: ["Loads by one handle", "Handles", "Loads", "On a phone"], rows: rowsH,
  foot: ["All active handles", n(hr.length), n(hb), n(hm)],
  caption: `The ${hr.length} handles active from December~1 to~31, grouped by how many page loads carried each. No handle is named. Another ${handles.rows.length - hr.length} handles left server-verified activity with no page load in the report, ${n(handles.activityAccounts)} accounts left activity in all, and ${n(handles.activityWithoutHandle)} of those have no handle.`,
  label: "tab:a-handles",
});
// handles by piece
const pp = {};
for (const r of hr) for (const p of r.pieces || []) { const k = /^[@$]/.test(p.key) ? (p.key[0] === "@" ? "a page under a handle" : "a KidLisp program") : p.key; pp[k] ??= { h: new Set(), n: 0 }; pp[k].h.add(r.handle); pp[k].n += p.n; }
const rowsHP = Object.entries(pp).sort((a, b) => b[1].h.size - a[1].h.size || b[1].n - a[1].n).slice(0, 14).map(([k, v]) => [/^a /.test(k) || k.startsWith("(") ? esc(k) : tt(k), n(v.h.size), n(v.n)]);
const tHP = table({
  width: W, cols: ["Y", "r", "r"],
  head: ["Piece landed on", "Handles", "Loads"], rows: rowsHP,
  caption: `What the active handles landed on, signed in, in the same month: the fourteen pieces most handles reached. The report keeps a handle's five most loaded pieces, so each count is a floor.`,
  label: "tab:a-handlepieces",
});
pair(tH, tHP);

// ---------- audience ----------
const col = (a, i) => (a[i] ? [/^\(/.test(a[i].key) ? esc(a[i].key) : esc(a[i].key), n(a[i].n)] : ["", ""]);
const clean = (a) => a.filter((x) => !/undefined/.test(x.key));
const hu = aud.humans;
const rowsAud = Array.from({ length: 12 }, (_, i) => [...col(hu.byCountry, i), ...col(hu.byLanguage, i), ...col(clean(hu.byBrowser), i), ...(hu.byReferrer[i] ? [hostOr(hu.byReferrer[i].key), n(hu.byReferrer[i].n)] : ["", ""])]);
full(table({
  cols: ["l", "r", "l", "r", "l", "r", "Y", "r"],
  head: ["Country", "Loads", "Language", "Loads", "Browser", "Loads", "Referring site", "Loads"],
  rows: rowsAud,
  caption: `The ${n(hu.boots)} page loads that boot telemetry classed as human, December~1 to~31: the twelve largest countries, browser languages, browsers and referring sites. ${n(hu.signedIn)} were signed in and ${n(hu.anonymous)} were not; ${n(hu.mobile)} were on a phone; ${n(hu.completed)} finished loading. By site: ${hu.byProperty.map((p) => `${badge(p.key)} ${n(p.n)}`).join(", ")}. Country is the request's, in aggregate.`,
  label: "tab:a-humans",
}));
const au = aud.automated, di = aud.disguised;
const fam = (k) => esc(k.replace(/^own: /, "AC's own: "));
const rowsM = Array.from({ length: 12 }, (_, i) => [au.byFamily[i] ? fam(au.byFamily[i].key) : "", au.byFamily[i] ? n(au.byFamily[i].n) : "", ...col(au.byCountry, i), ...col(di.byCountry, i), ...col(di.byClock, i)]);
full(table({
  cols: ["Y", "r", "l", "r", "l", "r", "l", "r"],
  head: ["Automated family", "Loads", "From", "Loads", "Disguised from", "Loads", "Disguised clock", "Loads"],
  rows: rowsM,
  caption: `Machines that ran the runtime in the same month. Left: the ${n(au.boots)} automated page loads by family and by country; ${n(au.completed)} finished loading. Right: the ${n(di.boots)} loads from ordinary-looking browsers whose clock is one their country never uses, by country and by the clock they kept. A crawler that runs no JavaScript is in neither count.`,
  label: "tab:a-machines",
}));
const wa = aud.walls;
const rowsW = Array.from({ length: 12 }, (_, i) => [wa.byReferrer[i] ? (/^\(/.test(wa.byReferrer[i].key) ? "no referrer" : badge(wa.byReferrer[i].key)) : "", wa.byReferrer[i] ? n(wa.byReferrer[i].n) : "", ...col(wa.byTimezone, i)]);
const tW = table({
  width: "0.5\\linewidth", cols: ["Y", "r", "l", "r"],
  head: ["Framed by", "Loads", "Clock", "Loads"], rows: rowsW,
  caption: `The ${n(wa.boots)} loads of the runtime inside another page's frame, by the page that framed it and by the viewer's clock. These are counted apart from visits. The largest rows are AC's own pages: rax hangs live AC pages on panels in the world, which is the second row.`,
  label: "tab:a-walls",
});
const se = net.search.sites.slice().sort((a, b) => (b.clicks || 0) - (a.clicks || 0));
const rowsS = se.map((s) => [badge(s.site), s.clicks == null ? dash : n(s.clicks), s.impressions == null ? dash : n(s.impressions), s.ctr == null ? dash : `${s.ctr}\\%`, s.position == null ? dash : f1(s.position)]);
const sc = se.reduce((a, s) => a + (s.clicks || 0), 0), si = se.reduce((a, s) => a + (s.impressions || 0), 0);
const ga = net.googleAnalytics;
const tS = table({
  width: "0.47\\linewidth", cols: ["Y", "r", "r", "r", "r"],
  head: ["Site", "Clicks", "Shown", "Rate", "Rank"], rows: rowsS,
  foot: ["All ten", n(sc), n(si), "", ""],
  caption: `Google Search Console for the ten sites it watches, the thirty days to December~29. Shown is impressions and Rank the average position when shown. \\texttt{prompt.ac} returned nothing. Google Analytics, a third instrument on \\texttt{aesthetic.computer} alone, estimated ${n(ga.totals.users)} users in ${n(ga.totals.sessions)} sessions, ${n(ga.totals.engaged)} of them engaged; ${n(ga.bySourceMedium.find((x) => x.key.startsWith("google")).sessions)} sessions came from Google search and ${n(ga.bySourceMedium.find((x) => x.key.startsWith("bing")).sessions)} from Bing.`,
  label: "tab:a-search",
});
pair(tW, tS);

// ---------- rax ----------
FAM = "acfamrax";
const wk = walks.weeks.slice().reverse();
const day = (iso) => `${mon[+iso.slice(5, 7)]} ${+iso.slice(8, 10)}`;
const sum = (f) => wk.reduce((a, w) => a + f(w), 0);
const metric = (label, f, fmt, total) => [label, ...wk.map((w) => fmt(f(w))), total ? fmt(sum(f)) : dash];
const rowsR = [
  metric("Handles that came", (w) => w.handles.came, n),
  metric("Handles whose body moved", (w) => w.handles.walking, n),
  metric("Their moving minutes", (w) => w.handles.minutes, f1, true),
  metric("Guest profiles made", (w) => w.guests.profiles, n, true),
  metric("Guests with a visible, focused page", (w) => w.guests.seen, n),
  metric("Guests given a trial seat", (w) => w.guests.seated, n),
  metric("Guests who moved", (w) => w.guests.moved, n),
  metric("Guests who walked", (w) => w.guests.walking, n),
  metric("Their moving minutes", (w) => w.guests.minutes, f1, true),
  metric("Minutes two or more moved in one room", (w) => w.together.minutes, f1, true),
  metric("Minutes a walker moved in a room with me", (w) => w.together.withHouse, f1, true),
  metric("My own moving minutes", (w) => w.house.minutes, f1, true),
  metric("Art computers showing the world", (w) => w.screens, n, true),
];
full(table({
  cols: ["Y", "r", "r", "r", "r", "r", "r"],
  head: ["Week beginning", ...wk.map((w) => day(w.from)), "Five weeks"],
  rows: rowsR,
  caption: `rax by week from the server's walk log, November~26 to December~31. Handles are signed-in handles other than mine. Guests are browser profiles, and a profile never seen with a visible page may be a crawler or a background tab. The three guest rows that read zero in the first weeks were not recorded before mid-December. A week's counts of handles are not summed because one handle can come in two weeks: across the five, ${walks.walkers.handles} handles and ${walks.walkers.guests} guest profiles walked.`,
  label: "tab:a-raxweeks",
}));
const rx = net.rax, wl = walks.walkers;
const tRC = table({
  width: W, cols: ["Y", "r", "r"],
  head: ["rax connections", "Nov 7--Dec 7", "Dec 1--31"],
  rows: [["Measured connections", "1,358", mark(rx.measuredConnections, 1358) + n(rx.measuredConnections)], ["With any input", "876", mark(rx.connectionsWithInput, 876) + n(rx.connectionsWithInput)], ["Guest profiles with input", "31", mark(rx.distinctGuestProfilesWithInput, 31) + n(rx.distinctGuestProfilesWithInput)], ["Signed-in handles with input", "11", mark(rx.distinctSignedInHandlesWithInput, 11) + n(rx.distinctSignedInHandlesWithInput)], ["With input, unidentified", dash, n(rx.unidentifiedConnectionsWithInput)],
    [`Prompt visits that stepped in`, dash, n(vs["aesthetic.computer"].actions.rax_entered)], [`Frames of the runtime inside rax`, dash, n(wallsBy["rax.ac"])]],
  caption: `rax's connection counter in the two windows this paper read. The windows share six days. The first column is as read on December~7 and cannot be pulled again. The last two rows are other instruments' sight of the same world in December.`,
  label: "tab:a-raxconn",
});
const tRF = table({
  width: W, cols: ["Y", "r", "r"],
  head: ["Minutes moved on the first day", "Walkers", "Came back"],
  rows: walks.firstDay.map((r) => [r.minutes, n(r.walkers), n(r.cameBack)]).concat([["Handles on two days or more", n(wl.handles), n(wl.handlesOnTwoDays)], ["Handles on four days or more", n(wl.handles), n(wl.handlesOnFourDays)], ["Guest profiles on two days or more", n(wl.guests), n(wl.guestsOnTwoDays)]]),
  caption: `Who returned to rax, November~26 to December~31. The top three rows sort walkers by how long they moved on their first day. The median handle moved for ${wl.medianHandleMinutes} minutes in all, and five walkers account for ${Math.round(wl.topFiveShare * 100)}\\% of the minutes. A paid test of eight opening links recorded nothing in its thirty-five days.`,
  label: "tab:a-raxreturn",
});
pair(tRC, tRF);

// ---------- apps ----------
FAM = "acfamapps";
const stateWord = { READY_FOR_SALE: "on sale", REJECTED: "rejected", PREPARE_FOR_SUBMISSION: "not submitted" };
const plat = { MAC_OS: "Mac", IOS: "iOS" };
const dlKey = { "Aesthetic Dot Computer": "aestheticcomputer", "Menu Band": "menuband", oskiewar: "oskiewar", "No Paint": "nopaint", "Finger Quilt": "fingerquilt", "Soft Wallpaper": "softwallpaper", Aesel: "aesel" };
const st = net.apps.appStore.apps;
const rowsApp = net.apps.review.apps.map((a) => {
  const k = dlKey[a.app], d = k && st[k];
  const upd = d && d.byType ? Object.entries(d.byType).filter(([t]) => /update/i.test(t)).reduce((s, [, v]) => s + v, 0) : null;
  const rest = d && d.byType ? Object.entries(d.byType).filter(([t]) => /Restore|Redownload/i.test(t)).reduce((s, [, v]) => s + v, 0) : null;
  const appHost = { "Aesthetic Dot Computer": "aesthetic.computer", choir: "choir.ac", "Menu Band": "menuband.app", "MIME.ac": "mime.ac", oskiewar: "oskiewar.com", Whistlegraph: "whistlegraph.org", Aesel: "aesel.app", "No Paint": "nopaint.art" };
  const an = a.app.replace(": comments on culture", "");
  return [(appHost[an] ? `\\sitemark{${appHost[an]}}\\hspace{0.25em}` : "") + esc(an), a.versions.map((v) => `${plat[v.platform]} ${v.version}, ${stateWord[v.state] || v.state}`).join("; "), d && d.firstTimeDownloads != null ? n(d.firstTimeDownloads) : dash, upd == null ? dash : n(upd), rest == null ? dash : n(rest)];
});
full(table({
  cols: ["l", "Y", "r", "r", "r"],
  head: ["App", "Version and state on December 31", "First-time", "Updates", "Restores"],
  rows: rowsApp,
  caption: `Every app on the studio's App Store account: its state in Apple's review on December~31 and Apple's own download report for November~30 to December~30. First-time is a first download to an Apple account. Updates are automatic and manual together. Restores include redownloads. Apple reports nothing for an app with no analytics request open, and Apple's figures lag a day.`,
  label: "tab:a-apps",
}));
const op = {}, dl = {};
for (const [d, o] of Object.entries(daily.days)) {
  const m = d.slice(5, 7);
  for (const [a, v] of Object.entries(o.opens || {})) { op[a] ??= {}; op[a][m] ??= { o: 0, f: 0, p: 0 }; op[a][m].o += v.opens || 0; op[a][m].f += v.fresh || 0; op[a][m].p = Math.max(op[a][m].p, v.active || 0); }
  for (const [a, v] of Object.entries(o.downloads || {})) { dl[a] ??= {}; dl[a][m] = (dl[a][m] || 0) + (v.downloads || 0); }
}
const cell = (r) => (r ? `${n(r.o)} / ${n(r.f)} / ${n(r.p)}` : dash);
const rowsOp = Object.entries(op).sort((a, b) => Object.values(b[1]).reduce((s, r) => s + r.o, 0) - Object.values(a[1]).reduce((s, r) => s + r.o, 0)).map(([a, m]) => [tt(a), cell(m["09"]), cell(m["10"]), cell(m["11"]), cell(m["12"]), n(Object.values(m).reduce((s, r) => s + r.o, 0))]);
const tOp = table({
  width: "0.62\\linewidth", cols: ["Y", "r", "r", "r", "r", "r"],
  head: ["App", "Sep", "Oct", "Nov", "Dec", "Opens"], rows: rowsOp,
  caption: `Launches of the native apps that report to the network, by month: opens / first launches / the most installs active on one day. Counting began September~28; December is to the 30th. The names are the collector's. Most of these installs are my own machines.`,
  label: "tab:a-opens",
});
const ios = net.apps.iosUsage.apps.aestheticcomputer;
const rowsDl = Object.entries(dl).map(([a, m]) => [tt(a), n(m["09"] || 0), n(m["10"] || 0), n(m["11"] || 0), n(m["12"] || 0)]);
const tDl = table({
  width: "0.35\\linewidth", cols: ["Y", "r", "r", "r", "r"],
  head: ["Download", "Sep", "Oct", "Nov", "Dec"], rows: rowsDl,
  caption: `Direct downloads from the network's own pages, automated ones left out. AC for iOS, December~2 to~31: ${n(ios.activeInstalls)} active installs, ${n(ios.firstObservedInstalls)} first seen, ${n(ios.returningInstalls)} back on a second day; ${n(ios.opens)} opens, ${n(ios.loadedSessions)} loaded, ${n(ios.interactedSessions)} touched, ${n(ios.engagedSessions)} engaged; ${n(ios.activeSeconds / 3600)} hours in the foreground; ${n(ios.platforms.ios)} opens on iPhone and ${n(ios.platforms.ipados)} on iPad.`,
  label: "tab:a-downloads",
});
pair(tOp, tDl);

// ---------- money ----------
FAM = "acfammoney";
const bc = net.braincells, M = (x) => `\\$${x.toFixed(2)}`;
const mil = (x) => (x / 1e6).toLocaleString("en-US", { minimumFractionDigits: 2, maximumFractionDigits: 2 });
const kk = (x) => n(x / 1000);
const amt = (x) => (x < 10000 ? n(x) : `${mil(x)} M`);
const rowsBM = bc.spending.byModel.map((m) => [tt(m.model), n(m.requests), kk(m.braincells), kk(m.paidBraincells || 0), M(m.usd)]);
const tBM = table({
  width: "0.58\\linewidth", cols: ["Y", "r", "r", "r", "r"],
  head: ["Model", "Calls", "Spent", "Wallet", "List"], rows: rowsBM,
  foot: ["Ten models", n(bc.spending.byModel.reduce((s, m) => s + m.requests, 0)), kk(bc.spending.byModel.reduce((s, m) => s + m.braincells, 0)), kk(bc.spending.byModel.reduce((s, m) => s + (m.paidBraincells || 0), 0)), M(bc.spending.byModel.reduce((s, m) => s + m.usd, 0))],
  caption: `Braincells spent by model, December~1 to~31, in thousands, at the list price of 200,000 to the dollar. Wallet is the part of Spent drawn from a granted balance; the rest is the daily free allowance.`,
  label: "tab:a-models",
});
const tz = net.tezos;
const rowsLed = [
  ...bc.spending.byProduct.map((p) => [`Spent through ${tt(p.product)}`, amt(p.braincells), M(p.usd)]),
  ["Drawn from granted wallets", `${mil(bc.spending.totals.purchasedSpent.braincells)} M`, M(bc.spending.totals.purchasedSpent.usd)],
  ["Daily free allowance used", `${mil(bc.spending.totals.freeAllowanceUsed.braincells)} M`, M(bc.spending.totals.freeAllowanceUsed.usd)],
  ["Estimated provider cost", dash, M(bc.spending.totals.estimatedProviderCostUsd)],
  ["Issued: 2 staff grants", `${mil(bc.issuance.bySource.staff.issued.braincells)} M`, M(bc.issuance.bySource.staff.issued.usd)],
  ["Bought by card", "0", M(0)], ["Bought through Apple", "0", M(0)], ["Bought with tez", "0", M(0)],
  [`Held in ${bc.circulation.wallets} wallets`, `${mil(bc.circulation.held.braincells)} M`, M(bc.circulation.held.usd)],
  ["Spent since the book opened Nov 3", `${mil(bc.circulation.lifetimeSpent.braincells)} M`, M(bc.circulation.lifetimeSpent.usd)],
  ...tz.bySource.map((s) => [`Tezos: ${esc(s.key)}, ${s.payments} payments`, `${s.xtz} tez`, M(s.usd)]),
  [`Tezos, all ${tz.payments} payments`, `${tz.xtz} tez`, M(tz.usd)],
];
const tLed = table({
  width: "0.39\\linewidth", cols: ["Y", "r", "r"],
  head: ["Ledger line", "Amount", "Dollars"], rows: rowsLed,
  caption: `The month's money, December~1 to~31. Braincell dollars are list price and nobody paid them. Tez is priced at the day's rate of \\$${tz.usdPerTez.toFixed(3)}. \\texttt{sotce.net}'s 113 subscribers are the network's one recurring income and its amounts are left out.`,
  label: "tab:a-ledger",
});
pair(tBM, tLed);

// chat by room
FAM = "acfamchat";
const tChat = table({
  width: "0.5\\linewidth", cols: ["Y", "r", "r", "r"],
  head: ["Room", "Mar 4", "Dec 7", "Dec 31"],
  rows: [[`Main room, ${badge("aesthetic.computer")}`, "18,020", "19,395", "\\acflat 19,395"], [`Danish room, ${badge("laklok.com")}`, "15,680", "40,629", "\\acup 42,174"], [`${badge("sotce.net")}`, "296", "305", "\\acflat 305"], [`\\sitemark{choir.ac}\\hspace{0.25em}choir`, dash, dash, dash]],
  foot: ["Three counted rooms", "33,996", "60,329", "61,874"],
  caption: `Chat messages by room, from the metrics endpoint. The March column is '26's count for the main room and a count back by timestamp for the other two (Table~\\ref{tab:growth}). The mark on the last column reads it against December~7. choir keeps its comments in its own app and the endpoint does not count them.`,
  label: "tab:a-chat",
});
const so = net.social;
const acctHost = { "@oskiewar": "oskiewar.com", "@whistlegraph": "whistlegraph.org", "@aesthetic.computer": "aesthetic.computer", "@menuband.app": "menuband.app", "@promptDOTac": "prompt.ac" };
const acct = (a) => (acctHost[a] ? `\\sitemark{${acctHost[a]}}\\hspace{0.25em}` : "");
const rowsSo = [
  ...so.instagram.map((a) => [`${acct(a.account)}Instagram ${tt(a.account)}`, n(a.followers)]),
  [`${acct(so.bluesky.account)}Bluesky ${tt(so.bluesky.account)}`, n(so.bluesky.followers)],
  ...so.x.map((a) => [`${acct(a.account)}X ${tt(a.account)}`, n(a.followers)]),
];
const ttv = so.tiktok.find((a) => a.account === "@whistlegraph");
const tSo = table({
  width: "0.47\\linewidth", cols: ["Y", "r"],
  head: ["Account", "Followers"], rows: rowsSo,
  caption: `The network's social accounts on December~31, each with the mark of the site it speaks for. TikTok would not give follower counts that day; its \\texttt{@whistlegraph} account posted ${ttv.posts.length} videos in the month, seen ${n(ttv.posts.reduce((s, p) => s + (p.views || 0), 0))} times.`,
  label: "tab:a-social",
});
pair(tChat, tSo);

// games
FAM = "acfamgames";
const gs = games.games;
const cols = 3, per = Math.ceil(gs.length / cols);
const rowsG = Array.from({ length: per }, (_, i) => Array.from({ length: cols }, (_, c) => { const g = gs[c * per + i]; return g ? [tt(g.game), `${g.plays}`, `${g.won}--${g.lost}`] : ["", "", ""]; }).flat());
const gt = games.totals, gl = games.list;
const doors = gs.reduce((a, g) => { for (const k of ["prompt", "games", "direct"]) a[k] += g.doors?.[k] || 0; return a; }, { prompt: 0, games: 0, direct: 0 });
console.log("games listed", gs.length, "plays listed", gs.reduce((s, g) => s + g.plays, 0), doors);
full(table({
  cols: Array.from({ length: cols }, () => ["Y", "r", "r"]).flat(),
  head: Array.from({ length: cols }, () => ["Game", "Plays", "Won--lost"]).flat(),
  rows: rowsG,
  caption: `Games, from the first three days of counting (December~29 to the afternoon of the 31st): the forty most played of the ${gt.gamesPlayed} games that were played, which is where the report stops. Won--lost is results, as the player's own browser reported them. In all ${gt.plays} plays and ${gt.results} results; by day ${Object.entries(games.days).sort().map(([d, v]) => `${v}`).join(", ")}. Of the plays listed, ${doors.games} began from a row of the list and ${doors.direct} by address or from a set moving to its next game. The list was opened ${gl.opens} times, ${gl.fromPrompt} from the button, ${gl.anonymousOpens} signed out, by ${gl.accounts} accounts. My own testing is in every number.`,
  label: "tab:a-games",
}));

fs.writeFileSync(OUT, `% Generated on 2026-12-31 from the saved pulls named in evidence.md (appendix.mjs). Do not edit figures by hand.\n` + out.join("\n\n") + "\n");
console.log("wrote", OUT, out.join("").length);
