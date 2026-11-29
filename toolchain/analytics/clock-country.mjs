// clock-country — does a browser's clock agree with the country of its IP?
//
// A proxy botnet rents residential IPs all over the world but runs every
// browser on one host, so each load keeps that host's clock: on 11-29, 600
// anonymous "people" from Pakistan, Bangladesh, Argentina, India, Brazil and
// thirty more countries all had their clock on Asia/Shanghai. A person's
// clock is almost always one their country uses.
//
// The test compares standard offsets (the smaller of January's and July's),
// so daylight saving never decides it. A country missing from the table, or a
// timezone Intl cannot read, gives no verdict.

// Standard UTC offsets in hours, as [min, max] for countries that span zones.
const OFFSETS = {
  // Americas
  US: [-11, -4], CA: [-8, -3.5], MX: [-8, -5], BR: [-5, -2], AR: -3, CL: [-6, -3], CO: -5, PE: -5, EC: [-6, -5],
  VE: -4, BO: -4, PY: [-4, -3], UY: -3, PA: -5, CR: -6, GT: -6, HN: -6, SV: -6, NI: -6, DO: -4, CU: -5, PR: -4,
  JM: -5, TT: -4, HT: -5, GY: -4, SR: -3, BS: -5, BB: -4, BZ: -6, AW: -4, CW: -4, GL: [-4, 0],
  // Europe
  GB: 0, IE: 0, IS: 0, PT: [-1, 0], ES: [0, 1], FR: 1, DE: 1, NL: 1, BE: 1, LU: 1, CH: 1, AT: 1, IT: 1, DK: 1,
  NO: 1, SE: 1, PL: 1, CZ: 1, SK: 1, HU: 1, SI: 1, HR: 1, RS: 1, BA: 1, ME: 1, MK: 1, AL: 1, MT: 1, FI: 2, EE: 2,
  LV: 2, LT: 2, UA: 2, MD: 2, RO: 2, BG: 2, GR: 2, CY: 2, BY: 3, RU: [2, 12], TR: 3, GE: 4, AM: 4, AZ: 4,
  FO: 0, IM: 0, JE: 0, GG: 0, XK: 1, AD: 1, MC: 1, SM: 1, LI: 1, VA: 1, GI: 1,
  // Middle East and Asia
  IL: 2, PS: 2, LB: 2, JO: 3, SY: 3, IQ: 3, SA: 3, KW: 3, BH: 3, QA: 3, YE: 3, IR: 3.5, AE: 4, OM: 4, AF: 4.5,
  PK: 5, UZ: 5, TJ: 5, TM: 5, KZ: [5, 6], IN: 5.5, LK: 5.5, NP: 5.75, BD: 6, BT: 6, KG: 6, MM: 6.5, TH: 7, VN: 7,
  KH: 7, LA: 7, ID: [7, 9], MN: [7, 8], CN: 8, HK: 8, MO: 8, TW: 8, MY: 8, SG: 8, PH: 8, KR: 9, KP: 9, JP: 9,
  MV: 5, BN: 8, TL: 9,
  // Oceania
  AU: [8, 10.5], NZ: [12, 13.75], FJ: 12, PG: [10, 11], NC: 11,
  // Africa
  MA: [0, 1], SN: 0, ML: 0, CI: 0, GH: 0, BF: 0, GN: 0, TG: 0, SL: 0, LR: 0, GM: 0, TN: 1, DZ: 1, NG: 1, CM: 1,
  AO: 1, BJ: 1, NE: 1, TD: 1, CD: [1, 2], EG: 2, LY: 2, SD: 2, SS: 2, RW: 2, ZA: 2, ZW: 2, ZM: 2, MZ: 2, BW: 2,
  NA: 2, MW: 2, KE: 3, ET: 3, TZ: 3, UG: 3, SO: 3, ER: 3, DJ: 3, MG: 3, MU: 4,
  CG: 1, GA: 1, CF: 1, GQ: 1, BI: 2, LS: 2, SZ: 2, CV: -1, MR: 0, GW: 0, ST: 0, KM: 3, SC: 4, RE: 4,
};

const offsetAt = (timeZone, date) => {
  const name = new Intl.DateTimeFormat("en-US", { timeZone, timeZoneName: "longOffset" })
    .formatToParts(date).find(part => part.type === "timeZoneName")?.value || "";
  const match = name.match(/GMT(?:([+-])(\d{2}):(\d{2}))?/);
  if (!match) return null;
  return match[1] ? (match[1] === "-" ? -1 : 1) * (Number(match[2]) + Number(match[3]) / 60) : 0;
};

// The timezone's standard offset in the year of `at`, or null if unreadable.
export function standardOffset(timeZone, at = new Date()) {
  if (!timeZone) return null;
  try {
    const year = new Date(at).getUTCFullYear();
    const january = offsetAt(timeZone, new Date(Date.UTC(year, 0, 15)));
    const july = offsetAt(timeZone, new Date(Date.UTC(year, 6, 15)));
    return january === null || july === null ? null : Math.min(january, july);
  } catch {
    return null; // Intl throws on a timezone it does not know
  }
}

// true: the clock is one this country never uses. false: it is. null: no verdict.
export function clockMismatch({ timezone, country, at } = {}) {
  const range = OFFSETS[String(country || "").toUpperCase()];
  if (range === undefined) return null;
  const offset = standardOffset(timezone, at);
  if (offset === null) return null;
  const [min, max] = Array.isArray(range) ? range : [range, range];
  return offset < min - 0.01 || offset > max + 0.01;
}

// The rule the reports apply: an anonymous load whose clock its country never
// uses. Signed-in loads are never flagged; travellers and VPNs sign in.
export const disguisedBoot = ({ meta = {}, server = {}, createdAt } = {}) =>
  !meta.user && clockMismatch({ timezone: meta.timezone, country: server.country, at: createdAt }) === true;
