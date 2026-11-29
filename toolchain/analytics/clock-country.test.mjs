import { test } from "node:test";
import assert from "node:assert/strict";
import { standardOffset, clockMismatch, disguisedBoot } from "./clock-country.mjs";

const at = new Date("2026-11-29T12:00:00Z");

test("standardOffset reads the winter offset, so daylight saving never decides", () => {
  assert.equal(standardOffset("Asia/Shanghai", at), 8);
  assert.equal(standardOffset("America/Los_Angeles", new Date("2026-07-01T00:00:00Z")), -8);
  assert.equal(standardOffset("Europe/Copenhagen", at), 1);
  assert.equal(standardOffset("Asia/Kathmandu", at), 5.75);
  assert.equal(standardOffset("UTC", at), 0);
  assert.equal(standardOffset("Not/AZone", at), null);
  assert.equal(standardOffset(undefined, at), null);
});

test("clockMismatch flags a clock the IP's country never uses", () => {
  for (const country of ["PK", "BD", "AR", "IN", "BR", "ZA", "MX", "NG", "GB", "US", "VN"])
    assert.equal(clockMismatch({ timezone: "Asia/Shanghai", country, at }), true, country);
  assert.equal(clockMismatch({ timezone: "UTC", country: "DE", at }), true);
});

test("clockMismatch passes a clock the country uses, and gives no verdict without data", () => {
  assert.equal(clockMismatch({ timezone: "Asia/Shanghai", country: "CN", at }), false);
  assert.equal(clockMismatch({ timezone: "Asia/Singapore", country: "SG", at }), false);
  assert.equal(clockMismatch({ timezone: "Europe/Berlin", country: "DK", at }), false);
  assert.equal(clockMismatch({ timezone: "America/New_York", country: "US", at }), false);
  assert.equal(clockMismatch({ timezone: "Pacific/Honolulu", country: "US", at }), false);
  assert.equal(clockMismatch({ timezone: "America/St_Johns", country: "CA", at }), false);
  assert.equal(clockMismatch({ timezone: "Africa/Casablanca", country: "MA", at }), false);
  assert.equal(clockMismatch({ timezone: "Asia/Kolkata", country: "IN", at }), false);
  assert.equal(clockMismatch({ timezone: "Australia/Adelaide", country: "AU", at }), false);
  assert.equal(clockMismatch({ timezone: "Asia/Shanghai", country: "XX", at }), null);
  assert.equal(clockMismatch({ timezone: null, country: "PK", at }), null);
});

test("disguisedBoot flags only anonymous loads; signed-in travellers stay people", () => {
  const boot = user => ({ createdAt: at, server: { country: "PK" }, meta: { timezone: "Asia/Shanghai", user } });
  assert.equal(disguisedBoot(boot(null)), true);
  assert.equal(disguisedBoot(boot({ handle: "jeffrey" })), false);
  assert.equal(disguisedBoot({ createdAt: at, server: { country: "DK" }, meta: { timezone: "Europe/Copenhagen" } }), false);
});
