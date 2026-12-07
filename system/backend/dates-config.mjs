// dates config, 2026.12.07
// When @jeffrey can meet, and the kinds of meeting. aesthetic.computer/dates
// reads this; change it here and deploy.
//
// Times are wall-clock times in `tz`. A day is a list of [start, end] windows,
// so a lunch break is two windows. An override replaces the weekly hours for
// one date: [] closes that date, a list opens it. Busy time on the `busy`
// calendars always removes slots, so a one-off block can also be an event on
// either calendar. Google free/busy counts only events shown as "Busy": an
// all-day event (shown as "Free" unless changed) or a declined invite does not
// block anything, so close a whole day here or mark its event "Busy".

export default {
  host: "@jeffrey",
  tz: "America/Los_Angeles",

  // Calendars whose busy time removes slots: "primary" is
  // mail@aesthetic.computer's own, a name resolves through its calendar list,
  // and an id (anything with an @) is used as is.
  busy: ["primary", "AesthetiCal"],
  // The calendar that gets the booked event, with the guest and a Meet link.
  book: "primary",

  weekly: {
    tue: [["10:00", "17:00"]],
    wed: [["10:00", "17:00"]],
  },

  overrides: {
    // "2026-12-23": [],                    // closed
    // "2026-12-10": [["13:00", "15:00"]],  // open on a Thursday
  },

  notice: 4 * 60, // minutes: the soonest a slot can start from now
  horizon: 60, // days ahead that can be booked

  // The address of each type is its key: aesthetic.computer/dates~hi.
  // `step` is how far apart start times are; `before`/`after` are minutes of
  // buffer that must also be free.
  types: {
    hi: { title: "hi @jeffrey", minutes: 30, step: 30 },
    help: { title: "1 hour of remote help w/ @jeffrey", minutes: 60, step: 30 },
  },
};
