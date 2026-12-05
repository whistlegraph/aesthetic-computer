// Reviewed feature names only: no messages, links, recipients or preference values.
export const LAKLOK_FEATURE_VERSION = 1;
// One interface. The vector client (`laklok-vector`) was retired on 2026-12-03
// and its rows are left out of every report.
export const LAKLOK_PIECES = ["laklok"];
// true = a control the room still has; false = retired, kept so past counts
// still read. A retired control is never reported as "not recorded".
export const LAKLOK_FEATURES = Object.freeze({
  laklok_message_send_requested: true,
  laklok_message_edit_requested: true,
  laklok_mail_open_requested: false, // envelope retired 2026-11-12
  laklok_theme_changed: false, // one tema since 2026-12-03
  laklok_mode_switch_requested: false, // went with the vector client, 2026-12-03
  laklok_history_older_requested: false, // vector only
  laklok_media_open_requested: false, // vector only
  // No recorded use in the week to 2026-12-05, so the controls went (@jeffrey).
  laklok_settings_opened: false, // the pane held only the two below
  laklok_filter_changed: false,
  laklok_language_changed: false,
  laklok_radio_play_requested: false,
  laklok_radio_pause_requested: false,
});
export const LAKLOK_ACTIONS = Object.freeze(Object.keys(LAKLOK_FEATURES));
// One per minute the piece is open in a visible tab: time spent, not a control.
export const LAKLOK_PRESENCE = "laklok_visible_minute";
export function laklokAction(api, name) {
  const action = `laklok_${name}`;
  if (LAKLOK_FEATURES[action]) api.send?.({ type: "account:action", content: { action } });
}
