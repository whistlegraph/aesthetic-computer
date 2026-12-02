export function boot({ params, jump }) {
  jump("prompt~" + ["origin", ...params].join(" ") + "~!autorun");
}
