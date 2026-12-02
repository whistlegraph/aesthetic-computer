export function boot({ params, jump }) {
  jump("prompt~" + ["plaza", ...params].join(" ") + "~!autorun");
}
