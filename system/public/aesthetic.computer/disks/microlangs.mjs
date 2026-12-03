export function boot({ net }) {
  net.web("/microlangs.html");
}

export function meta() {
  return { title: "Microlanguages", desc: "Syntax and playable examples for Aesthetic Computer." };
}
