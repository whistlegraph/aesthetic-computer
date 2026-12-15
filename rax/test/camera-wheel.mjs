// Five mouse-wheel detents span the equipped wrist's travel from the eye.
export async function scrollCamera(page, out = true) {
  for (let i = 0; i < 5; i++) await page.mouse.wheel(0, out ? 100 : -100);
}
