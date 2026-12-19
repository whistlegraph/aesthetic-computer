// The paid camera has no desktop. Require a real NVIDIA WebGL renderer so
// Chrome cannot silently switch the full game to software rendering.
export const gpuFlags = ["--ozone-platform=headless","--use-angle=vulkan","--enable-features=Vulkan",
  "--use-vulkan=native","--disable-vulkan-surface"];

export async function checkRenderer(browser) {
  const page = await browser.newPage();
  try {
    const renderer = await page.evaluate(()=>{
      const gl = document.createElement("canvas").getContext("webgl2");
      const info = gl?.getExtension("WEBGL_debug_renderer_info");
      return info && gl.getParameter(info.UNMASKED_RENDERER_WEBGL);
    });
    if (!renderer || !renderer.includes("NVIDIA") || /SwiftShader|llvmpipe/i.test(renderer))
      throw Error("NVIDIA WebGL unavailable");
  } finally { await page.close(); }
}
