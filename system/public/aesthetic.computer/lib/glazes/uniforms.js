// 🌚 Glaze (Shader Uniforms) 2022.04.11.04.52
// Already available: iTexture, iTexturePost, iTime, iMouse, iResolution

// ⚠️ This file is for exposing remote customization of uniforms to pieces.
//    These values are set every frame, currently just for the `frag` stage of
//    the pipeline.

const uniforms = {}

uniforms.digitpain0 = {
  // "1i:testInteger": 0,
};

// Used for the `prompt` piece.
// TODO: - [] When 1f:radialBlurAmount is set to 0 there is an xy offset.
//       (Reproduce by visiting `line` then going back to prompt with `)
uniforms.prompt = {
  "1i:fogIterations": 48,        // Raymarch steps (more = deeper, better sampled)
  "1i:shadowIterations": 10,     // Shadow steps (more = smoother, deeper shadows)
  "1i:freezeGrain": 0,           // 1 holds the sampling dither still: a fixed speckle on the glass
  "1f:focalLength": 1,
  "1f:screenScale": 1,
  "1f:shadowRange": 1,
  "1f:cameraDistance": 2.236,
  "1f:volumeRadius": 0.0085,     // z half-thickness of the volume (depth of the glow)
  "1f:inputRadius": 0.0085,      // z range where the image contributes (kept == volumeRadius)
  "1f:innerDensity": 32,         // Increased for more vibrant colors
  "1f:outerDensity": 10.1,
  "1f:anisotropy": -0.123,
  "1f:lightPower": 16,           // Doubled for more glow
  "1f:radialBlurAmount": 0.9, // from 0-1 (or more or less if insane)
  "3f:lightColor": [1, 1, 1], // r, g, b
  "3f:lightDirection": [0, -1, -0.05], // x, y, z — overhead; the shader sways it evenly to either side and tips it with the breath
  "4f:hud": [0, 0, 0, 0], // the fps HUD's box in the image, as uv (x, y, w, h); set live
  "4f:glow": [0, 0, 0, 0], // a glow on the glass, as uv (x, y, radius, hue); hue ≥ 1 rings it; set live
  "3f:bgColor": [0.035, 0.05, 0.11], // r, g, b — a blue night
  //"3f:bgColor": [0.084, 0.0533, 0.078], // r, g, b — the old plum
  //"3f:bgColor": [0.1, 0.1, 0.1], // r, g, b,
};

export default uniforms;