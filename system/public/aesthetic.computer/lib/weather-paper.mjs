// Paper colors for AC surfaces under the Rax sky in ZIP 90026.
const weatherPapers = {
  clear: { day: [249, 237, 197], night: [13, 17, 32], accent: [255, 164, 162] },
  clouds: { day: [213, 220, 226], night: [23, 25, 39], accent: [204, 187, 242] },
  rain: { day: [192, 216, 219], night: [10, 25, 33], accent: [131, 217, 213] },
  snow: { day: [231, 240, 249], night: [25, 36, 55], accent: [191, 224, 255] },
};

export function weatherPaper(weather, now = Date.now()) {
  const w = weather && now - weather.at < 3_600_000 ? weather : null;
  if (w?.snow > 0) return weatherPapers.snow;
  if (w?.rain > 0) return weatherPapers.rain;
  if (w?.cloud >= 0.6) return weatherPapers.clouds;
  return weatherPapers.clear;
}
