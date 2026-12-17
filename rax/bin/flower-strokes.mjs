// Wand exports are single meshes. Each number below is a connected stroke
// (in order of first triangle), inclusive at both ends. Keep an allowlist so
// signatures, frames, floors and other figures don't become breakable parts.
// Left and right are as viewed in the original sculpture, looking toward -Z.
export const flowers = [
  { // 0 · Title Sign, on the stone only
    sign: "0-60,62-76",
  },
  { // 1 · First Freak
    stem: "0-9",
    left: "29-41,84-96,116-129", top: "97-106", right: "58-83,107-115",
    face: "10,42-57,130-131,185-186", jaw: "16,19-26",
    eyeL: "11-12,17", eyeR: "13-15,18", pupilL: "27", pupilR: "28",
  },
  { // 2 · Simple Screamer
    stem: "5-35",
    left: "64-75", top: "76-83", right: "84-91",
    face: "36,92-98", jaw: "37,42-46",
    eyeL: "38", eyeR: "39", pupilL: "40,47", pupilR: "41,48-49",
  },
  { // 3 · Tongue Warrior
    stem: "5-11",
    left: "29-36,45-52", top: "21-28", right: "14-20,53-61",
    face: "12-13,37-44,103-127", jaw: "64-66,69-72,102,128-132",
    eyeL: "62", eyeR: "63", pupilL: "67,73", pupilR: "68,74",
  },
  { // 4 · Dribbles
    stem: "11-116",
    left: "322,332-334", top: "319-320,323-326", right: "321,327-331",
    face: "117", jaw: "122,125-180",
    eyeL: "118,121", eyeR: "119-120", pupilL: "123", pupilR: "124",
  },
  { // 5 · Splayed Face
    stem: "6-17",
    left: "262-264,274,276", top: "261,272-273", right: "258-260,271,275",
    face: "18-26", jaw: "29",
    eyeL: "27", eyeR: "28", pupilL: "30-32", pupilR: "33",
  },
  { // 6 · Teal Star
    stem: "0-55",
    left: "301-309,456", top: "310-313,457", right: "314-325,458",
    face: "56-58,298-300", jaw: "66-70",
    eyeL: "59", eyeR: "60", pupilL: "61-64", pupilR: "65",
  },
  { // 7 · Connected Tongues. The red tongue curls under both heads.
    stem: "0-10,279-287",
    left: "230-232", top: "233-234", right: "235-242",
    face: "11-68,217-223", jaw: "227-229,251-278",
    eyeL: "70", eyeR: "69", pupilL: "71,73", pupilR: "72,74",
  },
  { // 8 · Fake Tree. Stroke 237 draws both sets of petals in one line.
    stem: "176-178,231",
    left: "235,237L", top: "233,236,238-242", right: "237R",
    face: "71,234", jaw: "74,77-86",
    eyeL: "72", eyeR: "73", pupilL: "76", pupilR: "75",
  },
  { // 9 · Blown
    stem: "112",
    left: "85-111", top: "132-141", right: "75-84,113-123",
    face: "57-60", jaw: "71,74",
    eyeL: "69", eyeR: "70", pupilL: "73", pupilR: "72",
  },
  { // 10 · Corner Life. The outline runs down the stem onto the floor.
    stem: "37",
    left: "28-29,31", top: "30,36", right: "32-35",
    face: "0-14", jaw: "17,20-21",
    eyeL: "15", eyeR: "16", pupilL: "18", pupilR: "19",
  },
  { // 11 · Rainbow Tipped Tongue
    stem: "258-274",
    left: "149-151", top: "141-142", right: "144-148",
    face: "30-33,36,139-140", jaw: "39-41,415-437",
    eyeL: "34,388-394", eyeR: "37,395-401", pupilL: "35,43-44", pupilR: "38,42",
  },
  { // 12 · Devout Sun Worshipper
    stem: "0-17",
    left: "19-21,29-32,207-233", top: "27-28,202-204,234-237", right: "22-26,205-206,238-246",
    face: "18", jaw: "33-35,38-39,50",
    eyeL: "36,40-43", eyeR: "37,44-47", pupilL: "48", pupilR: "49",
  },
  { // 13 · Growing Pains
    stem: "22-315",
    left: "331-334", top: "320-323", right: "324-327",
    face: "316,328-330", jaw: "319", eyeL: "317", eyeR: "318",
  },
  { // 14 · Plane Pals. The black figure is part of the outside frame.
    stem: "0-18,130-159",
    left: "19-48", top: "49-129", right: "166",
    face: "160-163", eyeL: "164", eyeR: "165",
  },
  { // 15 · Nose Growth. Both blooms are joined by the striped nose.
    stem: "0-111",
    left: "112,186-192,228-246,248-255,257", top: "333-410", right: "441-510",
    face: "411-413", jaw: "416,436-440",
    eyeL: "414", eyeR: "415", pupilL: "417-426", pupilR: "427-435",
  },
  { // 16 · Snack Back. The face is on the reverse of the sculpture.
    stem: "6-110",
    left: "656-669", top: "670-681", right: "682-691",
    face: "111", jaw: "136-138",
    eyeL: "122-133,139", eyeR: "112-121,140", pupilL: "135", pupilR: "134",
  },
];

// Titles and Wand filenames from the AC Freaky Flowers catalog. Check the
// exact bytes before applying stroke indices to a downloaded sculpture.
export const sources = [
  ["Title Sign", "ff0-2022.11.22.13.12.16-sculpture-2C2920-digitpain.glb",
    "2c0908f9004bf6ec390034d417517c58bf3ea6d9c3c4fad359baf568d2f0bddd"],
  ["First Freak", "ff1-2022.11.20.11.42.50-sculpture-BAF9EE-digitpain.glb",
    "9f864af1eb1e7fd365657df55bffba6bf0599db1c8986b6402dd52507e87a664"],
  ["Simple Screamer", "ff2-2022.11.20.11.45.22-sculpture-8C5065-digitpain.glb",
    "1ebbeed60f9c97d3860c94965ef97584aa379ba35eb015381dbae7ded5e6574f"],
  ["Tongue Warrior", "ff3-2022.11.20.11.52.27-sculpture-ED85B3-digitpain.glb",
    "30cf42f12dba1235d283af9702e61c6735de6ce25686c4bd306083a016e38517"],
  ["Dribbles", "ff4-2022.11.20.12.02.09-sculpture-9ABC3A-digitpain.glb",
    "764f7dda6a651e63ee1790d0ae36ae50c6ea37ed455050d3c3cbb472dcb55bd6"],
  ["Splayed Face", "ff5-2022.11.20.12.09.14-sculpture-733EF4-digitpain.glb",
    "6efd96a13d5fe5cc5c8ae082175737e968462e26e0f569673db95c6a34875336"],
  ["Teal Star", "ff6-2022.11.20.12.33.20-sculpture-8C4C94-digitpain.glb",
    "90c144a61cfa524bbc93355abacc552c10049e94d864c5e144fad4c712ad90dd"],
  ["Connected Tongues", "ff7-2022.11.20.12.43.56-sculpture-DFD9FF-digitpain.glb",
    "d5849561156c26fecb7a3b13328df8209d238a466ad0a1fd0597f2935622640a"],
  ["Fake Tree", "ff8-2022.11.20.12.50.55-sculpture-AEC147-digitpain.glb",
    "0e5177b5534ad956cd86ace9e2d5c945f08f77cc85c3650f679674f0d9192396"],
  ["Blown", "ff9-2022.11.20.12.59.23-sculpture-E272A3-digitpain.glb",
    "0bbd210588141cb0f37f19356c20230c5883b0daf3a6ce0462db336638748515"],
  ["Corner Life", "ff10-2022.11.20.13.04.28-sculpture-B67DC1-digitpain.glb",
    "9290a309f5a40b05ffbcdca7928cca6e18c1880e0240974a2aa45b23f1b69d72"],
  ["Rainbow Tipped Tongue", "ff11-2022.11.20.13.21.21-sculpture-D2C591-digitpain.glb",
    "a89a6f5d1abf348af3b66eab2914065e731c001680d6865a400c332f0fc41a09"],
  ["Devout Sun Worshipper", "ff12-2022.11.20.13.41.27-sculpture-D60060-digitpain.glb",
    "f83561df64ff0436988ae338a9bed2921c49f8d4932374b2aca4205930d21e60"],
  ["Growing Pains", "ff13-2022.11.20.13.49.40-sculpture-EB77FB-digitpain.glb",
    "04969721ad39b3ac7cb197f48f8dad24916a878ad588f4b89834d82e7fcf93cd"],
  ["Plane Pals", "ff14-2022.11.20.14.16.40-sculpture-F9FB4C-digitpain.glb",
    "0ba499550c42d6d11300f081ba919b598b840d661d1d729072eeef43f333f2fc"],
  ["Nose Growth", "ff15-2022.11.20.14.27.09-sculpture-9C8AB9-digitpain.glb",
    "19def2029947bac91c78fc4251f84a9ee5c461a9d34a97d9bc10add5a9e473df"],
  ["Snack Back", "ff16-2022.11.20.14.53.20-sculpture-DCD56A-digitpain.glb",
    "048d8465f465c1fd7a444e0b6a45f4e67cb538347f146a78a0d4380d5e046d56"],
];
