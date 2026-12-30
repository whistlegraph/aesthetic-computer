// onebut-calls, 26.12.28
// The announcer: @jeffrey's voice, chanted onto notes (pop/bin/onebut-calls.mjs
// makes the takes and writes this file). Each set of games has one reel of
// calls; a call is its [start, end] in seconds on that reel. `sung` is each
// syllable of a call and when it starts, in seconds from the call's start; a
// syllable that opens a word carries the space before it.

export const reels = {
  "railrax": {
    "file": "aesthetic.computer/lib/onebut/calls-railrax.mp3?v=8579bab53e59",
    "length": 18.013,
    "calls": {
      "cans": [0.15,1.446],
      "zap": [1.516,2.891],
      "bloom": [2.961,4.221],
      "wheel": [4.291,5.573],
      "blast": [5.643,6.648],
      "yay": [6.718,7.554],
      "aww": [7.624,8.644],
      "tally": [8.714,9.707],
      "cans-how": [9.777,11.602],
      "zap-how": [11.672,13.168],
      "bloom-how": [13.238,14.865],
      "wheel-how": [14.935,16.455],
      "blast-how": [16.525,17.913]
    },
    "sung": {
      "cans": [["knock",0.017],[" the",0.449],[" cans",0.622]],
      "zap": [["zap",0.03],[" the",0.505],[" tar",0.635],["gets",0.894]],
      "bloom": [["wa",0.019],["ter",0.321],[" the",0.537],[" flow",0.883],["er",1.055]],
      "wheel": [["hit",0],[" the",0.303],[" stars",0.519]],
      "blast": [["pop",0.03],[" them",0.462],[" all",0.721]],
      "yay": [["yay",0.015]],
      "aww": [["aww",0.03]],
      "tally": [["how'd",0],[" you",0.335],[" do",0.551]],
      "cans-how": [["tap",0.03],[" as",0.654],[" they",0.966],[" pass",1.174]],
      "zap-how": [["not",0],[" the",0.483],[" hearts",0.691]],
      "bloom-how": [["hold",0],[" on",0.608],[" the",0.816],[" pot",1.024]],
      "wheel-how": [["tap",0.002],[" at",0.626],[" the",0.834],[" top",1.146]],
      "blast-how": [["tap",0.025],[" tap",0.441],[" tap",0.857]]
    }
  },
  "spell": {
    "file": "aesthetic.computer/lib/onebut/calls-spell.mp3?v=720edb50de21",
    "length": 17.785,
    "calls": {
      "gap": [0.15,1.184],
      "jumble": [1.254,2.334],
      "extra": [2.404,3.458],
      "spelt": [3.528,4.645],
      "drizzle": [4.715,6.021],
      "yay": [6.091,6.908],
      "aww": [6.978,7.997],
      "tally": [8.067,8.954],
      "gap-how": [9.024,10.842],
      "jumble-how": [10.912,12.727],
      "extra-how": [12.797,14.467],
      "spelt-how": [14.537,15.924],
      "drizzle-how": [15.994,17.685]
    },
    "sung": {
      "gap": [["fill",0],[" the",0.344],[" gap",0.517]],
      "jumble": [["spell",0.016],[" it",0.491],[" out",0.621]],
      "extra": [["one",0.029],[" too",0.374],[" ma",0.634],["ny",0.806]],
      "spelt": [["which",0.02],[" is",0.365],[" right",0.538]],
      "drizzle": [["catch",0.03],[" the",0.462],[" word",0.635]],
      "yay": [["yay",0]],
      "aww": [["aww",0.03]],
      "tally": [["how'd",0],[" you",0.338],[" do",0.554]],
      "gap-how": [["tap",0.026],[" the",0.546],[" mis",0.754],["sing",0.932],[" let",1.274],["ter",1.482]],
      "jumble-how": [["tap",0.011],[" them",0.583],[" in",0.843],[" or",1.155],["der",1.363]],
      "extra-how": [["pop",0.023],[" the",0.491],[" ex",0.647],["tra",0.813],[" let",1.167],["ter",1.375]],
      "spelt-how": [["tap",0.026],[" the",0.442],[" right",0.65],[" one",1.066]],
      "drizzle-how": [["tap",0.03],[" its",0.55],[" let",0.862],["ters",1.174]]
    }
  },
  "sea": {
    "file": "aesthetic.computer/lib/onebut/calls-sea.mp3?v=d41ecbb39371",
    "length": 19.616,
    "calls": {
      "pearl": [0.15,1.288],
      "float": [1.358,2.363],
      "squirt": [2.433,3.998],
      "catch": [4.068,5.517],
      "shy": [5.587,6.469],
      "yay": [6.539,7.417],
      "aww": [7.487,8.518],
      "tally": [8.588,9.466],
      "pearl-how": [9.536,10.977],
      "float-how": [11.047,12.834],
      "squirt-how": [12.904,15.999],
      "catch-how": [16.069,17.827],
      "shy-how": [17.897,19.516]
    },
    "sung": {
      "pearl": [["feed",0],[" the",0.428],[" clam",0.601]],
      "float": [["float",0],[" up",0.636]],
      "squirt": [["fill",0],[" and",0.557],[" squirt",0.816]],
      "catch": [["catch",0.03],[" the",0.462],[" stars",0.635]],
      "shy": [["sneak",0.006]],
      "yay": [["yay",0.008]],
      "aww": [["aww",0.03]],
      "tally": [["how'd",0],[" you",0.334],[" do",0.55]],
      "pearl-how": [["drop",0],[" the",0.607],[" pearl",0.815]],
      "float-how": [["hold",0],[" to",0.749],[" float",1.061]],
      "squirt-how": [["hold",0],["let",1.233],["go",1.649],[" on",2.273],[" the",2.481],["wave",2.585]],
      "catch-how": [["catch",0.03],[" the",0.55],[" star",0.914],["fish",1.174]],
      "shy-how": [["hold",0],[" to",0.711],[" sneak",0.919]]
    }
  },
  "spooky": {
    "file": "aesthetic.computer/lib/onebut/calls-spooky.mp3?v=83a0060b5db0",
    "length": 18.336,
    "calls": {
      "creak": [0.15,1.057],
      "knock": [1.127,2.219],
      "potion": [2.289,3.168],
      "web": [3.238,4.266],
      "duck": [4.336,4.975],
      "yay": [5.045,5.923],
      "aww": [5.993,7.024],
      "tally": [7.094,8.01],
      "creak-how": [8.08,10.332],
      "knock-how": [10.402,11.899],
      "potion-how": [11.969,14.138],
      "web-how": [14.208,15.904],
      "duck-how": [15.974,18.236]
    },
    "sung": {
      "creak": [["tip",0.03],["toe",0.332]],
      "knock": [["knock",0.004],[" it",0.349],[" back",0.522]],
      "potion": [["drop",0.004],[" it",0.393],[" in",0.523]],
      "web": [["let",0.03],[" it",0.375],[" down",0.721]],
      "duck": [["duck",0]],
      "yay": [["yay",0.008]],
      "aww": [["aww",0.03]],
      "tally": [["how'd",0],[" you",0.334],[" do",0.55]],
      "creak-how": [["hop",0],[" the",0.512],[" crea",0.824],["ky",1.136],[" boards",1.448]],
      "knock-how": [["e",0.014],["cho",0.339],[" the",0.638],[" owl",0.846]],
      "potion-how": [["drop",0.004],[" the",0.472],[" one",0.732],[" on",1.148],[" the",1.356],[" sign",1.564]],
      "web-how": [["land",0.018],[" soft",0.85],["ly",1.266]],
      "duck-how": [["hold",0],[" to",0.814],[" duck",1.126],[" the",1.542],[" light",1.906]]
    }
  },
  "meadow": {
    "file": "aesthetic.computer/lib/onebut/calls-meadow.mp3?v=9058d4f14a6e",
    "length": 23.872,
    "calls": {
      "ringer": [0.15,1.116],
      "brim": [1.186,2.32],
      "puff": [2.39,3.292],
      "dont": [3.362,4.412],
      "peek": [4.482,5.384],
      "leap": [5.454,6.325],
      "yay": [6.395,7.216],
      "aww": [7.286,8.317],
      "tally": [8.387,9.271],
      "hoop": [9.341,10.392],
      "ringer-how": [10.462,12.198],
      "brim-how": [12.268,13.843],
      "puff-how": [13.913,16.12],
      "dont-how": [16.19,17.912],
      "peek-how": [17.982,19.895],
      "leap-how": [19.965,21.765],
      "hoop-how": [21.835,23.772]
    },
    "sung": {
      "ringer": [["ring",0.03],[" the",0.375],[" bell",0.678]],
      "brim": [["pour",0],[" the",0.353],[" juice",0.483]],
      "puff": [["puff",0.03],[" it",0.375],[" up",0.635]],
      "dont": [["don't",0],[" press",0.682]],
      "peek": [["peek",0.001],["a",0.26],["boo",0.303]],
      "leap": [["hop",0],[" o",0.417],["ver",0.504]],
      "yay": [["yay",0.012]],
      "aww": [["aww",0.03]],
      "tally": [["how'd",0],[" you",0.333],[" do",0.549]],
      "hoop": [["shoot",0],[" the",0.419],[" hoop",0.592]],
      "ringer-how": [["ring",0.029],[" on",0.653],[" four",1.069]],
      "brim-how": [["hold",0],[" to",0.667],[" pour",0.979]],
      "puff-how": [["press",0.024],[" press",0.284],[" press",0.752]],
      "dont-how": [["do",0],[" not",0.346],[" press",0.97]],
      "peek-how": [["press",0.03],[" when",0.654],[" it",0.914],[" pops",1.07],[" up",1.486]],
      "leap-how": [["hop",0],[" the",0.456],[" toad",0.612],["stools",1.028]],
      "hoop-how": [["hold",0],[" to",0.673],[" wind",0.985],[" up",1.505]]
    }
  },
  "space": {
    "file": "aesthetic.computer/lib/onebut/calls-space.mp3?v=fa9e58fdbfd2",
    "length": 19.671,
    "calls": {
      "hover": [0.15,1.646],
      "count": [1.716,2.832],
      "dodge": [2.902,4.207],
      "comet": [4.277,5.66],
      "moonwalk": [5.73,6.705],
      "yay": [6.775,7.597],
      "aww": [7.667,8.698],
      "tally": [8.768,9.652],
      "hover-how": [9.722,11.256],
      "count-how": [11.326,14.159],
      "dodge-how": [14.229,16.215],
      "comet-how": [16.285,17.821],
      "moonwalk-how": [17.891,19.571]
    },
    "sung": {
      "hover": [["stay",0.009],[" in",0.614],[" the",0.787],[" beam",0.959]],
      "count": [["charge",0.03],[" them",0.548],[" up",0.721]],
      "dodge": [["dodge",0],[" the",0.495],[" rocks",0.667]],
      "comet": [["catch",0.03],[" a",0.462],[" comet",0.721]],
      "moonwalk": [["turn",0.03],[" a",0.591],["round",0.642]],
      "yay": [["yay",0.012]],
      "aww": [["aww",0.03]],
      "tally": [["how'd",0],[" you",0.333],[" do",0.549]],
      "hover-how": [["tap",0.03],[" to",0.55],[" ho",0.862],["ver",1.07]],
      "count-how": [["charge",0.005],[" them",0.629],[" all",0.837],["then",1.773],["stop",2.189]],
      "dodge-how": [["re",0],["mem",0.423],["ber",0.56],[" the",0.8],[" rocks",1.112]],
      "comet-how": [["press",0],[" and",0.592],[" hold",0.904]],
      "moonwalk-how": [["get",0],[" both",0.489],[" stars",0.905]]
    }
  },
  "tale": {
    "file": "aesthetic.computer/lib/onebut/calls-tale.mp3?v=0a66224a99c9",
    "length": 11.533,
    "calls": {
      "rise": [0.15,1.503],
      "heap": [1.573,3.373],
      "trot": [3.443,5.059],
      "brace": [5.129,6.855],
      "sunset": [6.925,8.867],
      "tally": [8.937,11.433]
    },
    "sung": {
      "rise": [["i'm",0.025],[" a",0.284],[" lit",0.37],["tle",0.457],[" don",0.716],["key",0.975]],
      "heap": [["with",0],[" a",0.216],[" moun",0.432],["tain",0.639],[" on",0.95],[" my",1.123],[" back",1.296]],
      "trot": [["i",0.006],[" car",0.352],["ry",0.455],[" it",0.654],[" all",0.913],[" mor",1.129],["ning",1.302]],
      "brace": [["i",0.03],[" car",0.376],["ry",0.479],[" it",0.635],[" past",0.808],[" noon",1.24]],
      "sunset": [["the",0],[" sun",0.228],[" goes",0.574],[" down",0.919],[" be",1.265],["hind",1.381],[" me",1.697]],
      "tally": [["it",0],[" was",0.309],[" my",0.569],[" sha",0.829],["dow",1.089],[" all",1.453],[" a",2.025],["long",2.098]]
    }
  }
};
