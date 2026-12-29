// onebut-calls, 26.12.28
// The announcer: @jeffrey's voice, chanted onto notes (pop/bin/onebut-calls.mjs
// makes the takes and writes this file). Each set of games has one reel of
// calls; a call is its [start, end] in seconds on that reel. `sung` is each
// syllable of a call and when it starts, in seconds from the call's start; a
// syllable that opens a word carries the space before it.

export const reels = {
  "meadow": {
    "file": "aesthetic.computer/lib/onebut/calls-meadow.mp3",
    "length": 9.215,
    "calls": {
      "ringer": [0.15,1.116],
      "brim": [1.186,2.32],
      "puff": [2.39,3.292],
      "dont": [3.362,4.412],
      "peek": [4.482,5.384],
      "leap": [5.454,6.325],
      "yay": [6.395,7.216],
      "aww": [7.286,8.317],
      "tally": [8.387,9.115]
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
      "tally": [["tal",0.03],["ly",0.419]]
    }
  },
  "sea": {
    "file": "aesthetic.computer/lib/onebut/calls-sea.mp3",
    "length": 9.393,
    "calls": {
      "pearl": [0.15,1.288],
      "float": [1.358,2.363],
      "squirt": [2.433,3.998],
      "catch": [4.068,5.517],
      "shy": [5.587,6.469],
      "yay": [6.539,7.417],
      "aww": [7.487,8.518],
      "tally": [8.588,9.293]
    },
    "sung": {
      "pearl": [["feed",0],[" the",0.428],[" clam",0.601]],
      "float": [["float",0],[" up",0.636]],
      "squirt": [["fill",0],[" and",0.557],[" squirt",0.816]],
      "catch": [["catch",0.03],[" the",0.462],[" stars",0.635]],
      "shy": [["sneak",0.006]],
      "yay": [["yay",0.008]],
      "aww": [["aww",0.03]],
      "tally": [["tal",0.03],["ly",0.419]]
    }
  },
  "space": {
    "file": "aesthetic.computer/lib/onebut/calls-space.mp3",
    "length": 9.617,
    "calls": {
      "hover": [0.15,1.646],
      "count": [1.716,2.832],
      "dodge": [2.902,4.207],
      "comet": [4.277,5.66],
      "moonwalk": [5.73,6.705],
      "yay": [6.775,7.597],
      "aww": [7.667,8.698],
      "tally": [8.768,9.517]
    },
    "sung": {
      "hover": [["stay",0.009],[" in",0.614],[" the",0.787],[" beam",0.959]],
      "count": [["charge",0.03],[" them",0.548],[" up",0.721]],
      "dodge": [["dodge",0],[" the",0.495],[" rocks",0.667]],
      "comet": [["catch",0.03],[" a",0.462],[" comet",0.721]],
      "moonwalk": [["turn",0.03],[" a",0.591],["round",0.642]],
      "yay": [["yay",0.012]],
      "aww": [["aww",0.03]],
      "tally": [["tal",0.03],["ly",0.419]]
    }
  },
  "spooky": {
    "file": "aesthetic.computer/lib/onebut/calls-spooky.mp3",
    "length": 7.988,
    "calls": {
      "creak": [0.15,1.057],
      "knock": [1.127,2.219],
      "potion": [2.289,3.168],
      "web": [3.238,4.266],
      "duck": [4.336,4.975],
      "yay": [5.045,5.923],
      "aww": [5.993,7.024],
      "tally": [7.094,7.888]
    },
    "sung": {
      "creak": [["tip",0.03],["toe",0.332]],
      "knock": [["knock",0.004],[" it",0.349],[" back",0.522]],
      "potion": [["drop",0.004],[" it",0.393],[" in",0.523]],
      "web": [["let",0.03],[" it",0.375],[" down",0.721]],
      "duck": [["duck",0]],
      "yay": [["yay",0.008]],
      "aww": [["aww",0.03]],
      "tally": [["tal",0.03],["ly",0.419]]
    }
  }
};
