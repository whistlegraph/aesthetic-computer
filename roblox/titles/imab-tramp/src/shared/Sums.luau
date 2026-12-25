-- Where another title has a sum, this one has a syllable.
local strokes = require(script.Parent:WaitForChild("Baked")).strokes
return { make = function(n) return strokes[n].text end }
