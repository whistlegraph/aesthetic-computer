-- 💬 The stream's comments for the camera (src/shared/LiveChat.luau), with no Roblox objects:
-- `luau tests/livechat.luau`. → how many checks passed (tests/logic.luau adds them to its own).
local LiveChat = require("../src/shared/LiveChat")
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end
local NOW = 1798850000

-- The item, as the desk writes it (../../chat.mjs).
local got = LiveChat.read("k3f9a1 1798849990 tiktok nice kickflip\nb2 1798849995 tiktok do a 360", NOW)
check(#got == 2 and got[1].id == "k3f9a1" and got[1].at == 1798849990 and got[1].service == "tiktok" and got[1].text == "nice kickflip", "a line is read")
check(got[2].id == "b2" and got[2].text == "do a 360", "and the next, in order")
check(#LiveChat.read("a 1798849939 tiktok old", NOW) == 0 and #LiveChat.read("a 1798849940 tiktok kept", NOW) == 1, "a line is kept 60 seconds")
check(#LiveChat.read("a 1798850061 tiktok ahead", NOW) == 0, "nor one from a clock far ahead")
for _, bad in {
	"", "hello", "a 1798849990 tiktok", "a 1798849990 web hi", "a-b 1798849990 tiktok hi", "a x tiktok hi",
	"a 1798849990 tiktok hi | there", "a 1798849990 tiktok ## hi", "a 1798849990 tiktok hi\tthere",
	"abcdefghijklm 1798849990 tiktok hi", "a 1798849990 tiktok " .. string.rep("e", 141), "a 1798849990 tiktok \255\255",
} do check(#LiveChat.read(bad, NOW) == 0, "not a line: " .. bad) end
check(#LiveChat.read("a 1798849990 tiktok " .. string.rep("é", 140), NOW) == 1, "140 letters, whatever their bytes")
check(#LiveChat.read(42, NOW) == 0 and #LiveChat.read(nil, NOW) == 0 and #LiveChat.read("a 1798849990 tiktok hi", nil) == 0, "only a string is an item")
check(#LiveChat.read(string.rep("a 1798849990 tiktok hi\n", 40), NOW) == 16, "no more than sixteen lines are read")
check(#LiveChat.read(string.rep("x", 4001), NOW) == 0, "nor an item too long to be the desk's")
check(#LiveChat.read("bad line\na 1798849990 tiktok good", NOW) == 1, "a bad line does not take the good with it")

-- Met once.
local new = LiveChat.seen(3)
check(new("a") and not new("a") and new("b") and new("c") and not new("a"), "an id is new once")
check(new("d") and new("a") and not new("d"), "and forgotten only when three newer have come")
check(LiveChat.due({ at = NOW - 20 }, NOW) and not LiveChat.due({ at = NOW - 21 }, NOW), "an old backlog is not replayed")

-- What can be drawn.
check(LiveChat.plain("  nice   kickflip  ") == "nice kickflip", "single spaces, none at the ends")
check(LiveChat.plain("caf\u{e9} \u{1F6F9} go") == "caf go", "a letter the face has not is a space")
check(LiveChat.plain("\u{1F6F9}\u{1F6F9}") == nil and LiveChat.plain("?!...") == nil and LiveChat.plain("") == nil, "nothing of a word left is nothing")
check(LiveChat.plain(42) == nil and LiveChat.plain("\255\255") == nil, "only words")
check(#LiveChat.plain(string.rep("ab ", 100)) <= LiveChat.LONGEST and LiveChat.plain(string.rep("ab ", 100)):sub(-1) ~= " ", "cut to the longest, with no space left at its end")

-- Checked together.
local three = { { text = "one" }, { text = "two words" }, { text = "three" } }
check(LiveChat.join(three) == "one | two words | three", "lines are joined for one asking")
local back = LiveChat.split("one | two words | three", 3)
check(back and back[1] == "one" and back[2] == "two words" and back[3] == "three", "and taken apart after")
back = LiveChat.split("one | ### words | three", 3)
check(back and back[1] == "one" and back[2] == false and back[3] == "three", "a line the filter wrote over is not shown, the others are")
check(LiveChat.split("one | two words", 3) == nil and LiveChat.split("one ## two ## three", 3) == nil, "lines that do not come back as given are none of them shown")
check(LiveChat.split(nil, 1) == nil and LiveChat.split("#####", 1)[1] == false and LiveChat.split("hi", 1)[1] == "hi", "one line alone")
back = LiveChat.split(" | hi", 2)
check(back and back[1] == false and back[2] == "hi", "a line that came back empty is not shown")

-- Rows. (Every letter five dots wide here, and a space five.)
local function wide(text) return #text * 5 end
local rows = LiveChat.rows("nice kickflip over the stones", 60, wide)
check(#rows == 2 and rows[1] == "nice" and rows[2] == "kickflip...", "broken at spaces; more than two rows end in dots")
rows = LiveChat.rows("nice one", 60, wide)
check(#rows == 1 and rows[1] == "nice one", "a short line is one row")
rows = LiveChat.rows("aaaaaaaaaaaaaaaaaaaa", 60, wide)
check(#rows == 2 and rows[1] == "aaaaaaaaaaaa" and rows[2] == "aaaaaaaa", "a word wider than a row is broken where it must be")
rows = LiveChat.rows(string.rep("a", 40), 60, wide)
check(#rows == 2 and rows[2] == "aaaaaaaaa..." and wide(rows[2]) <= 60, "and the dots fit the row")
for _, row in LiveChat.rows("the quick brown fox jumps over the lazy dog again and again", 60, wide) do check(wide(row) <= 60, "no row is wider than its room") end
check(#LiveChat.rows("", 60, wide) == 0, "no words, no rows")

-- The stack, from the camera's own clock.
local function said(id, text, at) return { id = id, service = "tiktok", text = text, at = at } end
local heard = { said("a", "first", 0), said("b", "second", 5), said("c", "third one is quite a lot longer", 10) }
local stack = LiveChat.stack(heard, 12, 100, 200, wide)
check(stack and #stack.lines == 3 and stack.key == "a;b;c;", "every line still in its time, oldest at the top")
check(stack.lines[1].y == 0 and stack.lines[2].y == 14 and stack.lines[3].y == 28 and stack.h == 28 + 2 * 9 + 2, "each its rows high, and never lower than its mark")
check(#stack.lines[3].rows == 2 and stack.lines[3].rows[2]:sub(-3) == "...", "a long line is two rows")
stack = LiveChat.stack(heard, 14, 100, 200, wide)
check(stack and stack.key == "b;c;", "a line goes after 14 seconds")
check(LiveChat.stack(heard, 24, 100, 200, wide) == nil and LiveChat.stack({}, 0, 100, 200, wide) == nil, "and then there is nothing to draw")
stack = LiveChat.stack(heard, 12, 100, 40, wide)
check(stack and stack.key == "b;c;" and stack.h <= 40, "with little room the oldest are left out")
check(LiveChat.stack(heard, 12, 100, 10, wide) == nil and LiveChat.stack(heard, 12, 30, 200, wide) == nil, "and with none, all")
local many = {}
for i = 1, 10 do table.insert(many, said("n" .. i, "hi", 1)) end
stack = LiveChat.stack(many, 2, 100, 1000, wide)
check(#stack.lines == LiveChat.LINES and stack.lines[1].id == "n5" and stack.lines[6].id == "n10", "six lines at most, the newest")
check(LiveChat.stack({ said("z", "soon", 50) }, 12, 100, 200, wide) == nil, "a line from a clock ahead is not drawn")
return checks
