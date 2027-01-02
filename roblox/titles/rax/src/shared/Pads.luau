-- 🎮 Which pad is in the hand, and what it calls rax's buttons. Plain Luau: `luau tests/pads.luau`.
--
-- rax says every pad in A, B, X and Y, by where a button lies and not by what is printed on it: A is the low
-- one (rax/highlight.mjs:17, rax/controller.mjs BUTTON). Its decree gives a PlayStation pad's own names for them
-- (rax/INPUT.md:160-161) and draws none. Roblox does the same: ButtonA is the low button on every pad. So what a
-- button does never changes here, only the mark drawn for it.
--
-- Roblox tells a pad's family by the names it gives its buttons: UserInputService:GetStringForKeyCode answers
-- for the pad connected last, and its reference lists the answers of two families:
--
--   asked      a PlayStation pad    an Xbox pad
--   ButtonA    ButtonCross          ButtonA
--   ButtonL1   ButtonL1             ButtonLB
--
-- "If the connected controller is not supported, the method returns the default string conversion for the
-- requested key code": ButtonA and ButtonL1, which is neither row. That is `generic`, and is drawn as rax draws
-- every pad. Roblox has no answer of its own for a Nintendo pad, so there is no such family here.
--
-- The marks and names of a family are Baked.legend.pads, made by ../../legend.mjs.
local Pads = {}

Pads.FAMILIES = { "playstation", "xbox", "generic" }

-- `a` and `l1`: what GetStringForKeyCode answers for ButtonA and for ButtonL1.
function Pads.family(a, l1)
	if a == "ButtonCross" then return "playstation" end
	if a == "ButtonA" and l1 == "ButtonLB" then return "xbox" end
	return "generic"
end

-- The mark drawn for one of rax's buttons ("A", "RB") on a family's pad: a name in `L.marks`.
function Pads.mark(L, family, button)
	local pad = L.pads and L.pads[family]
	local own = pad and pad.marks[button]
	return "b:" .. (if own and L.marks["b:" .. own] then own else button)
end

-- What a family calls one of rax's buttons: "Cross" for A on a PlayStation pad. rax's own name where it has no other.
function Pads.name(L, family, button)
	local pad = L.pads and L.pads[family]
	return pad and pad.names[button] or button
end

-- The legend as one family's pad says it: `L` itself where the family is said as rax says it, and otherwise `L`
-- with that family's marks standing under rax's names, so a row that asks for A is drawn a cross. Each is made once.
local dressed = setmetatable({}, { __mode = "k" })
function Pads.dress(L, family)
	local pad = L.pads and L.pads[family]
	if not pad then return L end
	local byFamily = dressed[L]
	if not byFamily then
		byFamily = {}
		dressed[L] = byFamily
	end
	if not byFamily[family] then
		local marks = setmetatable({}, { __index = L.marks })
		for button in pad.marks do marks["b:" .. button] = L.marks[Pads.mark(L, family, button)] end
		byFamily[family] = setmetatable({ marks = marks }, { __index = L })
	end
	return byFamily[family]
end

return Pads
