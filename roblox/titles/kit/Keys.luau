-- Typing an answer, the way Menu Band picks an instrument: digits typed close together are
-- one number, every digit counts at once, and the number is said after a short breath.
local Keys = {}
Keys.__index = Keys
Keys.pause, Keys.breath = 0.8, 0.42

-- A digit after `gap` seconds: on the end of what is typed, or the start of a new number.
-- A slow typist is waited for while an answer still begins that way.
function Keys.join(typed, digit, gap, answers)
	local longer, longest, begun = typed .. digit, 0, false
	for _, n in answers do
		local whole = tostring(n)
		longest = math.max(longest, #whole)
		begun = begun or whole:sub(1, #longer) == longer
	end
	return if #longer > longest or (gap > Keys.pause and not begun) then digit else longer
end
-- → which answer it is, or nil
function Keys.find(typed, answers)
	for i, n in answers do if tostring(n) == typed then return i end end
	return nil
end

-- `answers()` → the numbers that can be picked now, if any.
-- `typed(text, which)` hears every change; `said(n, which)` hears the number once it is whole.
function Keys.new(answers, typed, said)
	local self = setmetatable({ text = "", last = 0, answers = answers, typed = typed }, Keys)
	local input = game:GetService("UserInputService")
	input.InputBegan:Connect(function(press)
		if input:GetFocusedTextBox() then return end
		local code, list = press.KeyCode, answers()
		if code == Enum.KeyCode.Backspace then return self:clear() end
		local digit = if code.Value >= 48 and code.Value <= 57 then code.Value - 48
			elseif code.Value >= 256 and code.Value <= 265 then code.Value - 256 else nil
		if not digit or #list == 0 then return end
		self.text = Keys.join(self.text, tostring(digit), os.clock() - self.last, list)
		self.last = os.clock()
		local mine = self.last
		typed(self.text, Keys.find(self.text, list))
		task.delay(Keys.breath, function()
			if self.last == mine and self.text ~= "" then said(tonumber(self.text), Keys.find(self.text, answers())) end
		end)
	end)
	return self
end
-- A new sum: nothing is typed yet.
function Keys:reset() self.text = "" end
function Keys:clear()
	if self.text == "" then return end
	self.text = ""
	self.typed("", nil)
end
-- The same number again, for a flight that starts after it was typed.
function Keys:again()
	if self.text ~= "" then self.typed(self.text, Keys.find(self.text, self.answers())) end
end
return Keys
