-- The whole screen walks the body: a finger anywhere is the stick, from where it came
-- down, with nothing drawn and no dead zone. A tap jumps, and so does a second finger
-- while the first one walks.
local Thumb = {}
-- As shares of the screen's short side, so any density and either way up feel alike.
Thumb.reach = 0.07 -- this far is full speed
Thumb.slip = 0.03 -- a tap may slide this much
Thumb.quick = 0.25 -- and last this long, in seconds
Thumb.early = 0.12 -- a jump asked for this long before the landing still counts

-- The middle of the stick follows a finger that has gone past its edge: turning back
-- counts at once, however far the drag has been. → the new middle
function Thumb.trail(ox, oy, x, y, reach)
	local dx, dy = x - ox, y - oy
	local far = math.sqrt(dx * dx + dy * dy)
	if far <= reach then return ox, oy end
	return x - dx * reach / far, y - dy * reach / far
end
-- `slid`: how much of the short side it has strayed from where it came down.
function Thumb.tap(seconds, slid) return seconds < Thumb.quick and slid < Thumb.slip end

-- Start it once. `jump` hears of every jump asked for, for a game with rules of its own.
function Thumb.new(jump)
	local Players, input, gui = game:GetService("Players"), game:GetService("UserInputService"), game:GetService("GuiService")
	local player, held, walking, wanted = Players.LocalPlayer, {}, false, nil
	gui.TouchControlsEnabled = false
	local function short()
		local view = workspace.CurrentCamera.ViewportSize
		return math.min(view.X, view.Y)
	end
	local function hop()
		wanted = os.clock() + Thumb.early
		if jump then jump() end
	end
	local function find(touch)
		for i, f in held do if f.touch == touch then return i, f end end
		return nil
	end
	-- The first in the list walks; when it lifts, the next takes over from where it is.
	input.TouchStarted:Connect(function(touch, taken)
		if taken then return end
		local from = touch.Position
		local second = #held > 0
		table.insert(held, { touch = touch, from = from, at = os.clock(), slid = 0, ox = from.X, oy = from.Y, jumped = second })
		if second then hop() end
	end)
	input.TouchMoved:Connect(function(touch)
		local i, f = find(touch)
		if not f then return end
		local to = touch.Position
		f.slid = math.max(f.slid, (to - f.from).Magnitude / short())
		if i == 1 then f.ox, f.oy = Thumb.trail(f.ox, f.oy, to.X, to.Y, Thumb.reach * short()) else f.ox, f.oy = to.X, to.Y end
	end)
	input.TouchEnded:Connect(function(touch)
		local i, f = find(touch)
		if not f then return end
		table.remove(held, i)
		if not f.jumped and Thumb.tap(os.clock() - f.at, f.slid) then hop() end
	end)
	-- The lift of a finger is not told to a game that is out of sight.
	local function drop() table.clear(held) end
	input.WindowFocusReleased:Connect(drop)
	gui.MenuOpened:Connect(drop)
	-- After Roblox's own controls, which on a keyboard or a pad go on as ever. With touch
	-- they are off and never let go of a walk or a jump, so that is done here.
	game:GetService("RunService"):BindToRenderStep("Thumb", Enum.RenderPriority.Input.Value + 1, function()
		local humanoid = player.Character and player.Character:FindFirstChildOfClass("Humanoid")
		if not humanoid then return end
		local f = held[1]
		if f then
			local reach, to = Thumb.reach * short(), f.touch.Position
			player:Move(Vector3.new((to.X - f.ox) / reach, 0, (to.Y - f.oy) / reach), true)
		elseif walking then
			player:Move(Vector3.zero, true)
		end
		walking = f ~= nil
		if wanted then
			humanoid.Jump = os.clock() < wanted
			if not humanoid.Jump then wanted = nil end
		end
	end)
end
return Thumb
