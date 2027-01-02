-- Tells the room what this player is playing on.
local Input, Gui = game:GetService("UserInputService"), game:GetService("GuiService")
local Shared = game.ReplicatedStorage:WaitForChild("Rax")
local Wire, here = require(Shared:WaitForChild("Wire")), Shared:WaitForChild("Here")

local function tell()
	local cross = Input:GetStringForKeyCode(Enum.KeyCode.ButtonA) == "ButtonCross"
	here:FireServer(Wire.device(Gui:IsTenFootInterface(), cross, Input.PreferredInput.Name))
end
tell()
-- A pad picked up later, or put down for the keys, changes the answer.
Input:GetPropertyChangedSignal("PreferredInput"):Connect(tell)
Input.GamepadConnected:Connect(tell)

-- 💬 Roblox opens its chat window over the corner when a body comes in. It is shut here, and stays there
-- to be opened by its own button (or "/"). The call is refused until Roblox's own screen is up: asked again.
task.spawn(function()
	local Starter = game:GetService("StarterGui")
	for _ = 1, 40 do
		if pcall(Starter.SetCore, Starter, "ChatActive", false) then break end
		task.wait(0.25)
	end
end)

-- A pad throws whoever steps on it. A body is its own player's to move, so each
-- player's pads are felt here.
local player = game:GetService("Players").LocalPlayer
local function pad(thing)
	if not thing:IsA("BasePart") or not thing:GetAttribute("Power") then return end
	thing.Touched:Connect(function(hit)
		local root = player.Character and player.Character:FindFirstChild("HumanoidRootPart")
		if not root or not hit:IsDescendantOf(player.Character) then return end
		local v, power = root.AssemblyLinearVelocity, thing:GetAttribute("Power")
		if v.Y < power / 2 then root.AssemblyLinearVelocity = Vector3.new(v.X, power, v.Z) end
	end)
end
-- The screen is rax's (rax/SCREEN.md): Roblox's own health bar, player list, item bar and emotes are put away.
task.spawn(function()
	local Starter = game:GetService("StarterGui")
	for _, kind in { "Health", "PlayerList", "Backpack", "EmotesMenu" } do
		for _ = 1, 20 do
			if pcall(function() Starter:SetCoreGuiEnabled(Enum.CoreGuiType[kind], false) end) then break end
			task.wait(0.5)
		end
	end
end)
require(script:WaitForChild("Gait")).start()
task.spawn(function() require(script:WaitForChild("Surface"))(Shared) end)
task.spawn(function() require(script:WaitForChild("Tramp"))() end)
task.spawn(function() require(script:WaitForChild("Song"))(Shared) end)
task.spawn(function() require(script:WaitForChild("Bells"))(Shared) end)
task.spawn(function() require(script:WaitForChild("Piano"))(Shared) end) -- (🎹 the piano in the walkway's floor)
task.spawn(function() require(script:WaitForChild("MidiPad"))(Shared) end) -- (🎛️ the pad on the rail that voices it)
task.spawn(function() require(script:WaitForChild("Flip"))(Shared) end) -- (the flips, the duck, and rax's controls: client/Io.luau)
task.spawn(function() require(script:WaitForChild("Board"))(Shared) end)
task.spawn(function() require(script:WaitForChild("Heads"))(Shared) end)
task.spawn(function() require(script:WaitForChild("Obby"))(Shared) end) -- (🦋 the obby's stone, pads, notes and card)
task.spawn(function() pcall(function() require(script:WaitForChild("Raxball"))(Shared) end) end) -- (⚽ Raxball's ball, glass, board and sounds, while a serve is on)
task.spawn(function() pcall(function() require(script:WaitForChild("Rox")).start(Shared) end) end) -- (🚀 Rocket Fight's rockets, bursts, board and sounds)
task.spawn(function() require(script:WaitForChild("Midlife"))(Shared) end)
task.spawn(function() require(script:WaitForChild("Spray"))(Shared) end)
task.spawn(function() require(script:WaitForChild("Sea"))(Shared) end)
task.spawn(function() require(script:WaitForChild("SeaLife"))(Shared) end) -- (the wave's oil, mist, dye jet, fish and bubbles)
task.spawn(function() require(script:WaitForChild("Wade"))(Shared) end)
task.spawn(function() require(script:WaitForChild("Scream"))(Shared) end) -- (a falling body's voice, face and flail)
task.spawn(function() require(script:WaitForChild("Iris"))(Shared) end) -- (the shutter over the mat, its clock and the ring)
task.spawn(function() require(script:WaitForChild("Post"))(Shared) end) -- (what of rax's lens Roblox has a filter for)
task.spawn(function() pcall(function() require(script:WaitForChild("Weather"))(Shared) end) end) -- (🌧️ rax's weather: the day, the cloud, the wind, rain and snow)
task.spawn(function() pcall(function() require(script:WaitForChild("Light")).start(Shared) end) end) -- (🌞 rax's light: its sun, lamp and sky, the court's lamps by night, the rim's shadow)
task.spawn(function() pcall(function() require(script:WaitForChild("Pulse")).start(Shared) end) end) -- (💓 this screen's frame rate, told to the room each half minute)
task.spawn(function() pcall(function() require(script:WaitForChild("Ghosts")).start(Shared) end) end) -- (👻 rax's people on the web, as a ghost's head and a shadow each)
task.spawn(function() pcall(function() require(script:WaitForChild("Auto")).start(Shared) end) end) -- (🤖 a body nobody is holding walks itself, when the desk says +auto)
task.spawn(function() pcall(function() require(script:WaitForChild("Mirror"))(Shared) end) end) -- (🪞 what the bank's silvered stones show: the room through their one upright mirror, in a picture behind them)
-- (held back until a PlayStation is seen to load with them) task.spawn(function() pcall(function() require(script:WaitForChild("Wings"))(Shared) end) end) -- (🦋 the butterfly-wing bag: on a back, in the air, and out of the stone)
require(script:WaitForChild("Kite")).start()
require(script:WaitForChild("Gun"))(Shared)
require(script:WaitForChild("Focus")).start(Shared) -- (🖥️ going in to a screen: the eye after Gun's, each frame)
-- X drops what is in the hand, or takes what lies near (rax/INPUT.md: drop held item).
do
	local use, wasX = Shared:WaitForChild("Use"), false
	Input.InputBegan:Connect(function(input, taken)
		if input.KeyCode == Enum.KeyCode.X and not taken then use:FireServer() end
	end)
	game:GetService("RunService").Heartbeat:Connect(function()
		local pads = Input:GetConnectedGamepads()
		local x = #pads > 0 and Input:IsGamepadButtonDown(pads[1], Enum.KeyCode.ButtonX)
		if x and not wasX then use:FireServer() end
		wasX = x
	end)
end
require(script:WaitForChild("Hud"))(Shared)
task.spawn(function() require(script:WaitForChild("OnAir"))(Shared) end) -- 🔴 the room told it is on air: a LIVE flag and the count, no service named
task.spawn(function() require(script:WaitForChild("Drone")).start(Shared) end) -- (🎥 on the room's own camera account, and there alone: the stream's eye and its bare screen)
require(script:WaitForChild("Card"))(Shared) -- (the held gun, drawn under the middle)
require(Shared:WaitForChild("Type")).dollars() -- (the $ of every $code in the room turns its colours)
require(script:WaitForChild("Debug"))(Shared)

local works = workspace:WaitForChild("Works")
works.ChildAdded:Connect(pad)
for _, thing in works:GetChildren() do pad(thing) end
