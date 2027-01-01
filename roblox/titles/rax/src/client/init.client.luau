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
require(script:WaitForChild("Gun"))(Shared)
require(script:WaitForChild("Hud"))(Shared)

local works = workspace:WaitForChild("Works")
works.ChildAdded:Connect(pad)
for _, thing in works:GetChildren() do pad(thing) end
