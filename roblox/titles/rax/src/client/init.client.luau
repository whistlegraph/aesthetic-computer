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
