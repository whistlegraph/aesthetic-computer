-- Run on Roblox's own servers against the published place: the room builds what
-- it is told, with nobody in it.
local Build = require(game:GetService("ReplicatedStorage"):WaitForChild("Rax").Build)
local Works = require(game:GetService("ServerScriptService"):WaitForChild("Rax").Works)
local floor = Instance.new("Part")
floor.Name, floor.Anchored, floor.Size, floor.Position, floor.Parent = "Floor", true, Vector3.new(240, 2, 240), Vector3.new(0, -1, 0), workspace
local works = Works.new(function(words) return words end)
local function run(text) return works:run((Build.read(text))) end

local made, held = run("+block red 8 2 8; ramp 8 4 12 ahead 30; ball; pad 120 right 20; light gold left 20; word gold ahead 40: hello")
assert(made == 6 and held == 6 and #works.folder:GetChildren() == 6, "six things from six orders")
local block, ramp = works.folder.Block, works.folder.Ramp
assert(block.Position == Vector3.new(0, 1, -12) and block.Color == Color3.fromHex("ff4d4d"), "the block stands a little way ahead, on the floor")
-- The ramp climbs going away: a ray falls on it higher at its far end.
local function top(z)
	local hit = workspace:Raycast(Vector3.new(0, 50, z), Vector3.new(0, -100, 0))
	return hit and hit.Instance == ramp and hit.Position.Y
end
local low, high = top(-26), top(-34)
assert(low and high and high > low + 1.5, "the ramp climbs as you walk on: " .. tostring(low) .. " to " .. tostring(high))
assert(works.folder.Pad:GetAttribute("Power") == 120 and works.folder.Light.Lamp.PointLight and not works.folder.Ball.Anchored, "a pad, a light and a loose ball")
assert(works.folder.Word.SurfaceGui.TextLabel.Text == "hello", "a word says its words")

run("+sky pink; time 21; floor mint")
local Lighting = game:GetService("Lighting")
assert(Lighting:FindFirstChildOfClass("Atmosphere").Color == Color3.fromHex("ff8ad8") and Lighting.ClockTime == 21 and floor.Color == Color3.fromHex("8dffd0"), "the sky, the hour and the floor")
made, held = run("+block; block up 6")
assert(made == 2 and held == 8, "a second line")
made, held = run("+undo")
assert(held == 6 and #works.folder:GetChildren() == 6, "undo takes the last line back")
-- Words that cannot be checked are not built.
works.clean = function() return nil end
made = run("+word: unchecked")
assert(made == 0, "no sign without checked words")
local many = "+" .. string.rep("block 1;", 110)
run(many) run(many) run(many)
assert(works.count <= Build.MOST and works.count > Build.MOST - 111, "a full room lets its oldest line go: " .. works.count)
made, held = run("+clear")
assert(held == 0 and #works.folder:GetChildren() == 0, "clear")

-- Water is in the ground: a ray from above falls on it, and not once it is undone.
local function wet()
	local hit = workspace:Raycast(Vector3.new(60, 50, 60), Vector3.new(0, -100, 0))
	return hit ~= nil and hit.Material == Enum.Material.Water
end
made = run("+water 24 at 60 60")
task.wait(0.2)
assert(made == 1 and wet(), "water lies where it was asked for")
run("+undo")
task.wait(0.2)
assert(not wet() and #works.folder:GetChildren() == 0, "and undo drains it")

-- Zombies go at whoever is nearest and bite in reach.
made = run("+zombies 3 at 0 60")
local horde = works.horde
assert(made == 3 and #horde.folder:GetChildren() == 3, "three zombies")
local zombie, prey = horde.folder:GetChildren()[1], Instance.new("Part")
prey.Anchored, prey.CanCollide, prey.Position, prey.Parent = true, false, Vector3.new(0, 3, 10), workspace
local life = { Health = 100 }
function life:TakeDamage(n) self.Health -= n end
local prey1 = { { root = prey, human = life } }
-- Nothing moves here: this server runs no physics. So the step is read, not the walk.
horde:step(prey1)
assert(zombie.Humanoid.WalkToPoint == prey.Position and life.Health == 100, "a zombie sets off at its prey, and does not bite from afar")
prey.Position = zombie.PrimaryPart.Position + Vector3.new(2, 0, 0)
horde.bit = {}
horde:step(prey1)
-- The others may be in reach too: each bites once, and not again so soon.
local left = life.Health
assert(left <= 100 - horde.BITE and left >= 100 - 3 * horde.BITE, "and bites in reach: " .. left)
horde:step(prey1)
assert(life.Health == left, "one bite at a time")
-- A death is not seen here either: it waits on the physics.
run("+gun; clear")
assert(works.arms.on and #horde.folder:GetChildren() == 0, "the gun is given, and clear takes the zombies")

return `built and cleared; ramp {low} to {high}`
