-- 🔥 The burning oil on every fourth wave (rax/bowl-ship.mjs:46 oilWave, :227-231 oilFront, oilContact;
-- match.mjs:3690). The oil rides only the wave's lip: a line across the bowl at right angles to the wave's
-- bearing, running in at 6.1 m/s. A body on the ground within 0.85 m of it, 4.7 s to 10.7 s into the wave,
-- is dead; one in the air over it, or swimming, is not, and the water behind it is safe. The clock is
-- the room's (shared/Tide.luau), so the line is where every screen draws it (client/SeaLife.luau).
--
-- On the ground: the body's own floor, or its feet within a quarter metre of the marble (a body is its
-- own player's to move, and its floor is not always known here). Swimming is by client/Sea.luau's rule,
-- worked out again here from where the body is.
local Players = game:GetService("Players")
local Shared = game.ReplicatedStorage:WaitForChild("Rax")
local Tide, Stones = require(Shared.Tide), require(Shared.Stones)
local Places, Bank = require(Shared.Places), require(Shared.Bank) -- (rax's own numbers, and its rule over them: places.mjs)
local INNER, WALK_Y = Places.walk.inner, Places.walk.y -- bowl-walk.mjs WALK

local Oil = { FROM = Places.oil.from, TO = Places.oil.to, NEAR = Places.oil.near }

Oil.burning = Bank.burning
-- Is the oil on this place now? (metres)
Oil.contact = Bank.oil

-- Once a frame while a burning lip is in the bowl (it crosses a place in 0.28 s), and nothing otherwise.
function Oil.step()
	local cycle, age = Tide.now()
	if age < Oil.FROM or age > Oil.TO or not Oil.burning(cycle) then return end
	local level = Tide.level(age)
	for _, player in Players:GetPlayers() do
		local body = player.Character
		local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
		if root and human and human.Health > 0 and not player:GetAttribute("Shop") then
			local at = root.Position * 0.3
			if Oil.contact(cycle, age, at.X, -at.Z) then -- (rax's axes: its z is this room's -Z)
				local r = math.sqrt(at.X * at.X + at.Z * at.Z)
				local bed = if r < INNER then Stones.height(math.min(r, 13.6)) else WALK_Y
				local feet = at.Y - (human.HipHeight + root.Size.Y / 2) * 0.3
				local swimming = r < 13.6 and level - bed >= Tide.SWIM and feet < level - 0.6
				local grounded = human.FloorMaterial ~= Enum.Material.Air or math.abs(feet - bed) < 0.25
				if grounded and not swimming then human.Health = 0 end -- (match.mjs:3691: all of its health)
			end
		end
	end
end

return Oil
