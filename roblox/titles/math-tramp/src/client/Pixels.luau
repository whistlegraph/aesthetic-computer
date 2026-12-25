-- Tiles made of parts, laid on the cloth and carried by it.
local Court = require(game.ReplicatedStorage.MathTramp.Court)
local Tiles = require(game.ReplicatedStorage.MathTramp.Tiles)
local Pixels = {}
Pixels.__index = Pixels
local net = { [0] = Color3.fromRGB(34, 20, 82), Color3.fromRGB(56, 36, 122), Color3.fromRGB(64, 235, 235), Color3.fromRGB(255, 96, 181), Color3.fromRGB(255, 234, 104), Color3.fromRGB(255, 250, 220) }
local gold = { [0] = Color3.fromRGB(196, 132, 28), Color3.fromRGB(255, 200, 60) }

function Pixels.new(parent, id, cloth)
	local self = setmetatable({ cloth = cloth, centre = Court.centre(id), rings = {}, tiles = Tiles.plan(id), drawn = 0, parts = {} }, Pixels)
	for n, tile in self.tiles do
		local part = Instance.new("Part")
		part.Anchored, part.CanCollide, part.CanTouch, part.CanQuery, part.CastShadow = true, false, false, false, false
		part.Material, part.Size, part.Parent = Enum.Material.SmoothPlastic, Vector3.new(Tiles.size, 0.12, Tiles.size), parent
		tile.lift, self.parts[n] = if tile.pad then 0.52 else 0.1, part
	end
	self:lay(true)
	return self
end
function Pixels:ring(x, z)
	table.insert(self.rings, 1, { x = x, z = z, at = os.clock() })
	self.rings[4] = nil
end
function Pixels:move(id)
	self.centre, self.rings = Court.centre(id), {}
	self:lay(true)
end
function Pixels:lay(all)
	local cloth, reach, parts, places = self.cloth, self.cloth.gap * 0.75, {}, {}
	for n, t in self.tiles do
		local y = cloth:height(t.x, t.z)
		if all or math.abs(y - t.y) > 0.03 then
			t.y = y
			local up = Vector3.new(cloth:height(t.x - reach, t.z) - cloth:height(t.x + reach, t.z), 2 * reach, cloth:height(t.x, t.z - reach) - cloth:height(t.x, t.z + reach)).Unit
			table.insert(parts, self.parts[n])
			table.insert(places, CFrame.fromMatrix(self.centre + Vector3.new(t.x, y + t.lift, t.z), up:Cross(Vector3.zAxis).Unit, up))
		end
	end
	if #parts > 0 then workspace:BulkMoveTo(parts, places, Enum.BulkMoveMode.FireCFrameChanged) end
end
function Pixels:draw()
	if not (self.cloth.still and self.rested) then self:lay(self.cloth.still) end
	self.rested = self.cloth.still
	local now = os.clock()
	if now - self.drawn < Tiles.rate then return end
	self.drawn = now
	for n, t in self.tiles do
		local ink = Tiles.ink(t, now, self.rings)
		if t.pad then ink = if ink >= 2 then 2 elseif (t.i + t.j) % 2 == 0 then 1 else 0 end
		if ink ~= t.ink or self.gold ~= t.gold then
			t.ink, t.gold = ink, self.gold
			local color = if t.pad then Court.colors[t.pad]:Lerp(Color3.new(1, 1, 1), ink * 0.22) else (self.gold and gold[ink]) or net[ink]
			self.parts[n].Color = color
		end
	end
end
return Pixels
