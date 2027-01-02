-- 🪞 The bowl's glass (rax/glass.mjs; 2026-12-09, @jeffrey: "a standard 'glass mirror' in middle of bowl that
-- reflects everything … stand it by the mat"; 2027-01-01: "would be cool if we could have the mirror in the bowl
-- though", and then "embed it into the side of the bowl like rax right?").
--
-- rax has two glasses and stands one. The pane by the mat is down (glass.mjs:99 GLASS_STANDS is false, which
-- shared/GlassBaked.luau carries as `stands`), so it is not built here either: the room had it until 2027-01-01.
-- What rax shows is the bank's: twelve silvered stones of the north bank, which share one upright mirror in
-- the wall behind them (glass.mjs:146-201 bankGlass; view.mjs:1380).
--
-- Here that is stood up as what every screen has whether or not it draws a picture:
--   Pane    a flat sheet in the wall behind the twelve stones, leaning with the bank (shared/Glass.luau back):
--           rax's silvered grey (glass.mjs:113 `plain`), a little of the sky on it. A screen that draws the
--           stones as meshes leaves the twelve faces out, and this is what is seen through them; its picture is
--           each screen's own to draw on it (client/Mirror.luau).
--   Sill    a dark floor under the sheet, so an eye looking steeply down through a low stone sees a floor.
-- Nothing meets either: the feet and the rounds meet the bank's own rings, as they did (server/Bowl.luau).
-- `Silvered` on workspace.Bowl tells a screen the sheet is there before it leaves the faces out.
--
-- Not here: on a screen that cannot make meshes the stones are parts over the room's rings, with no holes in
-- them, and the bank is plain stone there.
local Glass = {}
local M = 1 / 0.3

function Glass.build(shared)
	local G = require(shared.Glass)
	local back = G.back()
	local model = Instance.new("Model")
	model.Name = "Glass"
	local function part(name, size, at, color, material)
		local p = Instance.new("Part")
		p.Name, p.Anchored, p.Size, p.CFrame = name, true, size * M, at
		p.CanCollide, p.CanQuery, p.CanTouch, p.CastShadow = false, false, false, false
		p.Color, p.Material = Color3.fromHex(color), material
		p.TopSurface, p.BottomSurface, p.Parent = Enum.SurfaceType.Smooth, Enum.SurfaceType.Smooth, model
		return p
	end
	-- The sheet's own frame: x across, y up its lean, and its back the way its face looks, into the bowl.
	-- (rax's z is Roblox's -z.)
	local middle = Vector3.new(back.x, back.y, -back.z) * M
	local up, out = Vector3.new(back.up.x, back.up.y, -back.up.z), Vector3.new(back.out.x, back.out.y, -back.out.z)
	local pane = part("Pane", Vector3.new(2 * back.wide, 2 * back.long, 0.02), CFrame.fromMatrix(middle - out * (0.01 * M), Vector3.xAxis, up), G.plain, Enum.Material.SmoothPlastic)
	pane.Reflectance = 0.3
	-- (The floor under it: from the bank's foot to past the sheet's lower edge, a hand under that edge, and inside
	-- the tub, which is 14.4 m out at that height: shared/Shapes.luau tub.)
	part("Sill", Vector3.new(2 * back.wide + 0.4, 0.1, 2.5), CFrame.new(Vector3.new(0, G.UNDER - 0.15, -(G.tile.near + 1.25)) * M), "15161a", Enum.Material.SmoothPlastic)
	model.PrimaryPart = pane
	model.Parent = workspace
	local bowl = workspace:FindFirstChild("Bowl") -- (built before this: server/init.server.luau)
	if bowl then bowl:SetAttribute("Silvered", true) end
	return model
end

return Glass
