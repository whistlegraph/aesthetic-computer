-- 🔭 rax's lens, as far as Roblox has a filter for it. rax draws the world flat and then passes the whole
-- picture through one shader of its own (rax/lens-host.mjs, lens-host-gl.mjs, lens-grade.mjs; view.mjs:6275
-- says what it is told each frame). Roblox runs no shader of ours: it has a fixed set of effects (the engine's
-- reference for PostEffect: ColorCorrectionEffect, ColorGradingEffect, BloomEffect, DepthOfFieldEffect,
-- BlurEffect, SunRaysEffect; and Atmosphere). So each pass is here only where one of those, or a plain
-- picture over the screen, is the same thing by the same numbers.
--
--   the grade's colour   rax mixes every colour 0.10 of the way to its own grey (lens-grade.mjs:15).
--                        ColorCorrectionEffect.Saturation -0.10 (its reference: "full desaturation at -1").
--   the squint           through the body's own eye a closed lens darkens the top and the bottom of the picture:
--                        0.28 at the very edge at a zoom of 2.5, rising from 0.46 of the way out on a smooth step
--                        (lens-host.mjs:1322; view.mjs:6275 squint = (zoom - 1) / 1.5). Two black bands with that
--                        gradient, under the HUD. (client/Gun.luau says the lens and whether the eye is the body's.)
--   the air              rax's air is nothing nearer than 25 m (lens-host.mjs:767). If the room has an Atmosphere
--                        (client/Light.luau makes one, and the desk's `sky` recolours it) its StartDistance is 25 m. How thick
--                        it is stays the room's: rax's air is at most 0.3 of the sky's colour, half of it 160 m on,
--                        and Atmosphere.Density has no such measure.
--
-- Not here, because nothing in Roblox is the same thing:
--   the wide lens        the stereographic bend, 0.8 of it (project.mjs:43 LOOK_LENS, planet.mjs:65): the middle as
--                        a flat 85 degrees has it, and the edges drawn in, so a 16:9 screen sees 138 degrees across
--                        where a flat one sees 117. A Camera is one flat projection (client/Gun.luau keeps the middle).
--   the grade's curve    x + x(1 - x)(0.8x - 0.30 + tint), cool in the shadows and warm in the lights, and 0.22 darker
--                        at the corners (lens-grade.mjs:16-19). Contrast has no published curve, TintColor is one
--                        colour for every tone, and there is no vignette.
--   depth of field       in focus where the sightline meets, come to at 7 a second, 0.8 to 60 m; soft by 5 pixels a
--                        dioptre past 0.1, 5 at most (view.mjs:5723, lens-host.mjs:851-861). DepthOfFieldEffect has a
--                        focus distance, but its blur is an intensity from 0 to 1 with no size, and it is a whole
--                        pass of its own on a console with no frames to spare.
--   the shutter          what the eye turned or travelled in 1/75 s, smeared by each thing's own distance, 18 pixels
--                        at most (view.mjs:6145-6166, lens-host.mjs:838). BlurEffect blurs everything alike.
--   red and blue apart   1.1 pixels at the corners, none in the middle half (view.mjs:3012, lens-host.mjs:1257)
--   the grain            0.04, on the mid tones, a new draw 24 times a second (view.mjs:3010, lens-host.mjs:1356)
--   the sharp middle     0.36 of the picture drawn finer and let in over its outer fifth (view.mjs:6275 fovea)
--   the ink outline, a screen's glaze, the drone's scan, a lost signal, the sea crossing, the pulse, the pool's tint
--   bloom, sun rays   rax has neither, so neither is added. (Its lit faces do go through a film's curve, at 0.78 of
--                        their light, lens-host.mjs:127: client/Light.luau sets the engine's exposure by that.)
local Lighting, Run, Players = game:GetService("Lighting"), game:GetService("RunService"), game:GetService("Players")
local METRE = 1 / 0.3

return function()
	local Gait = require(script.Parent:WaitForChild("Gait"))
	-- The grade's colour. (In Lighting from this screen, it is this screen's only.)
	local grade = Instance.new("ColorCorrectionEffect")
	grade.Name, grade.Saturation, grade.Parent = "RaxGrade", -0.10, Lighting

	-- The air starts 25 m off, in whatever Atmosphere the room has or is given.
	local function air(thing)
		if thing:IsA("Atmosphere") then pcall(function() thing.StartDistance = 25 * METRE end) end
	end
	Lighting.ChildAdded:Connect(air)
	for _, thing in Lighting:GetChildren() do air(thing) end

	-- The squint: a band over the top 0.27 of the screen and one over the bottom, black, clear at the inner edge.
	local gui = Instance.new("ScreenGui")
	gui.Name, gui.ResetOnSpawn, gui.IgnoreGuiInset, gui.DisplayOrder, gui.Enabled = "Squint", false, true, -10, false
	local bands = {}
	for n = 1, 2 do
		local band, shade = Instance.new("Frame"), Instance.new("UIGradient")
		band.BackgroundColor3, band.BorderSizePixel, band.Active = Color3.new(0, 0, 0), 0, false
		band.Size, band.Position = UDim2.fromScale(1, 0.27), UDim2.fromScale(0, if n == 1 then 0 else 0.73)
		shade.Rotation, shade.Parent, band.Parent = 90, band, gui -- (from the band's top to its bottom)
		bands[n] = shade
	end
	gui.Parent = Players.LocalPlayer:WaitForChild("PlayerGui")
	local shown = -1
	Run.RenderStepped:Connect(function()
		local look = Gait.look
		local squint = if look.first then math.clamp(((look.lens or 1) - 1) / 1.5, 0, 1) else 0
		-- (In twenty-fourths: a gradient is made again only when the lens has moved that far.)
		local level = math.round(squint * 24)
		if level == shown then return end
		shown = level
		gui.Enabled = level > 0
		if level == 0 then return end
		for n, shade in bands do
			local points = {}
			for k = 0, 8 do
				local u = k / 8
				local out = if n == 1 then 1 - u else u -- (how far from the band's inner edge to the screen's)
				points[k + 1] = NumberSequenceKeypoint.new(u, 1 - 0.28 * level / 24 * out * out * (3 - 2 * out))
			end
			shade.Transparency = NumberSequence.new(points)
		end
	end)
end
