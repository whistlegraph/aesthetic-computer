-- 🎥 The room's own cameras (2027-01-01, @jeffrey: "whitelisting the … handle so it can be like a camera …
-- and then we can screen record that ui … for the drone cam … for the stream").
--
-- An account listed here is not a player when it comes in. It is the room's drone camera: it is given no
-- body, so nothing can chase it, hurt it, hand it a gun or count it, and its screen is the stream's picture
-- (client/Drone.luau). The room decides, by the account's number, and says so on the Player as the
-- attribute `Camera` (server/init.server.luau). An account is listed by its number alone, never by a name.
--
-- rax's own stream camera is the same thing: a page that only looks on, which "takes no seat and sends no
-- look, identity, input or account messages" (rax/spectator-state.mjs:1), so the room draws no drone for it
-- (rax/client.mjs:10977, "nor does a ghost: it is nobody's drone").
local Cameras = {}

Cameras.IDS = {
	[12383401050] = true, -- the room's camera account
}

-- `who` is a Player, or an account's number.
function Cameras.is(who)
	local id = if type(who) == "number" then who else who and who.UserId
	return Cameras.IDS[id] == true
end

-- How many of `players` are people: the cameras are not counted.
function Cameras.people(players)
	local n = 0
	for _, player in players do
		if not Cameras.is(player) then n += 1 end
	end
	return n
end

return Cameras
