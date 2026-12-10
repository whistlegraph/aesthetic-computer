-- l5-bloom, 26.12.09
-- L5 Lua on AC: six rings of petals turn against each other, breathing and
-- changing colour, over their own fading trails. Hold the pointer down to
-- throw sparks that arc and fall away.
-- No size(): the sketch fills whatever screen AC gives it, and everything
-- scales with the smaller side, in a frame and on a phone alike.

local RINGS = 6
local sparks = {}

-- A hue from 0 to 1 as full-strength red, green and blue (HSV, S = V = 1).
local function hue(h)
  h = h % 1
  local function channel(n)
    local k = (n + h * 6) % 6
    return 255 * (1 - math.max(0, math.min(k, 4 - k, 1)))
  end
  return channel(5), channel(3), channel(1)
end

function setup()
  noStroke()
  background(10, 8, 20)
end

function draw()
  local t = frameCount / 60
  local s = math.min(width, height)
  local cx, cy = width / 2, height / 2

  -- A translucent veil instead of a clear: what moved leaves a trail.
  fill(10, 8, 20, 40)
  rect(0, 0, width, height)

  -- The rings: odd ones turn one way, even ones the other, each with more
  -- petals than the one inside it.
  for r = 1, RINGS do
    local radius = s * (0.06 + r * 0.065) * (1 + 0.12 * math.sin(t * 1.3 + r))
    local petals = 4 + r * 3
    local turn = t * (0.35 + r * 0.07) * (r % 2 == 0 and -1 or 1)
    for i = 0, petals - 1 do
      local a = turn + i / petals * TWO_PI
      local red, green, blue = hue(r / RINGS * 0.6 + t * 0.05 + i / petals * 0.15)
      fill(red, green, blue, 200)
      circle(cx + math.cos(a) * radius, cy + math.sin(a) * radius,
        s * (0.012 + 0.006 * r) * (1 + 0.5 * math.sin(a * 3 + t * 2)))
    end
  end

  -- The heart of it, pulsing.
  local red, green, blue = hue(t * 0.05 + 0.5)
  fill(red, green, blue, 230)
  circle(cx, cy, s * 0.06 * (1 + 0.15 * math.sin(t * 2.4)))

  -- Sparks: a few each frame while the pointer is down, thrown up and out,
  -- pulled down, fading as they go.
  if mouseIsPressed then
    for _ = 1, 4 do
      local a = math.random() * TWO_PI
      local speed = (1 + math.random() * 3) * s / 400
      local sr, sg, sb = hue(t * 0.1 + math.random() * 0.3)
      sparks[#sparks + 1] = {
        x = mouseX, y = mouseY,
        vx = math.cos(a) * speed, vy = math.sin(a) * speed - s / 300,
        life = 1, r = sr, g = sg, b = sb,
      }
    end
  end
  for i = #sparks, 1, -1 do
    local p = sparks[i]
    p.vy = p.vy + s / 4000
    p.x, p.y = p.x + p.vx, p.y + p.vy
    p.life = p.life - 0.015
    if p.life <= 0 or p.y > height + 10 then
      table.remove(sparks, i)
    else
      fill(p.r, p.g, p.b, 255 * p.life)
      circle(p.x, p.y, s * 0.012 * p.life + 1)
    end
  end
end
