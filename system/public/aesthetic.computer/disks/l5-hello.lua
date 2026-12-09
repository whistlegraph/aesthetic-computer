-- No size(): the sketch fills whatever screen AC gives it, so it is full
-- bleed in a frame and on a phone alike. The circle scales with the screen.
function setup()
  noStroke()
end

function draw()
  background(16, 16, 24)

  local base = math.min(width, height) / 5
  local pulse = base + math.sin(frameCount * 0.05) * base * 0.35
  fill(255, 190, 0)
  circle(width / 2, height / 2, pulse * 2)

  fill(255, 255, 255)
  text("L5 -> AC", 16, 22)

  if mouseIsPressed then
    fill(255, 255, 255)
    circle(mouseX, mouseY, 10)
  end
end
