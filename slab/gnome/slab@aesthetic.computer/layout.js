// Port of Slab's row-balanced computeTileLayout and localityAssignment.
export function tileFrames(windows, area) {
    if (windows.length === 0)
        return [];

    const rows = Math.ceil(windows.length / Math.ceil(Math.sqrt(windows.length)));
    const base = Math.floor(windows.length / rows);
    const cells = [];
    for (let row = 0; row < rows; row++) {
        const cols = base + (row < windows.length % rows ? 1 : 0);
        const top = area.y + Math.floor(area.height * row / rows);
        const bottom = area.y + Math.floor(area.height * (row + 1) / rows);
        for (let col = 0; col < cols; col++) {
            const left = area.x + Math.floor(area.width * col / cols);
            const right = area.x + Math.floor(area.width * (col + 1) / cols);
            cells.push({x: left + 2, y: top + 2, width: Math.max(1, right - left - 4),
                height: Math.max(1, bottom - top - 4)});
        }
    }

    const pairs = [];
    for (const [index, frame] of windows.entries()) {
        for (const [slot, cell] of cells.entries()) {
            const dx = frame.x + frame.width / 2 - cell.x - cell.width / 2;
            const dy = frame.y + frame.height / 2 - cell.y - cell.height / 2;
            pairs.push({index, slot, distance: dx * dx + dy * dy});
        }
    }
    pairs.sort((a, b) => a.distance - b.distance);

    const frames = [];
    const taken = new Set();
    for (const {index, slot} of pairs) {
        if (!frames[index] && !taken.has(slot)) {
            frames[index] = cells[slot];
            taken.add(slot);
        }
    }
    return frames;
}

// Port of Slab's WindowNav.directionalWindow: the nearest window centre in
// that direction, where sideways drift costs three times the distance moved.
const steps = {left: [-1, 0], right: [1, 0], up: [0, -1], down: [0, 1]};

export function neighbor(frames, current, direction) {
    const centre = frame => [frame.x + frame.width / 2, frame.y + frame.height / 2];
    const [cx, cy] = centre(frames[current]);
    const [sx, sy] = steps[direction];
    let best = -1;
    let bestScore = Infinity;
    for (const [index, frame] of frames.entries()) {
        const [x, y] = centre(frame);
        const along = (x - cx) * sx + (y - cy) * sy;
        const score = along + 3 * Math.abs((x - cx) * sy + (y - cy) * sx);
        if (index !== current && along > 1 && score < bestScore) {
            best = index;
            bestScore = score;
        }
    }
    return best;
}
