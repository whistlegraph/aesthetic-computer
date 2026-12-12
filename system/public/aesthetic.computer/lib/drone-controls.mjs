// Body-relative flight axes, shared by the Rax drone and the Ships cockpit.
export function droneAxes(codes, forward = 0, right = 0) {
  return {
    forward: Number(codes.has("KeyW")) - Number(codes.has("KeyS")) + forward,
    right: Number(codes.has("KeyD")) - Number(codes.has("KeyA")) + right,
  };
}
export const droneResponse = (dt, moving) => 1 - Math.exp(-dt * (moving ? 5 : 2.2));
