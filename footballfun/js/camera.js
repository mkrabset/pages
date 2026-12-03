import { axisAngle3, v3 } from './mat.js';

const TICK = 0.04; // the original pilot thread ran at 40 ms per step

function rotate(m, v) {
  return [
    m[0] * v[0] + m[1] * v[1] + m[2] * v[2],
    m[3] * v[0] + m[4] * v[1] + m[5] * v[2],
    m[6] * v[0] + m[7] * v[1] + m[8] * v[2],
  ];
}

/**
 * Flight-sim style camera, ported from Pilot.java.
 * Up/down pitch around the current wing axis, left/right roll around the view
 * direction, a/z throttle forward/backward.
 */
export class Pilot {
  constructor(pos, dir, up) {
    this.pos = pos;
    this.dir = v3.norm(dir);
    this.up = v3.norm(up);
    this.velocity = 0;
    this.upAngle = 0;
    this.rightAngle = 0;
    this.keys = { up: false, down: false, left: false, right: false, acc: false, dec: false };
    this._m = new Float32Array(9);
  }

  update(dt) {
    const k = dt / TICK; // scale per-tick constants to the real frame time
    const K = this.keys;

    if (K.up) { if (this.upAngle > -0.1) this.upAngle -= 0.005 * k; }
    else if (K.down) { if (this.upAngle < 0.1) this.upAngle += 0.005 * k; }
    if (K.left) { if (this.rightAngle > -0.1) this.rightAngle -= 0.005 * k; }
    else if (K.right) { if (this.rightAngle < 0.1) this.rightAngle += 0.005 * k; }

    if (K.acc) this.velocity += 0.05 * k;
    else if (K.dec) this.velocity -= 0.05 * k;

    const decay = Math.pow(1 / 1.3, k);
    if (!K.up && !K.down) this.upAngle *= decay;
    if (!K.left && !K.right) this.rightAngle *= decay;

    this.dir = v3.norm(this.dir);
    this.up = v3.norm(this.up);
    this._pitch(this.upAngle * k);
    this._roll(this.rightAngle * k);

    this.pos = [
      this.pos[0] + this.dir[0] * this.velocity * k,
      this.pos[1] + this.dir[1] * this.velocity * k,
      this.pos[2] + this.dir[2] * this.velocity * k,
    ];
  }

  _pitch(angle) {
    const axis = v3.norm(v3.cross(this.dir, this.up));
    axisAngle3(this._m, axis[0], axis[1], axis[2], angle);
    this.dir = rotate(this._m, this.dir);
    this.up = rotate(this._m, this.up);
  }

  _roll(angle) {
    const d = this.dir;
    axisAngle3(this._m, d[0], d[1], d[2], angle);
    this.up = rotate(this._m, this.up);
  }

  stop() { this.velocity = 0; }
}
