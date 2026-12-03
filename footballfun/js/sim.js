import { axisAngle3 } from './mat.js';

// Physics + AI ported from Football.java, Player.java and MovementManager.java.
// The simulation advances in fixed steps of STEP seconds (the original ran
// roughly once per 40 ms frame).

export const STEP = 0.04;
export const BALL_RADIUS = 0.25;
export const PLAYER_RADIUS = 0.5;
const RUNSPEED = 0.3;

// Spatial hash grid (1 unit cells, XY only like the original zones). Objects
// outside the grid are clamped into the border cells.
const CELL = 1;
const GX = 240, GY = 200;
const OX = GX / 2, OY = GY / 2;

function rnd() { return Math.random(); }

export class World {
  constructor() {
    this.nBalls = 0;
    this.players = [];
    this.balls = null;
    this._spinTmp = new Float64Array(9);
  }

  // ---- setup ----------------------------------------------------------
  initBalls(positions) {
    const n = positions.length;
    this.nBalls = n;
    this.pos = new Float64Array(n * 3);
    this.prev = new Float64Array(n * 3);
    this.vel = new Float64Array(n * 3);
    this.rot = new Float64Array(n * 9); // row-major 3x3 orientation
    this.spin = new Float64Array(n * 9); // row-major 3x3 per-step spin
    this.noSpin = new Uint8Array(n).fill(1);
    for (let i = 0; i < n; i++) {
      this.pos.set(positions[i], i * 3);
      this.prev.set(positions[i], i * 3);
      this.vel[i * 3] = rnd() * 0.0001;
      this.vel[i * 3 + 1] = rnd() * 0.0001;
      this.vel[i * 3 + 2] = rnd() * 0.0001;
      this.rot[i * 9] = this.rot[i * 9 + 4] = this.rot[i * 9 + 8] = 1;
      this.spin[i * 9] = this.spin[i * 9 + 4] = this.spin[i * 9 + 8] = 1;
    }
    this._allocGrid();
  }

  addPlayer(x, y, color) {
    const p = {
      x, y, px: x, py: y,
      vx: rnd() * 0.0001, vy: rnd() * 0.0001, vz: rnd() * 0.0001,
      tx: x, ty: y,
      phase: rnd() * Math.PI * 2,
      fem1: 0, fem2: 0, low1: 0, low2: 0, shoe1: 0, shoe2: 0,
      color,
    };
    this.players.push(p);
    this.pickTarget(p);
    this._allocGrid();
    return p;
  }

  pickTarget(p) {
    p.tx = rnd() * 100 - 50;
    p.ty = rnd() * 100 - 50;
  }

  _allocGrid() {
    const total = this.nBalls + this.players.length;
    this.head = new Int32Array(GX * GY);
    this.next = new Int32Array(total);
  }

  // ---- stepping -------------------------------------------------------
  step() {
    this._collide();
    this._moveBalls();
    this._movePlayers();
  }

  _cell(x, y) {
    let cx = Math.floor(x / CELL + OX);
    let cy = Math.floor(y / CELL + OY);
    if (cx < 0) cx = 0; else if (cx >= GX) cx = GX - 1;
    if (cy < 0) cy = 0; else if (cy >= GY) cy = GY - 1;
    return cx * GY + cy;
  }

  _collide() {
    const nb = this.nBalls, total = nb + this.players.length;
    const { head, next, pos, players } = this;
    head.fill(-1);
    for (let id = 0; id < total; id++) {
      let x, y;
      if (id < nb) { x = pos[id * 3]; y = pos[id * 3 + 1]; }
      else { const p = players[id - nb]; x = p.x; y = p.y; }
      const c = this._cell(x, y);
      next[id] = head[c];
      head[c] = id;
    }

    for (let m = 0; m < total; m++) {
      const isBall = m < nb;
      let mx, my, mz, mr;
      if (isBall) { mx = pos[m * 3]; my = pos[m * 3 + 1]; mz = pos[m * 3 + 2]; mr = BALL_RADIUS; }
      else { const p = players[m - nb]; mx = p.x; my = p.y; mz = 0; mr = PLAYER_RADIUS; }
      const c = this._cell(mx, my);
      const cx = (c / GY) | 0, cy = c - cx * GY;
      for (let ax = -1; ax <= 1; ax++) {
        const x = cx + ax;
        if (x < 0 || x >= GX) continue;
        for (let ay = -1; ay <= 1; ay++) {
          const y = cy + ay;
          if (y < 0 || y >= GY) continue;
          for (let n = head[x * GY + y]; n !== -1; n = next[n]) {
            if (n === m) continue;
            this._maybeCollide(m, n);
          }
        }
      }
    }
  }

  _getPos(id, out) {
    if (id < this.nBalls) {
      out[0] = this.pos[id * 3]; out[1] = this.pos[id * 3 + 1]; out[2] = this.pos[id * 3 + 2];
      return BALL_RADIUS;
    }
    const p = this.players[id - this.nBalls];
    out[0] = p.x; out[1] = p.y; out[2] = 0;
    return PLAYER_RADIUS;
  }

  _maybeCollide(m, n) {
    const a = this._a || (this._a = [0, 0, 0]);
    const b = this._b || (this._b = [0, 0, 0]);
    const rm = this._getPos(m, a);
    const rn = this._getPos(n, b);
    const dx = b[0] - a[0], dy = b[1] - a[1], dz = b[2] - a[2];
    const rs = rm + rn;
    if (dx * dx + dy * dy + dz * dz >= rs * rs) return;

    const nb = this.nBalls;
    if (m < nb) {
      if (n < nb) this._ballBall(m, n);
      this._updateSpin(m);
    } else {
      const p = this.players[m - nb];
      if (n >= nb) {
        // player vs player: bounce away, keep run speed
        let rx = a[0] - b[0], ry = a[1] - b[1], rz = a[2] - b[2];
        let l = Math.hypot(rx, ry, rz);
        if (l < 1e-9) { rx = rnd() - 0.5; ry = rnd() - 0.5; rz = 0; l = Math.hypot(rx, ry); }
        rx /= l; ry /= l; rz /= l;
        let vx = p.vx + rx, vy = p.vy + ry, vz = p.vz + rz;
        l = Math.hypot(vx, vy, vz);
        if (l > 1e-9) {
          p.vx = vx / l * RUNSPEED; p.vy = vy / l * RUNSPEED; p.vz = vz / l * RUNSPEED;
        }
      } else {
        // player kicks ball
        let l = Math.hypot(dx, dy, dz);
        if (l < 1e-9) return;
        this.vel[n * 3] += dx / l;
        this.vel[n * 3 + 1] += dy / l;
        this.vel[n * 3 + 2] += dz / l;
      }
    }
  }

  _ballBall(i, j) {
    const { pos, vel } = this;
    const i3 = i * 3, j3 = j * 3;
    const vx = vel[i3] - vel[j3], vy = vel[i3 + 1] - vel[j3 + 1], vz = vel[i3 + 2] - vel[j3 + 2];
    const dx = pos[j3] - pos[i3], dy = pos[j3 + 1] - pos[i3 + 1], dz = pos[j3 + 2] - pos[i3 + 2];
    const r = BALL_RADIUS * 2;

    // Time (<= 0) at which the two balls were exactly touching.
    const A = vx * vx + vy * vy + vz * vz;
    const B = -2 * (dx * vx + dy * vy + dz * vz);
    const C = dx * dx + dy * dy + dz * dz - r * r;
    const disc = B * B - 4 * A * C;
    if (A < 1e-14 || disc <= 0) {
      // Degenerate (no relative motion): just nudge the balls apart.
      let l = Math.hypot(dx, dy, dz);
      let nx, ny, nz;
      if (l < 1e-9) { nx = rnd() - 0.5; ny = rnd() - 0.5; nz = rnd() - 0.5; l = Math.hypot(nx, ny, nz); } else { nx = dx; ny = dy; nz = dz; }
      const s = (r - Math.min(l, r)) / 2 / l + 1e-4;
      pos[i3] -= nx * s; pos[i3 + 1] -= ny * s; pos[i3 + 2] -= nz * s;
      pos[j3] += nx * s; pos[j3 + 1] += ny * s; pos[j3 + 2] += nz * s;
      return;
    }
    const l1 = -B / (2 * A);
    const l2 = Math.sqrt(disc) / (2 * A);
    let t = l1 + l2;
    if (t > 0) t = l1 - l2;

    // Positions at the time of contact
    const cix = pos[i3] + vel[i3] * t, ciy = pos[i3 + 1] + vel[i3 + 1] * t, ciz = pos[i3 + 2] + vel[i3 + 2] * t;
    const cjx = pos[j3] + vel[j3] * t, cjy = pos[j3 + 1] + vel[j3 + 1] * t, cjz = pos[j3 + 2] + vel[j3 + 2] * t;
    let rx = cix - cjx, ry = ciy - cjy, rz = ciz - cjz;
    const rl = Math.hypot(rx, ry, rz);
    if (rl < 1e-9) return;
    rx /= rl; ry /= rl; rz /= rl;
    const push = -(vx * rx + vy * ry + vz * rz) / 2;
    rx *= push; ry *= push; rz *= push;

    vel[i3] += rx; vel[i3 + 1] += ry; vel[i3 + 2] += rz;
    vel[j3] -= rx; vel[j3 + 1] -= ry; vel[j3 + 2] -= rz;

    pos[i3] = cix - vel[i3] * t; pos[i3 + 1] = ciy - vel[i3 + 1] * t; pos[i3 + 2] = ciz - vel[i3 + 2] * t;
    pos[j3] = cjx - vel[j3] * t; pos[j3 + 1] = cjy - vel[j3 + 1] * t; pos[j3 + 2] = cjz - vel[j3 + 2] * t;
    this._updateSpin(j);
  }

  // Recompute the per-step spin from the ball's horizontal velocity: the ball
  // rolls around the axis (up x velocity), at an angle equal to its speed.
  _updateSpin(i) {
    const vx = this.vel[i * 3], vy = this.vel[i * 3 + 1];
    const speed = Math.hypot(vx, vy);
    if (speed < 0.001) { this.noSpin[i] = 1; return; }
    // up(0,0,1) x (vx,vy,0) = (-vy, vx, 0)
    const ax = -vy / speed, ay = vx / speed;
    axisAngle3(this._spinTmp, ax, ay, 0, speed);
    this.spin.set(this._spinTmp, i * 9);
    this.noSpin[i] = 0;
  }

  _moveBalls() {
    const { pos, vel, prev, rot, spin, noSpin } = this;
    for (let i = 0; i < this.nBalls; i++) {
      const i3 = i * 3;
      prev[i3] = pos[i3]; prev[i3 + 1] = pos[i3 + 1]; prev[i3 + 2] = pos[i3 + 2];

      pos[i3] += vel[i3] * 0.2;
      pos[i3 + 1] += vel[i3 + 1] * 0.2;
      pos[i3 + 2] += vel[i3 + 2] * 0.2;
      if (pos[i3 + 2] < 0.2) {
        pos[i3 + 2] = 0.4 - pos[i3 + 2];
        vel[i3 + 2] = -vel[i3 + 2];
        this._updateSpin(i);
      }

      vel[i3] *= 0.99; vel[i3 + 1] *= 0.99; vel[i3 + 2] *= 0.99;
      if (pos[i3 + 2] > 0.3) {
        vel[i3 + 2] -= 0.09;
      } else {
        vel[i3] *= 0.95; vel[i3 + 1] *= 0.95; vel[i3 + 2] *= 0.8;
        this._updateSpin(i);
      }

      if (!noSpin[i]) {
        // rot = spin * rot  (spin is expressed in world axes)
        const o = i * 9;
        const r0 = rot[o], r1 = rot[o + 1], r2 = rot[o + 2], r3 = rot[o + 3], r4 = rot[o + 4],
          r5 = rot[o + 5], r6 = rot[o + 6], r7 = rot[o + 7], r8 = rot[o + 8];
        for (let c = 0; c < 3; c++) {
          const a0 = c === 0 ? r0 : c === 1 ? r1 : r2;
          const a1 = c === 0 ? r3 : c === 1 ? r4 : r5;
          const a2 = c === 0 ? r6 : c === 1 ? r7 : r8;
          for (let r = 0; r < 3; r++) {
            rot[o + r * 3 + c] = spin[o + r * 3] * a0 + spin[o + r * 3 + 1] * a1 + spin[o + r * 3 + 2] * a2;
          }
        }
      }
    }
  }

  _movePlayers() {
    for (const p of this.players) {
      p.px = p.x; p.py = p.y;
      const rx = p.tx - p.x, ry = p.ty - p.y;
      const len = Math.hypot(rx, ry);
      if (len > PLAYER_RADIUS) {
        p.x += p.vx; p.y += p.vy;
        p.vx = rx / len * RUNSPEED; p.vy = ry / len * RUNSPEED; p.vz = 0;
        p.phase += RUNSPEED * 2;
        const ph = p.phase;
        p.fem1 = 45 * Math.sin(ph);
        p.fem2 = 45 * Math.sin(ph + Math.PI);
        p.low1 = 45 - 50 * Math.sin(1 + ph);
        p.low2 = 45 - 50 * Math.sin(1 + ph + Math.PI);
        p.shoe1 = 30 + 30 * Math.sin(ph - 0.5);
        p.shoe2 = 30 + 30 * Math.sin(-ph - 0.5);
      } else {
        p.fem1 = p.fem2 = p.low1 = p.low2 = p.shoe1 = p.shoe2 = 0;
        this.pickTarget(p);
      }
    }
  }
}
