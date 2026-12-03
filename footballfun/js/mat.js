// Minimal column-major 4x4 matrix helpers (same layout as OpenGL / WebGL).

export const mat4 = {
  create() {
    const m = new Float32Array(16);
    m[0] = m[5] = m[10] = m[15] = 1;
    return m;
  },

  identity(o) {
    o.fill(0);
    o[0] = o[5] = o[10] = o[15] = 1;
    return o;
  },

  copy(o, a) {
    for (let i = 0; i < 16; i++) o[i] = a[i];
    return o;
  },

  // o = a * b   (o may alias a or b)
  multiply(o, a, b) {
    for (let c = 0; c < 4; c++) {
      const b0 = b[c * 4], b1 = b[c * 4 + 1], b2 = b[c * 4 + 2], b3 = b[c * 4 + 3];
      for (let r = 0; r < 4; r++) {
        o[c * 4 + r] = a[r] * b0 + a[4 + r] * b1 + a[8 + r] * b2 + a[12 + r] * b3;
      }
    }
    return o;
  },

  perspective(o, fovyRad, aspect, near, far) {
    const f = 1 / Math.tan(fovyRad / 2);
    o.fill(0);
    o[0] = f / aspect;
    o[5] = f;
    o[10] = (far + near) / (near - far);
    o[11] = -1;
    o[14] = (2 * far * near) / (near - far);
    return o;
  },

  // View matrix looking from `eye` along `dir` with approximate `up`.
  lookDir(o, eye, dir, up) {
    let fx = dir[0], fy = dir[1], fz = dir[2];
    let l = Math.hypot(fx, fy, fz);
    fx /= l; fy /= l; fz /= l;
    // s = f x up
    let sx = fy * up[2] - fz * up[1];
    let sy = fz * up[0] - fx * up[2];
    let sz = fx * up[1] - fy * up[0];
    l = Math.hypot(sx, sy, sz);
    sx /= l; sy /= l; sz /= l;
    // u = s x f
    const ux = sy * fz - sz * fy;
    const uy = sz * fx - sx * fz;
    const uz = sx * fy - sy * fx;
    o[0] = sx; o[4] = sy; o[8] = sz;
    o[1] = ux; o[5] = uy; o[9] = uz;
    o[2] = -fx; o[6] = -fy; o[10] = -fz;
    o[3] = 0; o[7] = 0; o[11] = 0;
    o[12] = -(sx * eye[0] + sy * eye[1] + sz * eye[2]);
    o[13] = -(ux * eye[0] + uy * eye[1] + uz * eye[2]);
    o[14] = fx * eye[0] + fy * eye[1] + fz * eye[2];
    o[15] = 1;
    return o;
  },

  // m = m * T(x,y,z)
  translate(m, x, y, z) {
    m[12] += m[0] * x + m[4] * y + m[8] * z;
    m[13] += m[1] * x + m[5] * y + m[9] * z;
    m[14] += m[2] * x + m[6] * y + m[10] * z;
    m[15] += m[3] * x + m[7] * y + m[11] * z;
    return m;
  },

  // m = m * Rx(rad)
  rotateX(m, rad) {
    const s = Math.sin(rad), c = Math.cos(rad);
    for (let r = 0; r < 4; r++) {
      const y = m[4 + r], z = m[8 + r];
      m[4 + r] = y * c + z * s;
      m[8 + r] = -y * s + z * c;
    }
    return m;
  },

  // m = m * Ry(rad)
  rotateY(m, rad) {
    const s = Math.sin(rad), c = Math.cos(rad);
    for (let r = 0; r < 4; r++) {
      const x = m[r], z = m[8 + r];
      m[r] = x * c - z * s;
      m[8 + r] = x * s + z * c;
    }
    return m;
  },

  // m = m * Rz(rad)
  rotateZ(m, rad) {
    const s = Math.sin(rad), c = Math.cos(rad);
    for (let r = 0; r < 4; r++) {
      const x = m[r], y = m[4 + r];
      m[r] = x * c + y * s;
      m[4 + r] = -x * s + y * c;
    }
    return m;
  },
};

// Rotation of `angle` radians around unit axis (a,b,c), as a row-major 3x3 in `o`
// (o[row*3+col]).
export function axisAngle3(o, a, b, c, angle) {
  const s = Math.sin(angle), co = Math.cos(angle), t = 1 - co;
  o[0] = a * a * t + co;     o[1] = a * b * t - c * s; o[2] = a * c * t + b * s;
  o[3] = a * b * t + c * s;  o[4] = b * b * t + co;    o[5] = b * c * t - a * s;
  o[6] = a * c * t - b * s;  o[7] = b * c * t + a * s; o[8] = c * c * t + co;
  return o;
}

export const v3 = {
  cross: (a, b) => [a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2], a[0] * b[1] - a[1] * b[0]],
  dot: (a, b) => a[0] * b[0] + a[1] * b[1] + a[2] * b[2],
  sub: (a, b) => [a[0] - b[0], a[1] - b[1], a[2] - b[2]],
  len: (a) => Math.hypot(a[0], a[1], a[2]),
  norm(a) {
    const l = Math.hypot(a[0], a[1], a[2]);
    return [a[0] / l, a[1] / l, a[2] / l];
  },
};
