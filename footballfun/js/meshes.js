// Procedural geometry: the football (truncated icosahedron), rods (capped
// cylinders), the face strip around a player's head and simple quads.
//
// "Mesh data" is { vertices: Float32Array, indices: Uint16Array } with
// interleaved pos(3) normal(3) uv(2) vertices unless stated otherwise.

import { v3 } from './mat.js';

// ---- football ------------------------------------------------------------

function truncatedIcosahedronVertices() {
  const t = (1 + Math.sqrt(5)) / 2;
  const verts = [];
  const pn = [-1, 1];
  for (const i of pn) {
    for (const j of pn) {
      verts.push([0, i * 1, j * 3 * t]);
      verts.push([i * 1, j * 3 * t, 0]);
      verts.push([i * 3 * t, 0, j * 1]);
      for (const k of pn) {
        verts.push([i * 2, j * (1 + 2 * t), k * t]);
        verts.push([i * (1 + 2 * t), j * t, k * 2]);
        verts.push([i * t, j * 2, k * (1 + 2 * t)]);
        verts.push([i * 1, j * (2 + t), k * 2 * t]);
        verts.push([i * (2 + t), j * 2 * t, k * 1]);
        verts.push([i * 2 * t, j * 1, k * (2 + t)]);
      }
    }
  }
  return verts; // 60 vertices, edge length 2
}

/** Returns the faces as lists of vertices, ordered around each face. */
function footballFaces() {
  const verts = truncatedIcosahedronVertices();
  const neighbours = verts.map((v, i) => {
    const n = [];
    verts.forEach((w, j) => { if (i !== j && v3.len(v3.sub(v, w)) < 2.001) n.push(j); });
    return n;
  });

  // Each vertex lies on three faces; identify a face by its outward normal.
  const faces = new Map();
  verts.forEach((v, i) => {
    const [a, b, c] = neighbours[i].map(n => v3.sub(verts[n], v));
    for (const [p, q] of [[a, b], [a, c], [b, c]]) {
      let n = v3.norm(v3.cross(p, q));
      if (v3.dot(v, n) < 0) n = n.map(x => -x);
      const key = n.map(x => Math.round(x * 100)).join(',');
      if (!faces.has(key)) faces.set(key, { normal: n, idx: new Set() });
      faces.get(key).idx.add(i);
    }
  });

  const result = [];
  for (const f of faces.values()) {
    const pts = [...f.idx].map(i => verts[i]);
    const c = pts.reduce((s, p) => [s[0] + p[0], s[1] + p[1], s[2] + p[2]], [0, 0, 0]).map(x => x / pts.length);
    const u = v3.norm(v3.sub(pts[0], c));
    const w = v3.cross(f.normal, u);
    pts.sort((p, q) => {
      const ap = Math.atan2(v3.dot(v3.sub(p, c), w), v3.dot(v3.sub(p, c), u));
      const aq = Math.atan2(v3.dot(v3.sub(q, c), w), v3.dot(v3.sub(q, c), u));
      return ap - aq;
    });
    result.push({ center: c, points: pts });
  }
  return result;
}

/**
 * Football meshes: pentagons (black, leather texture) and hexagons (white).
 * Each face is a triangle fan from its centre, with texture coordinates laid
 * out on a circle like the original.
 */
export function buildFootball(scale = 0.05) {
  const faces = footballFaces();
  const build = (n, radius) => {
    const verts = [];
    const idx = [];
    for (const f of faces.filter(f => f.points.length === n)) {
      const base = verts.length / 8;
      const push = (p, u, v) => {
        const nn = v3.norm(p);
        verts.push(p[0] * scale, p[1] * scale, p[2] * scale, nn[0], nn[1], nn[2], u, v);
      };
      push(f.center, 0.5, 0.5);
      f.points.forEach((p, i) => {
        push(p, 0.5 - radius * Math.sin(i / (n / 2) * Math.PI), 0.5 + radius * Math.cos(i / (n / 2) * Math.PI));
      });
      for (let i = 0; i < n; i++) idx.push(base, base + 1 + i, base + 1 + ((i + 1) % n));
    }
    return { vertices: new Float32Array(verts), indices: new Uint16Array(idx) };
  };
  return { white: build(6, 0.35), black: build(5, 0.4) };
}

// ---- rods ------------------------------------------------------------------

/**
 * Unit capped cylinder. Vertex layout is (cos, sin, kind) with
 *   kind 0 = bottom ring, 1 = top ring, 2 = bottom tip, 3 = top tip;
 * the shader places the vertices using per-instance radius and length.
 */
export function buildRod(res = 8) {
  const verts = [];
  for (let i = 0; i < res; i++) {
    const a = (i / res) * 2 * Math.PI;
    verts.push(Math.sin(a), Math.cos(a), 0);
  }
  for (let i = 0; i < res; i++) {
    const a = (i / res) * 2 * Math.PI;
    verts.push(Math.sin(a), Math.cos(a), 1);
  }
  verts.push(0, 0, 2, 0, 0, 3);
  const idx = [];
  for (let i = 0; i < res; i++) {
    const j = (i + 1) % res;
    idx.push(i, res + i, j, j, res + i, res + j);
    idx.push(2 * res, j, i);
    idx.push(2 * res + 1, res + i, res + j);
  }
  return { vertices: new Float32Array(verts), indices: new Uint16Array(idx) };
}

/** Orthonormal basis (columns) with z along `dir`, as a 4x4 with translation `from`. */
export function rodMatrix(from, to) {
  const z = v3.norm(v3.sub(to, from));
  const helper = Math.abs(z[2]) < 0.9 ? [0, 0, 1] : [1, 0, 0];
  const x = v3.norm(v3.cross(helper, z));
  const y = v3.cross(z, x);
  const length = v3.len(v3.sub(to, from));
  const m = new Float32Array([x[0], x[1], x[2], 0, y[0], y[1], y[2], 0, z[0], z[1], z[2], 0, from[0], from[1], from[2], 1]);
  return { matrix: m, length };
}

// ---- misc ------------------------------------------------------------------

/** Strip of quads around the front of a head: radius 0.16, height 0.2. */
export function buildFaceStrip() {
  const verts = [];
  const idx = [];
  let n = 0;
  for (let i = -180; i <= 180; i += 20) {
    const x = 0.16 * Math.sin(i / 180 * Math.PI);
    const y = -0.16 * Math.cos(i / 180 * Math.PI);
    const u = (i + 180) / 360;
    const nx = Math.sin(i / 180 * Math.PI), ny = -Math.cos(i / 180 * Math.PI);
    verts.push(x, y, 0.2, nx, ny, 0, u, 0.99);
    verts.push(x, y, 0, nx, ny, 0, u, 0);
    if (n > 0) idx.push(2 * (n - 1), 2 * (n - 1) + 1, 2 * n, 2 * n, 2 * (n - 1) + 1, 2 * n + 1);
    n++;
  }
  return { vertices: new Float32Array(verts), indices: new Uint16Array(idx) };
}

/**
 * Quad strip from four corners given in strip order (like GL_TRIANGLE_STRIP):
 * each corner is [x, y, z, u, v]. All normals are `normal`.
 */
export function buildQuad(corners, normal) {
  const verts = [];
  for (const c of corners) verts.push(c[0], c[1], c[2], normal[0], normal[1], normal[2], c[3] || 0, c[4] || 0);
  return { vertices: new Float32Array(verts), indices: new Uint16Array([0, 1, 2, 2, 1, 3]) };
}

/** Strip of triangles from an arbitrary corner list (GL_TRIANGLE_STRIP order). */
export function buildStrip(points, normal) {
  const verts = [];
  for (const p of points) verts.push(p[0], p[1], p[2], normal[0], normal[1], normal[2], 0, 0);
  const idx = [];
  for (let i = 0; i + 2 < points.length; i++) idx.push(i, i + 1, i + 2);
  return { vertices: new Float32Array(verts), indices: new Uint16Array(idx) };
}

/** Index buffer of triangle edges, for the wireframe mode. */
export function toWireframe(indices) {
  const out = [];
  for (let i = 0; i < indices.length; i += 3) {
    out.push(indices[i], indices[i + 1], indices[i + 1], indices[i + 2], indices[i + 2], indices[i]);
  }
  return new Uint16Array(out);
}
