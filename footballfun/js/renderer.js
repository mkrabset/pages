import { mat4 } from './mat.js';
import {
  buildFootball, buildRod, buildFaceStrip, buildQuad, buildStrip, rodMatrix, toWireframe,
} from './meshes.js';
import { BALL_RADIUS } from './sim.js';

const FOG_COLOR = [0.6, 0.6, 1.0];
const SKIN = [0.9, 0.8, 0.4];
const SHOE = [0.1, 0.1, 0.5];
const BLACK = [0, 0, 0];
const NOSE = [0.9, 0.2, 0.2];
const DEG = Math.PI / 180;

// ---- shaders ----------------------------------------------------------------

const FRAG = `#version 300 es
precision highp float;
in vec3 vWorld;
in vec3 vNormal;
in vec2 vUV;
in vec3 vColor;
in float vDepth;
uniform sampler2D uTex;
uniform bool uUseTex;
uniform bool uFog;
uniform vec3 uCam;
uniform vec3 uLightPos;
out vec4 outColor;
void main() {
  vec3 n = normalize(vNormal);
  if (dot(n, uCam - vWorld) < 0.0) n = -n;               // two-sided lighting
  float diff = max(dot(n, normalize(uLightPos - vWorld)), 0.0);
  vec3 light = vec3(0.4) + vec3(0.9, 0.9, 0.8) * diff;
  vec3 base = vColor;
  if (uUseTex) base *= texture(uTex, vUV).rgb;
  vec3 c = clamp(base * light, 0.0, 1.0);
  if (uFog) c = mix(vec3(${FOG_COLOR.join(',')}), c, clamp((500.0 - vDepth) / 490.0, 0.0, 1.0));
  outColor = vec4(c, 1.0);
}`;

const MESH_VERT = `#version 300 es
layout(location=0) in vec3 aPos;
layout(location=1) in vec3 aNormal;
layout(location=2) in vec2 aUV;
layout(location=3) in mat4 iModel;
uniform mat4 uView;
uniform mat4 uProj;
uniform vec3 uTint;
out vec3 vWorld; out vec3 vNormal; out vec2 vUV; out vec3 vColor; out float vDepth;
void main() {
  vec4 w = iModel * vec4(aPos, 1.0);
  vWorld = w.xyz;
  vNormal = mat3(iModel) * aNormal;
  vUV = aUV;
  vColor = uTint;
  vec4 v = uView * w;
  vDepth = -v.z;
  gl_Position = uProj * v;
}`;

const ROD_VERT = `#version 300 es
layout(location=0) in vec3 aLocal;       // (cos, sin, kind)
layout(location=3) in mat4 iModel;
layout(location=7) in vec3 iColor;
layout(location=8) in vec2 iRL;          // radius, length
uniform mat4 uView;
uniform mat4 uProj;
out vec3 vWorld; out vec3 vNormal; out vec2 vUV; out vec3 vColor; out float vDepth;
void main() {
  float r = iRL.x, l = iRL.y;
  float kind = aLocal.z;
  vec3 p, n;
  if (kind < 0.5)      { p = vec3(aLocal.xy * r, 0.0);       n = vec3(aLocal.xy, -1.0); }
  else if (kind < 1.5) { p = vec3(aLocal.xy * r, l);         n = vec3(aLocal.xy,  1.0); }
  else if (kind < 2.5) { p = vec3(0.0, 0.0, -r * 0.5);       n = vec3(0.0, 0.0, -1.0); }
  else                 { p = vec3(0.0, 0.0, l + r * 0.5);    n = vec3(0.0, 0.0,  1.0); }
  vec4 w = iModel * vec4(p, 1.0);
  vWorld = w.xyz;
  vNormal = mat3(iModel) * n;
  vUV = vec2(0.0);
  vColor = iColor;
  vec4 v = uView * w;
  vDepth = -v.z;
  gl_Position = uProj * v;
}`;

function compile(gl, type, src) {
  const s = gl.createShader(type);
  gl.shaderSource(s, src);
  gl.compileShader(s);
  if (!gl.getShaderParameter(s, gl.COMPILE_STATUS)) throw new Error(gl.getShaderInfoLog(s) + '\n' + src);
  return s;
}

function program(gl, vs, fs) {
  const p = gl.createProgram();
  gl.attachShader(p, compile(gl, gl.VERTEX_SHADER, vs));
  gl.attachShader(p, compile(gl, gl.FRAGMENT_SHADER, fs));
  gl.linkProgram(p);
  if (!gl.getProgramParameter(p, gl.LINK_STATUS)) throw new Error(gl.getProgramInfoLog(p));
  const uniforms = {};
  const n = gl.getProgramParameter(p, gl.ACTIVE_UNIFORMS);
  for (let i = 0; i < n; i++) {
    const name = gl.getActiveUniform(p, i).name;
    uniforms[name] = gl.getUniformLocation(p, name);
  }
  return { p, u: uniforms };
}

function loadTexture(gl, url) {
  const tex = gl.createTexture();
  gl.bindTexture(gl.TEXTURE_2D, tex);
  gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGBA, 1, 1, 0, gl.RGBA, gl.UNSIGNED_BYTE, new Uint8Array([200, 200, 200, 255]));
  return new Promise((resolve, reject) => {
    const img = new Image();
    img.onload = () => {
      gl.bindTexture(gl.TEXTURE_2D, tex);
      gl.pixelStorei(gl.UNPACK_FLIP_Y_WEBGL, true);
      gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGBA, gl.RGBA, gl.UNSIGNED_BYTE, img);
      gl.generateMipmap(gl.TEXTURE_2D);
      gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MIN_FILTER, gl.LINEAR_MIPMAP_LINEAR);
      gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MAG_FILTER, gl.LINEAR);
      gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_S, gl.REPEAT);
      gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_T, gl.REPEAT);
      const aniso = gl.getExtension('EXT_texture_filter_anisotropic');
      if (aniso) gl.texParameterf(gl.TEXTURE_2D, aniso.TEXTURE_MAX_ANISOTROPY_EXT, 8);
      resolve(tex);
    };
    img.onerror = () => reject(new Error('failed to load ' + url));
    img.src = url;
  });
}

/**
 * A mesh drawn with per-instance data. `layout` is 'mesh' (pos, normal, uv +
 * mat4 per instance) or 'rod' (cos/sin/kind + mat4, colour, radius+length).
 */
class Instanced {
  constructor(gl, data, layout, instanceBuffer) {
    this.gl = gl;
    this.layout = layout;
    this.instanceBuffer = instanceBuffer;
    const vbo = gl.createBuffer();
    gl.bindBuffer(gl.ARRAY_BUFFER, vbo);
    gl.bufferData(gl.ARRAY_BUFFER, data.vertices, gl.STATIC_DRAW);
    this.solid = this._vao(vbo, data.indices);
    this.wire = this._vao(vbo, toWireframe(data.indices));
  }

  _vao(vbo, indices) {
    const gl = this.gl;
    const vao = gl.createVertexArray();
    gl.bindVertexArray(vao);
    gl.bindBuffer(gl.ARRAY_BUFFER, vbo);
    if (this.layout === 'mesh') {
      gl.enableVertexAttribArray(0); gl.vertexAttribPointer(0, 3, gl.FLOAT, false, 32, 0);
      gl.enableVertexAttribArray(1); gl.vertexAttribPointer(1, 3, gl.FLOAT, false, 32, 12);
      gl.enableVertexAttribArray(2); gl.vertexAttribPointer(2, 2, gl.FLOAT, false, 32, 24);
    } else {
      gl.enableVertexAttribArray(0); gl.vertexAttribPointer(0, 3, gl.FLOAT, false, 12, 0);
    }
    gl.bindBuffer(gl.ARRAY_BUFFER, this.instanceBuffer.buffer);
    const stride = this.instanceBuffer.stride * 4;
    for (let c = 0; c < 4; c++) {
      gl.enableVertexAttribArray(3 + c);
      gl.vertexAttribPointer(3 + c, 4, gl.FLOAT, false, stride, c * 16);
      gl.vertexAttribDivisor(3 + c, 1);
    }
    if (this.layout === 'rod') {
      gl.enableVertexAttribArray(7); gl.vertexAttribPointer(7, 3, gl.FLOAT, false, stride, 64); gl.vertexAttribDivisor(7, 1);
      gl.enableVertexAttribArray(8); gl.vertexAttribPointer(8, 2, gl.FLOAT, false, stride, 76); gl.vertexAttribDivisor(8, 1);
    }
    const ibo = gl.createBuffer();
    gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER, ibo);
    gl.bufferData(gl.ELEMENT_ARRAY_BUFFER, indices, gl.STATIC_DRAW);
    gl.bindVertexArray(null);
    return { vao, count: indices.length };
  }

  draw(instances, wireframe) {
    if (instances <= 0) return;
    const gl = this.gl;
    const m = wireframe ? this.wire : this.solid;
    gl.bindVertexArray(m.vao);
    gl.drawElementsInstanced(wireframe ? gl.LINES : gl.TRIANGLES, m.count, gl.UNSIGNED_SHORT, 0, instances);
  }
}

function instanceBuffer(gl, stride, maxInstances, data) {
  const buffer = gl.createBuffer();
  gl.bindBuffer(gl.ARRAY_BUFFER, buffer);
  if (data) gl.bufferData(gl.ARRAY_BUFFER, data, gl.STATIC_DRAW);
  else gl.bufferData(gl.ARRAY_BUFFER, maxInstances * stride * 4, gl.DYNAMIC_DRAW);
  return { buffer, stride };
}

// Player body parts: [from, to, radius] in the local frame of the joint they hang from.
function rodDef(from, to, r) {
  const { matrix, length } = rodMatrix(from, to);
  return { local: matrix, length, r };
}

const PART = {
  hip: rodDef([-0.2, 0, 0], [0.2, 0, 0], 0.2),
  femur: rodDef([0, 0, 0], [0, 0, -0.7], 0.1),
  lowLeg: rodDef([0, 0, 0], [0, 0, -0.5], 0.05),
  shoe: rodDef([0, 0.05, 0], [0, -0.2, 0], 0.07),
  torso: rodDef([0, 0, 0], [0, 0, 0.35], 0.3),
  axel: rodDef([-0.3, 0, 0], [0.3, 0, 0], 0.15),
  upArm: rodDef([0, 0, 0], [0, 0, -0.4], 0.07),
  lowArm: rodDef([0, 0, 0], [0, 0, -0.4], 0.05),
  head: rodDef([0, 0, 0], [0, 0, 0.18], 0.15),
  hair: rodDef([0, 0, 0], [0, 0, 0.01], 0.18),
  nose: rodDef([0, -0.16, 0], [0, -0.22, 0], 0.02),
};
const RODS_PER_PLAYER = 16;
const ROD_STRIDE = 21; // mat4 + rgb + radius + length
const MESH_STRIDE = 16;

export class Renderer {
  constructor(canvas) {
    const gl = canvas.getContext('webgl2', { antialias: true });
    if (!gl) throw new Error('WebGL2 is not available in this browser');
    this.gl = gl;
    this.canvas = canvas;
    this.meshProg = program(gl, MESH_VERT, FRAG);
    this.rodProg = program(gl, ROD_VERT, FRAG);
    this.view = mat4.create();
    this.proj = mat4.create();
    this.options = { wireframe: false, fog: true, texture: true };
    this.tex = {};
    this._m = mat4.create();
    this._t = mat4.create();
    this._j = [mat4.create(), mat4.create(), mat4.create(), mat4.create(), mat4.create()];
  }

  async init(world) {
    const gl = this.gl;
    const names = ['soccer', 'sand', 'martin', 'astrid', 'burn', 'leather1', 'face'];
    const exts = { sand: 'jpg', leather1: 'jpg' };
    await Promise.all(names.map(async n => {
      this.tex[n] = await loadTexture(gl, `assets/${n}.${exts[n] || 'png'}`);
    }));

    this.world = world;
    gl.enable(gl.DEPTH_TEST);
    gl.clearColor(...FOG_COLOR, 1);

    // Balls
    const ballBuf = instanceBuffer(gl, MESH_STRIDE, world.nBalls);
    this.ballData = new Float32Array(world.nBalls * MESH_STRIDE);
    this.ballBuf = ballBuf;
    const fb = buildFootball();
    this.ballWhite = new Instanced(gl, fb.white, 'mesh', ballBuf);
    this.ballBlack = new Instanced(gl, fb.black, 'mesh', ballBuf);

    // Players
    const np = world.players.length;
    this.rodBuf = instanceBuffer(gl, ROD_STRIDE, np * RODS_PER_PLAYER);
    this.rodData = new Float32Array(np * RODS_PER_PLAYER * ROD_STRIDE);
    this.playerRods = new Instanced(gl, buildRod(8), 'rod', this.rodBuf);
    this.faceBuf = instanceBuffer(gl, MESH_STRIDE, np);
    this.faceData = new Float32Array(np * MESH_STRIDE);
    this.faces = new Instanced(gl, buildFaceStrip(), 'mesh', this.faceBuf);

    this._initField();
  }

  _initField() {
    const gl = this.gl;
    const ident = instanceBuffer(gl, MESH_STRIDE, 1, new Float32Array(mat4.create()));
    const q = (corners, normal) => new Instanced(gl, buildQuad(corners, normal), 'mesh', ident);

    this.field = [
      // sand around everything
      { tex: 'sand', tint: [0.8, 0.8, 0.1], mesh: q([[-700, 550, -0.1, 0, 120], [-700, -550, -0.1, 0, 0], [700, 550, -0.1, 120, 120], [700, -550, -0.1, 120, 0]], [0, 0, 1]) },
      // grass pitch
      { tex: 'soccer', tint: [0.8, 0.8, 0.8], mesh: q([[-60, 45, 0, 0, 1], [-60, -45, 0, 0, 0], [60, 45, 0, 1, 1], [60, -45, 0, 1, 0]], [0, 0, 1]) },
      // advertising signs
      { tex: 'martin', tint: [0.8, 0.8, 0.8], mesh: q([[-12, 49, 10, 0, 0], [-12, 49, 30, 0, 1], [12, 49, 10, 1, 0], [12, 49, 30, 1, 1]], [0, -1, 0]) },
      { tex: 'astrid', tint: [0.8, 0.8, 0.8], mesh: q([[12, -49, 10, 1, 0], [12, -49, 30, 1, 1], [-12, -49, 10, 0, 0], [-12, -49, 30, 0, 1]], [0, 1, 0]) },
    ];
    // blue fence around the pitch
    const fencePts = [[-70, 55, 2], [-70, 55, -0.1], [70, 55, 2], [70, 55, -0.1], [70, -55, 2], [70, -55, -0.1],
      [-70, -55, 2], [-70, -55, -0.1], [-70, 55, 2], [-70, 55, -0.1]];
    this.field.push({ tex: null, tint: [0.1, 0.1, 1], mesh: new Instanced(gl, buildStrip(fencePts, [0, 0, 1]), 'mesh', ident) });

    // goals and corner posts: static rods
    const rods = [];
    const rod = (from, to, r) => rods.push({ from, to, r });
    const goal = (i) => {
      const gw = 5;
      rod([-59 * i, -gw, 0], [-59 * i, -gw, 3], 0.15);
      rod([-59 * i, gw, 0], [-59 * i, gw, 3], 0.15);
      rod([-59 * i, -gw, 3], [-59 * i, gw, 3], 0.15);
      rod([-59 * i, -gw, 3], [-61 * i, -gw, 2.5], 0.1);
      rod([-61 * i, gw, 2.5], [-59 * i, gw, 3], 0.1);
      rod([-61 * i, gw, 2.5], [-61 * i, -gw, 2.5], 0.1);
      rod([-61 * i, gw, 2.5], [-61.5 * i, gw, 0], 0.1);
      rod([-61 * i, -gw, 2.5], [-61.5 * i, -gw, 0], 0.1);
      rod([-61.5 * i, -gw, 0], [-61.5 * i, gw, 0], 0.1);
      rod([-61.5 * i, -gw, 0], [-59 * i, -gw, 0], 0.1);
      rod([-61.5 * i, gw, 0], [-59 * i, gw, 0], 0.1);
    };
    goal(1); goal(-1);
    rod([-10, 50, 0], [-10, 50, 10], 0.2);
    rod([10, 50, 0], [10, 50, 10], 0.2);
    rod([-10, -50, 0], [-10, -50, 10], 0.2);
    rod([10, -50, 0], [10, -50, 10], 0.2);

    const data = new Float32Array(rods.length * ROD_STRIDE);
    rods.forEach((r, k) => {
      const { matrix, length } = rodMatrix(r.from, r.to);
      const o = k * ROD_STRIDE;
      data.set(matrix, o);
      data.set([0.3, 0.3, 0.3, r.r, length], o + 16);
    });
    const buf = instanceBuffer(gl, ROD_STRIDE, rods.length, data);
    this.staticRods = new Instanced(gl, buildRod(8), 'rod', buf);
    this.staticRodCount = rods.length;
  }

  resize() {
    const dpr = Math.min(window.devicePixelRatio || 1, 2);
    const w = Math.floor(this.canvas.clientWidth * dpr);
    const h = Math.floor(this.canvas.clientHeight * dpr);
    if (this.canvas.width !== w || this.canvas.height !== h) {
      this.canvas.width = w;
      this.canvas.height = h;
    }
  }

  // ---- per-frame data ------------------------------------------------------
  _writeBalls(alpha) {
    const w = this.world, d = this.ballData;
    const { pos, prev, rot } = w;
    for (let i = 0; i < w.nBalls; i++) {
      const o = i * MESH_STRIDE, i3 = i * 3, i9 = i * 9;
      d[o] = rot[i9]; d[o + 1] = rot[i9 + 3]; d[o + 2] = rot[i9 + 6]; d[o + 3] = 0;
      d[o + 4] = rot[i9 + 1]; d[o + 5] = rot[i9 + 4]; d[o + 6] = rot[i9 + 7]; d[o + 7] = 0;
      d[o + 8] = rot[i9 + 2]; d[o + 9] = rot[i9 + 5]; d[o + 10] = rot[i9 + 8]; d[o + 11] = 0;
      d[o + 12] = prev[i3] + (pos[i3] - prev[i3]) * alpha;
      d[o + 13] = prev[i3 + 1] + (pos[i3 + 1] - prev[i3 + 1]) * alpha;
      d[o + 14] = prev[i3 + 2] + (pos[i3 + 2] - prev[i3 + 2]) * alpha;
      d[o + 15] = 1;
    }
  }

  _rod(k, parent, part, color) {
    mat4.multiply(this._t, parent, part.local);
    const o = k * ROD_STRIDE;
    this.rodData.set(this._t, o);
    this.rodData[o + 16] = color[0]; this.rodData[o + 17] = color[1]; this.rodData[o + 18] = color[2];
    this.rodData[o + 19] = part.r; this.rodData[o + 20] = part.length;
  }

  _writePlayers(alpha) {
    const players = this.world.players;
    const [root, joint, joint2, joint3, torso] = this._j;
    let k = 0;
    players.forEach((p, pi) => {
      const x = p.px + (p.x - p.px) * alpha;
      const y = p.py + (p.y - p.py) * alpha;
      const angle = Math.atan2(p.ty - y, p.tx - x) + Math.PI / 2;
      const shorts = p.color;

      mat4.identity(root);
      mat4.translate(root, x, y, 1.3 + 0.03 * Math.sin(p.phase * 2));
      mat4.rotateZ(root, angle);
      this._rod(k++, root, PART.hip, shorts);

      // legs
      for (const [side, fem, low, shoe] of [[-0.15, p.fem1, p.low1, p.shoe1], [0.15, p.fem2, p.low2, p.shoe2]]) {
        mat4.copy(joint, root);
        mat4.translate(joint, side, 0, 0);
        mat4.rotateX(joint, fem * DEG);
        this._rod(k++, joint, PART.femur, SKIN);
        mat4.translate(joint, 0, 0, -0.7);
        mat4.rotateX(joint, low * DEG);
        this._rod(k++, joint, PART.lowLeg, SKIN);
        mat4.translate(joint, 0, 0, -0.5);
        mat4.rotateX(joint, shoe * DEG);
        this._rod(k++, joint, PART.shoe, SHOE);
      }

      // torso, shoulders
      mat4.copy(torso, root);
      mat4.translate(torso, 0, 0, 0.25);
      this._rod(k++, torso, PART.torso, BLACK);
      mat4.translate(torso, 0, 0, 0.25);
      this._rod(k++, torso, PART.axel, BLACK);

      // arms
      for (const [side, swing, yaw] of [[-0.35, 45 * Math.sin(-p.phase), 15], [0.35, 45 * Math.sin(p.phase), -15]]) {
        mat4.copy(joint2, torso);
        mat4.translate(joint2, side, 0, 0);
        mat4.rotateX(joint2, swing * DEG);
        mat4.rotateY(joint2, yaw * DEG);
        this._rod(k++, joint2, PART.upArm, SKIN);
        mat4.translate(joint2, 0, 0, -0.4);
        mat4.rotateX(joint2, -80 * DEG);
        this._rod(k++, joint2, PART.lowArm, SKIN);
      }

      // head
      mat4.copy(joint3, torso);
      mat4.translate(joint3, 0, 0, 0.25);
      this._rod(k++, joint3, PART.head, SKIN);
      this.faceData.set(joint3, pi * MESH_STRIDE);
      mat4.translate(joint3, 0, 0, 0.21);
      this._rod(k++, joint3, PART.hair, BLACK);
      mat4.translate(joint3, 0, 0, -0.1);
      this._rod(k++, joint3, PART.nose, NOSE);
    });
  }

  // ---- drawing ---------------------------------------------------------------
  draw(pilot, alpha) {
    const gl = this.gl;
    this.resize();
    const { width, height } = this.canvas;
    gl.viewport(0, 0, width, height);
    gl.clear(gl.COLOR_BUFFER_BIT | gl.DEPTH_BUFFER_BIT);

    mat4.perspective(this.proj, 60 * DEG, width / height, 0.1, 3000);
    mat4.lookDir(this.view, pilot.pos, pilot.dir, pilot.up);

    this._writeBalls(alpha);
    this._writePlayers(alpha);
    gl.bindBuffer(gl.ARRAY_BUFFER, this.ballBuf.buffer);
    gl.bufferSubData(gl.ARRAY_BUFFER, 0, this.ballData);
    gl.bindBuffer(gl.ARRAY_BUFFER, this.rodBuf.buffer);
    gl.bufferSubData(gl.ARRAY_BUFFER, 0, this.rodData);
    gl.bindBuffer(gl.ARRAY_BUFFER, this.faceBuf.buffer);
    gl.bufferSubData(gl.ARRAY_BUFFER, 0, this.faceData);

    const wire = this.options.wireframe;
    const useTex = this.options.texture;

    // shared uniforms for both programs
    const setCommon = (prog) => {
      gl.useProgram(prog.p);
      gl.uniformMatrix4fv(prog.u.uView, false, this.view);
      gl.uniformMatrix4fv(prog.u.uProj, false, this.proj);
      gl.uniform3fv(prog.u.uCam, pilot.pos);
      gl.uniform3f(prog.u.uLightPos, 40, 40, 10);
      gl.uniform1i(prog.u.uFog, this.options.fog ? 1 : 0);
      gl.uniform1i(prog.u.uTex, 0);
    };

    const drawMesh = (inst, count, tex, tint) => {
      const u = this.meshProg.u;
      gl.uniform3fv(u.uTint, tint);
      gl.uniform1i(u.uUseTex, tex && useTex ? 1 : 0);
      gl.activeTexture(gl.TEXTURE0);
      gl.bindTexture(gl.TEXTURE_2D, tex ? this.tex[tex] : null);
      inst.draw(count, wire);
    };

    setCommon(this.meshProg);
    for (const f of this.field) drawMesh(f.mesh, 1, f.tex, f.tint);
    drawMesh(this.ballWhite, this.world.nBalls, 'burn', [0.8, 0.8, 0.8]);
    drawMesh(this.ballBlack, this.world.nBalls, 'leather1', [0.2, 0.2, 0.2]);
    drawMesh(this.faces, this.world.players.length, 'face', SKIN);

    setCommon(this.rodProg);
    gl.uniform1i(this.rodProg.u.uUseTex, 0);
    this.staticRods.draw(this.staticRodCount, wire);
    this.playerRods.draw(this.world.players.length * RODS_PER_PLAYER, wire);
  }
}

export { BALL_RADIUS };
