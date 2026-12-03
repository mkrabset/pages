import { World, STEP } from './sim.js';
import { Pilot } from './camera.js';
import { Renderer } from './renderer.js';

// ?balls=N&players=M override the defaults (handy on slow GPUs).
const params = new URLSearchParams(location.search);
const NUM_BALLS = Math.max(0, parseInt(params.get('balls') ?? '2000', 10));
const NUM_PLAYERS = Math.max(0, parseInt(params.get('players') ?? '200', 10));

function randomPosition() {
  return [Math.random() * 100 - 50, Math.random() * 100 - 50];
}

function buildWorld() {
  const world = new World();

  // One ball at the centre, then a spiral of balls dropped from 10 m
  // (the integer division i/20 is intentional: it is what the Java version did).
  const balls = [[0, 0, 2]];
  for (let i = 0; i < NUM_BALLS; i++) {
    const r = Math.floor(i / 20);
    balls.push([r * Math.sin(i) / 10, r * Math.cos(i) / 10, 10]);
  }
  world.initBalls(balls);

  for (let i = 0; i < NUM_PLAYERS; i++) {
    const [x, y] = randomPosition();
    const c = Math.floor(i / 4);
    world.addPlayer(x, y, [c / 256, (250 - c) / 256, c / 256]);
  }
  return world;
}

async function main() {
  const canvas = document.getElementById('gl');
  const hud = document.getElementById('hud');
  const status = document.getElementById('status');

  let renderer;
  try {
    renderer = new Renderer(canvas);
  } catch (e) {
    status.textContent = e.message;
    return;
  }

  const world = buildWorld();
  await renderer.init(world);
  status.remove();

  const pilot = new Pilot([-28.090666, 16.929398, 14.503402], [0.7510448, -0.4235228, -0.50651765], [0, 0, 1]);

  // ---- input ----
  let paused = false;
  const keyMap = {
    ArrowUp: 'up', ArrowDown: 'down', ArrowLeft: 'left', ArrowRight: 'right', a: 'acc', z: 'dec',
  };
  window.addEventListener('keydown', (e) => {
    if (e.ctrlKey || e.metaKey || e.altKey) return;
    const k = e.key.length === 1 ? e.key.toLowerCase() : e.key;
    if (keyMap[k]) { pilot.keys[keyMap[k]] = true; e.preventDefault(); return; }
    if (e.repeat) return;
    switch (k) {
      case ' ': paused = true; e.preventDefault(); break;
      case 'm': renderer.options.wireframe = !renderer.options.wireframe; break;
      case 'f': renderer.options.fog = !renderer.options.fog; break;
      case 't': renderer.options.texture = !renderer.options.texture; break;
      case 's': pilot.stop(); break;
      case 'h': hud.classList.toggle('hidden'); break;
      case 'i': console.log(`Pos: [${pilot.pos}], dir=[${pilot.dir}]`); break;
    }
  });
  window.addEventListener('keyup', (e) => {
    const k = e.key.length === 1 ? e.key.toLowerCase() : e.key;
    if (keyMap[k]) pilot.keys[keyMap[k]] = false;
    else if (k === ' ') paused = false;
  });
  window.addEventListener('blur', () => {
    for (const k in pilot.keys) pilot.keys[k] = false;
    paused = false;
  });

  // ---- main loop: fixed-step physics, interpolated rendering ----
  let last = performance.now();
  let acc = 0;
  let frames = 0, fpsTime = last, fps = 0;
  const fpsEl = document.getElementById('fps');

  function frame(now) {
    const dt = Math.min((now - last) / 1000, 0.1);
    last = now;

    if (!paused) {
      pilot.update(dt);
      acc += dt;
      let steps = 0;
      while (acc >= STEP && steps < 5) {
        world.step();
        acc -= STEP;
        steps++;
      }
      if (steps === 5) acc = 0;
    }
    renderer.draw(pilot, acc / STEP);

    frames++;
    if (now - fpsTime >= 500) {
      fps = Math.round(frames * 1000 / (now - fpsTime));
      frames = 0; fpsTime = now;
      fpsEl.textContent = `${fps} fps`;
    }
    requestAnimationFrame(frame);
  }
  requestAnimationFrame(frame);

  window.demo = { world, pilot, renderer }; // handy for poking around in the console
}

main().catch((e) => {
  console.error(e);
  const s = document.getElementById('status');
  if (s) s.textContent = 'Error: ' + e.message;
});
