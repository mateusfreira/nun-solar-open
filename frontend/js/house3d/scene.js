// Off-grid Start's 3D house (three.js), bundled on its own (assets/house3d.js)
// and loaded only by the page that shows it. The <og-house-3d> element (see
// js/islands/offgrid.js) calls `OgHouse3D.create(host)` and then `update(state)`
// whenever Elm changes its attributes:
//
//   { panels, batteries, sun (0..1), grid (true|false), pct (0..100), level }
//
// A sky with a real sun, a little house on a lawn with trees, panels that pop
// onto the roof (and onto ground racks once the roof is full), battery packs
// with breathing LEDs on the side wall, an inverter, the utility pole and its
// cable, and energy flowing from the panels to the batteries and the house.
import * as THREE from 'three';
import { OrbitControls } from 'three/examples/jsm/controls/OrbitControls.js';
import { RoundedBoxGeometry } from 'three/examples/jsm/geometries/RoundedBoxGeometry.js';
import { RoomEnvironment } from 'three/examples/jsm/environments/RoomEnvironment.js';

const HOUSE = { w: 8, d: 6, h: 3.2, roofRise: 2.4, overhang: 0.45 };
const PANEL = { w: 1.05, h: 1.7, gap: 0.08 };
const BATT = { w: 0.62, h: 0.95, d: 0.22, gap: 0.08 };
const ROOF_COLS = 6;
const ROOF_ROWS = 2;
const ROOF_MAX = ROOF_COLS * ROOF_ROWS;
const SHOWN_MAX = 40;
const BATT_MAX = 12;
const INV_MAX = 6;
const SPARKS = 9;
const RACK_TILT = 0.5;
const SKY = { top: '#3d8fe0', mid: '#8cc4f2', horizon: '#dcebf5' };

const easeOutBack = (t) => {
  const c1 = 1.70158;
  const c3 = c1 + 1;
  return 1 + c3 * Math.pow(t - 1, 3) + c1 * Math.pow(t - 1, 2);
};

function mat(color, opts = {}) {
  return new THREE.MeshStandardMaterial({ color, roughness: 0.8, metalness: 0, ...opts });
}

function shadowed(mesh, cast = true, receive = true) {
  mesh.castShadow = cast;
  mesh.receiveShadow = receive;
  return mesh;
}

/** A soft round texture for the energy particles and the sun glow. */
function glowTexture() {
  const c = document.createElement('canvas');
  c.width = c.height = 64;
  const g = c.getContext('2d');
  const grad = g.createRadialGradient(32, 32, 0, 32, 32, 32);
  grad.addColorStop(0, 'rgba(255,255,255,1)');
  grad.addColorStop(0.35, 'rgba(255,240,180,0.8)');
  grad.addColorStop(1, 'rgba(255,200,80,0)');
  g.fillStyle = grad;
  g.fillRect(0, 0, 64, 64);
  const t = new THREE.CanvasTexture(c);
  t.colorSpace = THREE.SRGBColorSpace;
  return t;
}

/** Grass with a little variation, drawn once. */
function grassTexture() {
  const c = document.createElement('canvas');
  c.width = c.height = 256;
  const g = c.getContext('2d');
  g.fillStyle = '#6e9a52';
  g.fillRect(0, 0, 256, 256);
  for (let i = 0; i < 3500; i++) {
    const v = 70 + Math.random() * 50;
    g.fillStyle = `rgba(${v - 10},${v + 40},${v - 35},${0.2 + Math.random() * 0.25})`;
    g.fillRect(Math.random() * 256, Math.random() * 256, 1 + Math.random() * 2, 2 + Math.random() * 3);
  }
  const t = new THREE.CanvasTexture(c);
  t.wrapS = t.wrapT = THREE.RepeatWrapping;
  t.repeat.set(40, 40);
  t.colorSpace = THREE.SRGBColorSpace;
  return t;
}

function buildHouse() {
  const g = new THREE.Group();
  const { w, d, h, roofRise, overhang } = HOUSE;

  // foundation + walls
  const base = shadowed(new THREE.Mesh(new THREE.BoxGeometry(w + 0.3, 0.3, d + 0.3), mat('#9a948c')), false, true);
  base.position.y = 0.15;
  g.add(base);
  const walls = shadowed(new THREE.Mesh(new THREE.BoxGeometry(w, h, d), mat('#f4ede1', { roughness: 0.92 })));
  walls.position.y = 0.3 + h / 2;
  g.add(walls);

  // gable ends (triangles) on the left and right
  const tri = new THREE.Shape();
  tri.moveTo(-d / 2, 0);
  tri.lineTo(d / 2, 0);
  tri.lineTo(0, roofRise);
  tri.closePath();
  const gableGeo = new THREE.ShapeGeometry(tri);
  for (const side of [-1, 1]) {
    const gable = shadowed(new THREE.Mesh(gableGeo, mat('#efe5d4', { side: THREE.DoubleSide })));
    gable.rotation.y = Math.PI / 2;
    gable.position.set((side * w) / 2, 0.3 + h, 0);
    g.add(gable);
  }

  // roof: two slabs meeting at the ridge (front slab faces +z, the sun side)
  const slope = Math.atan2(roofRise, d / 2);
  const slabLen = Math.hypot(roofRise, d / 2) + overhang;
  const roofMat = mat('#b5553a', { roughness: 0.7 });
  const slabs = [];
  for (const side of [1, -1]) {
    const slab = shadowed(new THREE.Mesh(new THREE.BoxGeometry(w + overhang * 2, 0.16, slabLen), roofMat));
    const pivot = new THREE.Group();
    pivot.position.set(0, 0.3 + h + roofRise, 0);
    pivot.rotation.x = side * slope;
    slab.position.set(0, 0, (side * slabLen) / 2 - (side * 0.02));
    pivot.add(slab);
    g.add(pivot);
    slabs.push(pivot);
  }
  // ridge cap
  const ridge = shadowed(new THREE.Mesh(new THREE.CylinderGeometry(0.12, 0.12, w + overhang * 2, 10), mat('#8f3f2a')));
  ridge.rotation.z = Math.PI / 2;
  ridge.position.y = 0.3 + h + roofRise + 0.02;
  g.add(ridge);

  // chimney on the back slab
  const chimney = shadowed(new THREE.Mesh(new THREE.BoxGeometry(0.7, 1.8, 0.7), mat('#a2553c')));
  chimney.position.set(w / 2 - 1.4, 0.3 + h + roofRise - 0.2, -1.2);
  g.add(chimney);

  // door, windows (glowing a little: someone is home), steps
  const front = d / 2 + 0.01;
  const door = shadowed(new THREE.Mesh(new THREE.BoxGeometry(1.1, 2.1, 0.08), mat('#6d4630', { roughness: 0.6 })));
  door.position.set(0, 0.3 + 1.05, front);
  g.add(door);
  const knob = new THREE.Mesh(new THREE.SphereGeometry(0.06, 10, 10), mat('#e7c36a', { metalness: 0.8, roughness: 0.3 }));
  knob.position.set(0.38, 0.3 + 1.05, front + 0.07);
  g.add(knob);
  const step = shadowed(new THREE.Mesh(new THREE.BoxGeometry(1.8, 0.18, 0.7), mat('#b8b1a6')));
  step.position.set(0, 0.09, front + 0.35);
  g.add(step);

  const glass = new THREE.MeshStandardMaterial({ color: '#ffd98a', emissive: '#ffb84d', emissiveIntensity: 0.55, roughness: 0.2 });
  const frameMat = mat('#ffffff', { roughness: 0.5 });
  for (const [x, z, ry] of [[-2.6, front, 0], [2.6, front, 0], [-w / 2 - 0.01, 0, -Math.PI / 2], [w / 2 + 0.01, 0.55, Math.PI / 2]]) {
    const win = new THREE.Group();
    win.add(new THREE.Mesh(new THREE.BoxGeometry(1.5, 1.2, 0.06), glass));
    const bar1 = new THREE.Mesh(new THREE.BoxGeometry(0.08, 1.2, 0.08), frameMat);
    const bar2 = new THREE.Mesh(new THREE.BoxGeometry(1.5, 0.08, 0.08), frameMat);
    const frame = new THREE.Mesh(new THREE.BoxGeometry(1.7, 1.4, 0.04), frameMat);
    frame.position.z = 0.0;
    win.add(bar1, bar2, frame);
    win.position.set(x, 0.3 + h * 0.58, z);
    win.rotation.y = ry;
    g.add(win);
  }

  return { group: g, slope, windows: glass, slabs };
}

function buildPanel(material, frameMat) {
  const p = new THREE.Group();
  const frame = shadowed(new THREE.Mesh(new THREE.BoxGeometry(PANEL.w, 0.05, PANEL.h), frameMat), true, false);
  const cells = new THREE.Mesh(new THREE.BoxGeometry(PANEL.w - 0.06, 0.055, PANEL.h - 0.06), material);
  cells.castShadow = true;
  p.add(frame, cells);
  return p;
}

/** Thin white lines on a dark blue: a solar cell grid, as a texture. */
function cellTexture() {
  const c = document.createElement('canvas');
  c.width = 128;
  c.height = 208;
  const g = c.getContext('2d');
  const grad = g.createLinearGradient(0, 0, 128, 208);
  grad.addColorStop(0, '#1d3d7a');
  grad.addColorStop(1, '#0d1f45');
  g.fillStyle = grad;
  g.fillRect(0, 0, 128, 208);
  g.strokeStyle = 'rgba(190,215,255,0.35)';
  g.lineWidth = 1.5;
  for (let x = 0; x <= 128; x += 21.3) { g.beginPath(); g.moveTo(x, 0); g.lineTo(x, 208); g.stroke(); }
  for (let y = 0; y <= 208; y += 20.8) { g.beginPath(); g.moveTo(0, y); g.lineTo(128, y); g.stroke(); }
  const t = new THREE.CanvasTexture(c);
  t.colorSpace = THREE.SRGBColorSpace;
  return t;
}

function buildTree(scale = 1) {
  const t = new THREE.Group();
  const trunk = shadowed(new THREE.Mesh(new THREE.CylinderGeometry(0.15, 0.22, 1.4, 8), mat('#7a5537')));
  trunk.position.y = 0.7;
  t.add(trunk);
  const leaf = mat('#3f8a3a', { roughness: 0.9, flatShading: true });
  [[0, 2.0, 1.1], [0.35, 2.6, 0.8], [-0.3, 2.7, 0.7], [0, 3.2, 0.6]].forEach(([x, y, r]) => {
    const ball = shadowed(new THREE.Mesh(new THREE.IcosahedronGeometry(r, 0), leaf));
    ball.position.set(x, y, (Math.random() - 0.5) * 0.4);
    t.add(ball);
  });
  t.scale.setScalar(scale);
  return t;
}

function buildPole() {
  const g = new THREE.Group();
  const wood = mat('#7b5a3e');
  const post = shadowed(new THREE.Mesh(new THREE.CylinderGeometry(0.14, 0.18, 7, 10), wood));
  post.position.y = 3.5;
  const arm = shadowed(new THREE.Mesh(new THREE.BoxGeometry(2, 0.14, 0.14), wood));
  arm.position.y = 6.6;
  g.add(post, arm);
  for (const x of [-0.8, 0.8]) {
    const ins = new THREE.Mesh(new THREE.CylinderGeometry(0.06, 0.06, 0.22, 8), mat('#cfe3f2', { roughness: 0.2 }));
    ins.position.set(x, 6.8, 0);
    g.add(ins);
  }
  return g;
}

function buildBattery() {
  const g = new THREE.Group();
  const body = shadowed(new THREE.Mesh(new RoundedBoxGeometry(BATT.w, BATT.h, BATT.d, 3, 0.05), mat('#2f3742', { roughness: 0.45, metalness: 0.25 })));
  g.add(body);
  const led = new THREE.Mesh(
    new THREE.BoxGeometry(BATT.w * 0.55, 0.05, 0.02),
    new THREE.MeshStandardMaterial({ color: '#22c55e', emissive: '#22ff77', emissiveIntensity: 1.2 }),
  );
  led.position.set(0, BATT.h * 0.3, BATT.d / 2 + 0.005);
  g.add(led);
  const logo = new THREE.Mesh(new THREE.BoxGeometry(BATT.w * 0.35, 0.02, 0.02), mat('#cbd5e1'));
  logo.position.set(0, -BATT.h * 0.25, BATT.d / 2 + 0.005);
  g.add(logo);
  g.userData.led = led.material;
  return g;
}

export function create(host) {
  const renderer = new THREE.WebGLRenderer({ antialias: true, alpha: false, powerPreference: 'low-power' });
  renderer.setPixelRatio(Math.min(window.devicePixelRatio || 1, 2));
  renderer.shadowMap.enabled = true;
  renderer.shadowMap.type = THREE.PCFShadowMap;
  renderer.toneMapping = THREE.NeutralToneMapping;
  renderer.toneMappingExposure = 1;
  renderer.outputColorSpace = THREE.SRGBColorSpace;
  renderer.domElement.style.display = 'block';
  renderer.domElement.style.width = '100%';
  renderer.domElement.style.height = '100%';
  host.appendChild(renderer.domElement);

  const scene = new THREE.Scene();
  const pmrem = new THREE.PMREMGenerator(renderer);
  const envTex = pmrem.fromScene(new RoomEnvironment(), 0.04).texture;
  pmrem.dispose();
  scene.environment = envTex;
  scene.environmentIntensity = 0.35;
  scene.fog = new THREE.Fog(SKY.horizon, 50, 150);
  const camera = new THREE.PerspectiveCamera(38, 1.5, 0.1, 500);
  camera.position.set(14.5, 8.6, 18.5);

  const controls = new OrbitControls(camera, renderer.domElement);
  controls.target.set(0.6, 3.0, 0);
  controls.enableDamping = true;
  controls.dampingFactor = 0.08;
  controls.enablePan = false;
  controls.minDistance = 11;
  controls.maxDistance = 42;
  controls.minPolarAngle = 0.35;
  controls.maxPolarAngle = 1.38;
  const reduced = window.matchMedia?.('(prefers-reduced-motion: reduce)').matches;
  controls.autoRotate = !reduced;
  controls.autoRotateSpeed = 0.45;
  let idleTimer = 0;
  controls.addEventListener('start', () => { controls.autoRotate = false; clearTimeout(idleTimer); wake(); });
  controls.addEventListener('change', () => wake());
  // a few seconds after the user lets go, it starts turning again
  controls.addEventListener('end', () => {
    clearTimeout(idleTimer);
    if (!reduced) idleTimer = setTimeout(() => { controls.autoRotate = true; wake(); }, 6000);
  });

  // sky: a dome, deep blue up high to a pale haze at the horizon (the fog's colour,
  // so the lawn melts into it)
  const skyGeo = new THREE.SphereGeometry(420, 32, 16);
  const skyTop = new THREE.Color(SKY.top);
  const skyMid = new THREE.Color(SKY.mid);
  const skyLow = new THREE.Color(SKY.horizon);
  const skyCols = [];
  const pos = skyGeo.attributes.position;
  const c = new THREE.Color();
  for (let i = 0; i < pos.count; i++) {
    const h = Math.max(0, pos.getY(i) / 420);
    if (h < 0.18) c.copy(skyLow).lerp(skyMid, h / 0.18);
    else c.copy(skyMid).lerp(skyTop, Math.min(1, (h - 0.18) / 0.6));
    skyCols.push(c.r, c.g, c.b);
  }
  skyGeo.setAttribute('color', new THREE.Float32BufferAttribute(skyCols, 3));
  const sky = new THREE.Mesh(skyGeo, new THREE.MeshBasicMaterial({ vertexColors: true, side: THREE.BackSide, fog: false, depthWrite: false }));
  scene.add(sky);

  const hemi = new THREE.HemisphereLight('#dbeeff', '#5b7347', 0.85);
  scene.add(hemi);
  const sunLight = new THREE.DirectionalLight('#fff1d6', 3.2);
  sunLight.castShadow = true;
  sunLight.shadow.mapSize.set(2048, 2048);
  sunLight.shadow.camera.left = -22;
  sunLight.shadow.camera.right = 22;
  sunLight.shadow.camera.top = 22;
  sunLight.shadow.camera.bottom = -22;
  sunLight.shadow.camera.near = 1;
  sunLight.shadow.camera.far = 90;
  sunLight.shadow.bias = -0.0004;
  sunLight.shadow.normalBias = 0.02;
  scene.add(sunLight, sunLight.target);

  const glow = glowTexture();
  const sunSprite = new THREE.Sprite(new THREE.SpriteMaterial({ map: glow, color: '#ffe9a8', transparent: true, depthWrite: false, fog: false }));
  sunSprite.scale.setScalar(26);
  scene.add(sunSprite);

  // ground
  const ground = new THREE.Mesh(new THREE.CircleGeometry(220, 64), new THREE.MeshStandardMaterial({ map: grassTexture(), roughness: 1 }));
  ground.rotation.x = -Math.PI / 2;
  ground.receiveShadow = true;
  scene.add(ground);
  const path = new THREE.Mesh(new THREE.PlaneGeometry(1.6, 9), mat('#cdbf9f', { roughness: 1, polygonOffset: true, polygonOffsetFactor: -2, polygonOffsetUnits: -2 }));
  path.rotation.x = -Math.PI / 2;
  path.position.set(0, 0.02, HOUSE.d / 2 + 5);
  path.receiveShadow = true;
  scene.add(path);

  // house
  const house = buildHouse();
  scene.add(house.group);

  // trees and bushes around
  [[-12, -5, 1.2], [-14, 6, 1], [15, -11, 1.3], [17, 4, 0.9], [-7, -12, 1.1], [5, -13, 1], [-3, -15, 1.25]].forEach(([x, z, s]) => {
    const t = buildTree(s);
    t.position.set(x, 0, z);
    scene.add(t);
  });
  const bushMat = mat('#4a9a45', { flatShading: true, roughness: 0.9 });
  [[-4.6, 3.6], [-3.6, 3.9], [4.4, 3.7], [3.4, 4.0]].forEach(([x, z]) => {
    const b = shadowed(new THREE.Mesh(new THREE.IcosahedronGeometry(0.55, 0), bushMat));
    b.position.set(x, 0.45, z);
    scene.add(b);
  });

  // utility pole + cable to the house
  const pole = buildPole();
  pole.position.set(-9.5, 0, 0.5);
  scene.add(pole);
  const cableEnd = new THREE.Vector3(-HOUSE.w / 2, 0.3 + HOUSE.h - 0.2, 1.6);
  const cableStart = new THREE.Vector3(-8.7, 6.8, 0.5);
  const cableMid = cableStart.clone().lerp(cableEnd, 0.5).add(new THREE.Vector3(0, -1.2, 0));
  const cableCurve = new THREE.QuadraticBezierCurve3(cableStart, cableMid, cableEnd);
  const cableMat = mat('#1f2937', { roughness: 0.6, transparent: true });
  const cable = new THREE.Mesh(new THREE.TubeGeometry(cableCurve, 40, 0.035, 6), cableMat);
  cable.castShadow = true;
  scene.add(cable);
  const meter = shadowed(new THREE.Mesh(new RoundedBoxGeometry(0.5, 0.7, 0.2, 2, 0.04), mat('#d6dbe1', { roughness: 0.4 })));
  meter.rotation.y = -Math.PI / 2;
  meter.position.set(-HOUSE.w / 2 - 0.1, 1.6, 1.5);
  scene.add(meter);
  const poleMats = [];
  pole.traverse((o) => { if (o.material) { o.material = o.material.clone(); o.material.transparent = true; poleMats.push(o.material); } });

  // inverters on the right wall, one box per unit: two columns by the front
  // corner (upper, then lower row), then under the window
  const invGeo = new RoundedBoxGeometry(0.7, 0.95, 0.25, 3, 0.06);
  const invMat = mat('#f8fafc', { roughness: 0.3 });
  const invScreenGeo = new THREE.BoxGeometry(0.38, 0.2, 0.02);
  const invScreenMat = new THREE.MeshStandardMaterial({ color: '#0f172a', emissive: '#38bdf8', emissiveIntensity: 0.6 });
  const invSlots = [[2.2, 2.58], [2.2, 1.82], [0.95, 2.58], [0.95, 1.82], [0.92, 0.95], [0.92, 0.15]]
    .map(([y, z]) => new THREE.Vector3(HOUSE.w / 2 + 0.14, y, z));
  const inverters = [];
  const inverter = { position: invSlots[0] };

  // panels: the front roof slab first, then racks on the lawn
  const panelMat = new THREE.MeshPhysicalMaterial({ map: cellTexture(), roughness: 0.18, metalness: 0.35, clearcoat: 1, clearcoatRoughness: 0.08, envMapIntensity: 1 });
  const frameMat = mat('#c8ced6', { metalness: 0.8, roughness: 0.35 });
  const roofPivot = new THREE.Group();
  roofPivot.position.set(0, 0.3 + HOUSE.h + HOUSE.roofRise, 0);
  roofPivot.rotation.x = house.slope;
  scene.add(roofPivot);
  const panelSlots = [];
  for (let r = 0; r < ROOF_ROWS; r++) {
    for (let c = 0; c < ROOF_COLS; c++) {
      const x = (c - (ROOF_COLS - 1) / 2) * (PANEL.w + PANEL.gap);
      const z = 0.55 + PANEL.h / 2 + r * (PANEL.h + PANEL.gap);
      panelSlots.push({ parent: roofPivot, pos: new THREE.Vector3(x, 0.15, z), rotX: 0 });
    }
  }
  // ground racks right of the house: rows of 7 going back in z, tilted to the sun
  const rackCols = 7;
  for (let i = 0; panelSlots.length < SHOWN_MAX; i++) {
    const row = Math.floor(i / rackCols);
    const col = i % rackCols;
    panelSlots.push({ parent: scene, pos: new THREE.Vector3(HOUSE.w / 2 + 2.6 + col * (PANEL.w + 0.1), 1.0, 1.2 - row * 2.3), rotX: RACK_TILT });
  }
  const panels = [];

  // batteries: on the right wall, in columns of three
  const battSlots = [];
  for (let i = 0; i < BATT_MAX; i++) {
    const col = Math.floor(i / 3);
    const row = i % 3;
    battSlots.push(new THREE.Vector3(HOUSE.w / 2 + 0.13, 0.3 + 0.1 + BATT.h / 2 + row * (BATT.h + 0.06), -0.68 - col * (BATT.w + 0.04)));
  }
  const batteries = [];

  // a power station (battery + inverter + solar charger in one box): a rounded
  // grey box on the ground by the right wall, with a lit screen and handles
  const station = new THREE.Group();
  {
    const body = shadowed(new THREE.Mesh(new RoundedBoxGeometry(0.75, 0.6, 1.05, 4, 0.1), mat('#9ca3af', { roughness: 0.45, metalness: 0.15 })));
    body.position.y = 0.3;
    station.add(body);
    const face = new THREE.Mesh(new THREE.BoxGeometry(0.02, 0.18, 0.34), new THREE.MeshStandardMaterial({ color: '#0f172a', emissive: '#22d3ee', emissiveIntensity: 0.8 }));
    face.position.set(0.385, 0.4, 0.18);
    station.add(face);
    const handleMat = mat('#374151', { roughness: 0.5 });
    for (const z of [-0.42, 0.42]) {
      const h = shadowed(new THREE.Mesh(new THREE.BoxGeometry(0.5, 0.06, 0.06), handleMat));
      h.position.set(0, 0.63, z);
      station.add(h);
    }
  }
  station.position.set(HOUSE.w / 2 + 0.75, 0, -0.9);
  station.visible = false;
  station.userData.born = 0;
  scene.add(station);

  // energy particles: panels → inverter → batteries / house
  const sparkMat = new THREE.SpriteMaterial({ map: glow, color: '#ffc93d', transparent: true, opacity: 0.85, depthWrite: false, blending: THREE.AdditiveBlending });
  const sparks = [];
  for (let i = 0; i < SPARKS; i++) {
    const sp = new THREE.Sprite(sparkMat);
    sp.scale.setScalar(0.32);
    sp.visible = false;
    sp.userData.t = i / SPARKS;
    scene.add(sp);
    sparks.push(sp);
  }
  let flowCurve = null;

  const state = { panels: 0, batteries: 0, station: false, sun: 0.75, grid: true, pct: 0 };

  function placeSun() {
    const elevation = THREE.MathUtils.lerp(14, 58, state.sun);
    const azimuth = -35;
    const phi = THREE.MathUtils.degToRad(90 - elevation);
    const theta = THREE.MathUtils.degToRad(azimuth);
    const dir = new THREE.Vector3().setFromSphericalCoords(1, phi, theta);
    sunLight.position.copy(dir.clone().multiplyScalar(40));
    sunLight.intensity = 1.5 + 1.3 * state.sun;
    sunSprite.position.copy(dir.clone().multiplyScalar(160));
    house.windows.emissiveIntensity = 0.3 + 0.7 * (1 - state.sun);
  }

  function syncPanels() {
    const want = Math.min(state.panels, SHOWN_MAX);
    while (panels.length < want) {
      const slot = panelSlots[panels.length];
      const p = buildPanel(panelMat, frameMat);
      p.position.copy(slot.pos);
      p.rotation.x = slot.rotX;
      p.scale.setScalar(0.0001);
      p.userData.born = performance.now() + (panels.length % 6) * 45;
      if (slot.parent === scene) {
        // a little rack under ground panels
        // legs, in the panel's frame: short at the low (front) end, long at the back
        for (const [z, len] of [[PANEL.h / 2 - 0.15, 0.62], [-PANEL.h / 2 + 0.15, 1.35]]) {
          for (const x of [-PANEL.w / 2 + 0.12, PANEL.w / 2 - 0.12]) {
            const leg = shadowed(new THREE.Mesh(new THREE.BoxGeometry(0.05, len, 0.05), frameMat));
            leg.rotation.x = -RACK_TILT;
            const down = new THREE.Vector3(0, -1, 0).applyAxisAngle(new THREE.Vector3(1, 0, 0), -RACK_TILT);
            leg.position.set(x, 0, z).addScaledVector(down, len / 2);
            p.add(leg);
          }
        }
      }
      slot.parent.add(p);
      panels.push(p);
    }
    while (panels.length > want) {
      const p = panels.pop();
      p.parent.remove(p);
      p.traverse((o) => { if (o.geometry) o.geometry.dispose(); });
    }
    host.dataset.panelsShown = String(panels.length);
  }

  function syncBatteries() {
    const want = Math.min(state.batteries, BATT_MAX);
    while (batteries.length < want) {
      const b = buildBattery();
      b.position.copy(battSlots[batteries.length]);
      b.rotation.y = Math.PI / 2;
      b.scale.setScalar(0.0001);
      b.userData.born = performance.now();
      scene.add(b);
      batteries.push(b);
    }
    while (batteries.length > want) {
      const b = batteries.pop();
      scene.remove(b);
      b.traverse((o) => { o.geometry?.dispose(); o.material?.dispose?.(); });
    }
    host.dataset.batteriesShown = String(batteries.length);
  }

  function syncInverters() {
    const auto = state.panels + state.batteries > 0 ? 1 : 0;
    const want = Math.min(state.inverters == null || state.inverters < 0 ? auto : state.inverters, INV_MAX);
    while (inverters.length < want) {
      const box = shadowed(new THREE.Mesh(invGeo, invMat));
      const screen = new THREE.Mesh(invScreenGeo, invScreenMat);
      screen.position.set(0, 0.2, 0.13);
      box.add(screen);
      box.rotation.y = Math.PI / 2;
      box.position.copy(invSlots[inverters.length]);
      box.scale.setScalar(0.0001);
      box.userData.born = performance.now() + inverters.length * 90;
      scene.add(box);
      inverters.push(box);
    }
    while (inverters.length > want) scene.remove(inverters.pop());
    host.dataset.invertersShown = String(inverters.length);
  }

  function syncStation() {
    const on = !!state.station;
    if (on && !station.visible) { station.scale.setScalar(0.0001); station.userData.born = performance.now(); }
    station.visible = on;
    host.dataset.stationShown = on ? '1' : '0';
  }

  function syncFlow() {
    const on = state.panels > 0;
    if (!on) { flowCurve = null; sparks.forEach((s) => { s.visible = false; }); return; }
    const start = state.panels > ROOF_MAX ? new THREE.Vector3(HOUSE.w / 2 + 2.6, 1.3, 1.2) : new THREE.Vector3(0, 0.3 + HOUSE.h + 1.0, HOUSE.d / 2 - 0.4);
    const inv = state.station ? station.position.clone().add(new THREE.Vector3(0.2, 1.2, 0.4)) : inverter.position.clone().add(new THREE.Vector3(0.25, 0, 0));
    const end = state.station ? station.position.clone().add(new THREE.Vector3(0.1, 0.5, 0)) : state.batteries > 0 ? battSlots[0].clone().add(new THREE.Vector3(0.3, 0.4, 0)) : new THREE.Vector3(HOUSE.w / 2 - 1, 2, HOUSE.d / 2);
    flowCurve = new THREE.CatmullRomCurve3([start, new THREE.Vector3(HOUSE.w / 2 + 0.8, 0.3 + HOUSE.h + 0.4, HOUSE.d / 2 - 0.6), inv, end]);
  }

  function syncGrid() {
    const op = state.grid ? 1 : 0.18;
    cableMat.opacity = op;
    poleMats.forEach((m) => { m.opacity = op; });
    cable.visible = state.grid;
  }

  function update(next) {
    Object.assign(state, next);
    placeSun();
    syncPanels();
    syncBatteries();
    syncInverters();
    syncStation();
    syncFlow();
    syncGrid();
    wake();
  }

  // resize to the host; narrower boxes pull the camera back so the house fits
  const baseOffset = camera.position.clone().sub(controls.target);
  let lastAspect = 0;
  function resize() {
    const w = host.clientWidth || 600;
    const h = host.clientHeight || 400;
    renderer.setSize(w, h, false);
    const aspect = w / h;
    camera.aspect = aspect;
    camera.fov = 38;
    camera.updateProjectionMatrix();
    if (Math.abs(aspect - lastAspect) > 0.01) {
      lastAspect = aspect;
      const fit = Math.max(1, 1.3 / aspect);
      const dir = camera.position.clone().sub(controls.target).normalize();
      camera.position.copy(controls.target).addScaledVector(dir, baseOffset.length() * fit);
      controls.maxDistance = Math.max(42, baseOffset.length() * fit * 1.4);
    }
    wake();
  }
  const ro = new ResizeObserver(resize);
  ro.observe(host);

  // render only while visible, and only while something moves: the turning
  // camera, a panel or battery popping in, the energy sparks, the battery LEDs
  // (with reduced motion none of those run, so the loop goes idle)
  let visible = true;
  const io = new IntersectionObserver((es) => { visible = es.some((e) => e.isIntersecting); if (visible) wake(); });
  io.observe(host);
  let raf = 0;
  let disposed = false;
  function wake() { if (!raf && !disposed && visible) raf = requestAnimationFrame(frame); }
  function frame(now) {
    raf = 0;
    if (disposed || !visible) return;
    let moving = controls.update();
    moving = moving || controls.autoRotate;
    for (const p of panels) {
      const t = Math.min(1, Math.max(0, (now - p.userData.born) / 450));
      p.scale.setScalar(Math.max(0.0001, easeOutBack(t)));
      if (t < 1) moving = true;
    }
    for (const b of batteries) {
      const t = Math.min(1, Math.max(0, (now - b.userData.born) / 450));
      b.scale.setScalar(Math.max(0.0001, easeOutBack(t)));
      if (t < 1) moving = true;
      b.userData.led.emissiveIntensity = reduced ? 1 : 0.7 + 0.6 * (0.5 + 0.5 * Math.sin(now / 600 + b.position.z));
    }
    if (batteries.length && !reduced) moving = true;
    for (const v of inverters) {
      const t = Math.min(1, Math.max(0, (now - v.userData.born) / 450));
      v.scale.setScalar(Math.max(0.0001, easeOutBack(t)));
      if (t < 1) moving = true;
    }
    if (station.visible) {
      const t = Math.min(1, Math.max(0, (now - station.userData.born) / 450));
      station.scale.setScalar(Math.max(0.0001, easeOutBack(t)));
      if (t < 1) moving = true;
    }
    if (flowCurve) {
      for (const sp of sparks) {
        if (!reduced) sp.userData.t = (sp.userData.t + 0.0035 * (0.6 + state.sun)) % 1;
        sp.position.copy(flowCurve.getPointAt(sp.userData.t));
        sp.visible = true;
      }
      if (!reduced) moving = true;
    }
    renderer.render(scene, camera);
    host.dataset.frames = String((Number(host.dataset.frames) || 0) + 1);
    if (moving) wake();
  }

  resize();
  update({});
  return {
    update,
    dispose() {
      disposed = true;
      cancelAnimationFrame(raf);
      clearTimeout(idleTimer);
      ro.disconnect();
      io.disconnect();
      controls.dispose();
      scene.traverse((o) => {
        o.geometry?.dispose?.();
        const m = o.material;
        (Array.isArray(m) ? m : m ? [m] : []).forEach((x) => { x.map?.dispose?.(); x.dispose?.(); });
      });
      envTex.dispose();
      renderer.dispose();
      renderer.forceContextLoss();
      renderer.domElement.remove();
    },
  };
}

window.OgHouse3D = { create };
