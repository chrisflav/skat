// Runs the engine (skat.wasm, crates/skat-wasm) off the page's main thread, so that the bots
// can think without freezing the page. Messages: {id, req} -> {id, res} (res is the engine's
// JSON answer, or {error}). After loading, the worker posts {ready: true, net: bool}.

let engine = null;

const enc = new TextEncoder();
const dec = new TextDecoder();

function put(bytes) {
  const p = engine.wasm_alloc(bytes.length);
  new Uint8Array(engine.memory.buffer, p, bytes.length).set(bytes);
  return p;
}

function ask(req) {
  const bytes = enc.encode(JSON.stringify(req));
  const p = put(bytes);
  try {
    const r = engine.request(p, bytes.length);
    return JSON.parse(dec.decode(new Uint8Array(engine.memory.buffer, r, engine.answer_len())));
  } finally {
    engine.wasm_free(p, bytes.length);
  }
}

// the bundle's version (worker.js?v=HASH), passed on to the engine and the weights
const version = new URL(self.location.href).searchParams.get('v');
function asset(p) {
  const u = new URL(p, new URL('.', self.location.href));
  if (version && /^[0-9a-f]{1,64}$/.test(version)) u.searchParams.set('v', version);
  return u;
}

async function load() {
  const wasm = await fetch(asset('skat.wasm'));
  if (!wasm.ok) throw new Error(`skat.wasm: HTTP ${wasm.status}`);
  const { instance } = await WebAssembly.instantiate(await wasm.arrayBuffer(), {});
  engine = instance.exports;
  // the network of "stammtisch" is optional: without it the other bots still play
  let net = false;
  try {
    const w = await fetch(asset('stammtisch.bin'));
    if (w.ok) {
      const bytes = new Uint8Array(await w.arrayBuffer());
      const p = put(bytes);
      net = engine.load_net(p, bytes.length) === 0;
      engine.wasm_free(p, bytes.length);
    }
  } catch (e) {
    net = false;
  }
  return net;
}

const loaded = load();

self.onmessage = async (ev) => {
  const { id, req } = ev.data;
  let res;
  try {
    await loaded;
    res = ask(req);
  } catch (e) {
    // a trap leaves the instance unusable: the page offers a reload
    res = { error: String(e && e.message ? e.message : e), fatal: true };
  }
  self.postMessage({ id, res });
};

loaded.then(
  (net) => self.postMessage({ ready: true, net }),
  (e) => self.postMessage({ ready: false, error: String(e && e.message ? e.message : e) }),
);
