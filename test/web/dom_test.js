// Runs the compiled web UI (web/main.bc.js, js_of_ocaml + ocaml-vdom) under
// node, against a minimal DOM stub that records every mutation, a stub
// fetch() answering like the server (API v1) with the sample tasks, a stub
// localStorage, a stub location.hash, timers, and a stub streaming body for
// the live-updates stream (GET /api/v1/events). Drives the UI through vdom's
// delegated event listeners (input, submit, click, change) and checks the
// requests it sends and that vdom patches the DOM in place: when a task
// changes on the server and the tree is refetched (Reload, or a revision
// event on the stream), only that task's row is written to.
//
// Usage: node dom_test.js SAMPLE_TASKS_JSON INDEX_HTML MAIN_BC_JS
'use strict';
const fs = require('fs');
const path = require('path');

let failures = 0;
function check(cond, what) {
  if (!cond) {
    failures++;
    console.error('FAIL: ' + what);
  }
}

const [samplePath, htmlPath, jsPath] = process.argv.slice(2);
const sampleTasks = JSON.parse(fs.readFileSync(samplePath, 'utf8'));
const html = fs.readFileSync(htmlPath, 'utf8');
// The server serves main.bc.js at /assets/main.js (lib/server/static.ml).
check(html.includes('<script src="/assets/main.js"></script>'), 'index.html loads /assets/main.js');
check(html.includes('<div id="app">'), 'index.html has #app');

// ---------- Recording DOM stub ----------
// Nodes are wrapped in a Proxy that logs every property write (className,
// disabled, nodeValue, value, ...). Internal fields start with '_' and are
// not logged.

let log = [];
let created = 0;

function record(raw) {
  return new Proxy(raw, {
    set(target, key, value, receiver) {
      if (typeof key !== 'string' || !key.startsWith('_')) log.push({ op: 'set', node: receiver, key, value });
      target[key] = value;
      return true;
    },
  });
}

class Node {
  constructor(nodeType, nodeName) {
    this._type = nodeType;
    this._name = nodeName;
    this._parent = null;
    this._children = [];
  }
  get nodeType() { return this._type; }
  get nodeName() { return this._name; }
  get parentNode() { return this._parent; }
  get childNodes() { return this._children.slice(); }
  get firstChild() { return this._children[0] || null; }
  get nextSibling() {
    if (!this._parent) return null;
    const s = this._parent._children;
    return s[s.indexOf(this) + 1] || null;
  }
  _detach(c) {
    if (c._parent) {
      const s = c._parent._children;
      s.splice(s.indexOf(c), 1);
      c._parent = null;
    }
  }
  appendChild(c) { return this.insertBefore(c, null); }
  insertBefore(c, ref) {
    log.push({ op: 'insertBefore', node: this });
    this._detach(c);
    const i = ref ? this._children.indexOf(ref) : this._children.length;
    if (i < 0) throw new Error('insertBefore: not a child');
    this._children.splice(i, 0, c);
    c._parent = this;
    return c;
  }
  removeChild(c) {
    log.push({ op: 'removeChild', node: this });
    if (c._parent !== this) throw new Error('removeChild: not a child');
    this._detach(c);
    return c;
  }
  replaceChild(n, old) {
    log.push({ op: 'replaceChild', node: this });
    const i = this._children.indexOf(old);
    if (i < 0) throw new Error('replaceChild: not a child');
    this._detach(n);
    this._children[i] = n;
    n._parent = this;
    old._parent = null;
    return old;
  }
  remove() { if (this._parent) this._parent.removeChild(this); }
  get textContent() {
    return this._type === 3 ? this.nodeValue : this._children.map((c) => c.textContent).join('');
  }
}

class Text extends Node {
  constructor(text) { super(3, '#text'); this.nodeValue = text; }
}

class Element extends Node {
  constructor(tag) {
    super(1, tag.toUpperCase());
    this._attrs = {};
    this._listeners = {};
    this.style = { setProperty() {} };
  }
  setAttribute(k, v) { log.push({ op: 'setAttribute', node: this, key: k, value: v }); this._attrs[k] = String(v); }
  removeAttribute(k) { log.push({ op: 'removeAttribute', node: this, key: k }); delete this._attrs[k]; }
  getAttribute(k) { return k in this._attrs ? this._attrs[k] : null; }
  addEventListener(type, f) { (this._listeners[type] = this._listeners[type] || []).push(f); }
  removeEventListener(type, f) {
    const l = this._listeners[type] || [];
    if (l.includes(f)) l.splice(l.indexOf(f), 1);
  }
  focus() {}
  blur() {}
  getBoundingClientRect() { return { left: 0, top: 0, right: 0, bottom: 0, width: 0, height: 0 }; }
  get outerHTML() { return '<' + this._name.toLowerCase() + '>'; }
}

// ---------- Browser stubs: timers, storage, location, fetch ----------

const animationFrames = [];
const timeouts = []; // [f, ms]: settle() runs the short ones, advance() all
const container = record(new Element('div'));
container.appendChild(new Text('Loading coalesce…'));
const windowListeners = {};
const storage = new Map();
let hash = '';
const requests = [];

// The fake server: API v1 over the sample tasks of project "demo".
const server = {
  tasks: JSON.parse(JSON.stringify(sampleTasks)),
  token: 'tok',
  timeline: [{ type: 'entry', entry: { author: 'agent-1', at: '2026-11-11T10:00:00Z', kind: 'note', body: 'Spike works.' } }],
  inbox: [],
};
function respond(method, url, init) {
  const auth = init.headers && init.headers.Authorization;
  if (auth !== 'Bearer ' + server.token)
    return [401, { error: { code: 'unauthenticated', message: 'unknown token' } }];
  const u = new URL(url, 'http://localhost');
  const p = u.pathname;
  if (method === 'GET' && p === '/api/v1/whoami')
    return [200, { handle: 'ilias', kind: 'human', display_name: 'Ilias', disabled: false, server_admin: true }];
  if (method === 'GET' && p === '/api/v1/projects') return [200, [{ id: 'demo', name: 'Demo', role: 'admin' }]];
  if (method === 'GET' && p === '/api/v1/projects/demo/tasks') {
    const readiness = u.searchParams.get('readiness'), owner = u.searchParams.get('owner');
    const waitingOn = u.searchParams.get('waiting_on');
    return [200, server.tasks.filter((t) => (!readiness || t.readiness === readiness) && (!owner || t.owner === owner)
      && (!waitingOn || (t.waiting && t.waiting.on.includes(waitingOn))))];
  }
  if (method === 'GET' && p === '/api/v1/inbox') return [200, server.inbox];
  if (method === 'POST' && p === '/api/v1/inbox/ack') {
    const b = JSON.parse(init.body);
    const before = server.inbox.length;
    server.inbox = b.all ? [] : server.inbox.filter((n) => !b.ids.includes(n.id));
    return [200, { acked: before - server.inbox.length }];
  }
  const task = (id) => server.tasks.find((t) => t.id === id);
  if (method === 'GET' && p === '/api/v1/projects/demo/tasks/aaaa0001/context')
    return [200, {
      task: task('aaaa0001'), ancestors: [task('pppp0000')], prerequisites: [task('ffff0006')],
      dependents: [task('bbbb0002'), task('cccc0003')], children: [],
      timeline: server.timeline, artifacts: [{ path: 'notes.md' }],
    }];
  if (method === 'PATCH' && p === '/api/v1/projects/demo/tasks/aaaa0001') {
    const patch = JSON.parse(init.body);
    if (init.headers['If-Match'] !== '"' + task('aaaa0001').etag + '"')
      return [412, { error: { code: 'precondition_failed', message: 'etag mismatch', details: { etag: task('aaaa0001').etag } } }];
    Object.assign(task('aaaa0001'), patch, { etag: 'e2' });
    return [200, { revision: 'r2', task: task('aaaa0001') }];
  }
  if (method === 'POST' && p === '/api/v1/projects/demo/tasks/aaaa0001/claim')
    return [409, { error: { code: 'conflict', message: 'aaaa0001 is in progress by agent-1', details: { reason: 'steal_required', owner: 'agent-1' } } }];
  if (method === 'POST' && p === '/api/v1/projects/demo/tasks/aaaa0001/entries') {
    const e = JSON.parse(init.body);
    server.timeline.push({ type: 'entry', entry: { author: 'ilias', at: '2026-11-11T19:00:00Z', kind: e.kind, body: e.body } });
    return [200, { revision: 'r3' }];
  }
  return [404, { error: { code: 'not_found', message: 'no route ' + method + ' ' + p } }];
}

// Live-updates streams: a body whose reader yields what the test pushes.
const streams = [];
function eventStream(init) {
  const queue = [];
  let waiting = null;
  const s = {
    ended: false, aborted: false,
    push(text) {
      const chunk = { done: false, value: new TextEncoder().encode(text) };
      if (waiting) { const w = waiting; waiting = null; w.resolve(chunk); } else queue.push(chunk);
    },
    end() {
      s.ended = true;
      if (waiting) { const w = waiting; waiting = null; w.resolve({ done: true }); }
    },
  };
  init.signal.addEventListener('abort', () => {
    s.aborted = true;
    if (waiting) { const w = waiting; waiting = null; w.reject(new Error('aborted')); }
  });
  const reader = {
    read() {
      if (queue.length) return Promise.resolve(queue.shift());
      if (s.ended) return Promise.resolve({ done: true });
      return new Promise((resolve, reject) => { waiting = { resolve, reject }; });
    },
  };
  streams.push(s);
  return { status: 200, body: { getReader: () => reader } };
}
const sse = (event, data) => `event: ${event}\ndata: ${JSON.stringify(data)}\n\n`;

let inflight = 0;
function fetchStub(url, init) {
  const method = init.method || 'GET';
  requests.push({ method, url, init });
  if (url === '/api/v1/events' && init.headers.Authorization === 'Bearer ' + server.token)
    return Promise.resolve(eventStream(init));
  inflight++;
  const [status, body] = respond(method, url, init);
  return new Promise((resolve) => {
    setImmediate(() => {
      inflight--;
      resolve({ status, text: () => Promise.resolve(JSON.stringify(body)) });
    });
  });
}

globalThis.window = {
  requestAnimationFrame(f) { animationFrames.push(f); return animationFrames.length; },
  setTimeout(f, ms) { timeouts.push([f, ms || 0]); return timeouts.length; },
  clearTimeout() {},
  getComputedStyle() { return {}; },
  innerHeight: 800,
  localStorage: {
    getItem(k) { return storage.has(k) ? storage.get(k) : null; },
    setItem(k, v) { storage.set(k, String(v)); },
    removeItem(k) { storage.delete(k); },
  },
  location: {
    origin: 'http://coalesce.test',
    get hash() { return hash; },
    set hash(h) {
      if (!h.startsWith('#')) h = '#' + h;
      if (h === hash) return;
      hash = h;
      timeouts.push([() => (windowListeners.hashchange || []).forEach((f) => f({ type: 'hashchange' })), 0]);
    },
  },
  addEventListener(type, f) { (windowListeners[type] = windowListeners[type] || []).push(f); },
  fetch: fetchStub,
};
globalThis.document = {
  createElement(tag) { created++; return record(new Element(tag)); },
  createElementNS(_ns, tag) { created++; return record(new Element(tag)); },
  createTextNode(text) { created++; return record(new Text(text)); },
  getElementById(id) { return id === 'app' ? container : null; },
};

// Run timers (those under [upTo] ms), animation frames and promise
// callbacks until nothing is left.
async function settle(upTo = 500) {
  const due = () => timeouts.filter(([, ms]) => ms <= upTo);
  for (let n = 0; ; n++) {
    if (n > 200) throw new Error('settle: no fixpoint');
    await new Promise((r) => setImmediate(r));
    if (!animationFrames.length && !due().length && inflight === 0) {
      await new Promise((r) => setImmediate(r));
      if (!animationFrames.length && !due().length && inflight === 0) return;
    }
    animationFrames.splice(0).forEach((f) => f(0));
    const run = due();
    run.forEach((t) => timeouts.splice(timeouts.indexOf(t), 1));
    run.forEach(([f]) => f());
  }
}
const pendingDelays = () => timeouts.map(([, ms]) => ms);

// ---------- Helpers ----------

function all(node, acc = []) {
  acc.push(node);
  node._children.forEach((c) => all(c, acc));
  return acc;
}
const hasClass = (n, cls) => typeof n.className === 'string' && n.className.split(' ').includes(cls);
const find = (cls, root = container) => all(root).find((n) => hasClass(n, cls));
const rows = () => all(container).filter((n) => n._name === 'LI');
const row = (id) => rows().find((r) => r._attrs['data-id'] === id);
const rowIds = () => rows().map((r) => r._attrs['data-id']);
const within = (node, ancestor) => { for (; node; node = node._parent) if (node === ancestor) return true; return false; };

function dispatch(type, target, extra = {}) {
  const event = {
    type, target, clientX: 0, clientY: 0, pageX: 0, pageY: 0, buttons: 0, which: 0,
    altKey: false, ctrlKey: false, shiftKey: false, preventDefault() { this.defaultPrevented = true; }, stopPropagation() {},
    ...extra,
  };
  (container._listeners[type] || []).forEach((f) => f(event));
  return event;
}
const click = (target) => dispatch('click', target);
function setValue(type, target, value) {
  target._value = value;
  target.value = value;
  return dispatch(type, target);
}

// Run [action]; check that the DOM was patched in place (no node created,
// moved or removed) and that only nodes under [allowed] were written to.
async function inPlace(what, allowed, action) {
  const before = all(container);
  log = [];
  created = 0;
  await action();
  await settle();
  const after = all(container);
  check(created === 0, `${what}: ${created} nodes created`);
  check(after.length === before.length && after.every((n, i) => n === before[i]), `${what}: the DOM nodes are not the same objects`);
  const structural = log.filter((e) => e.op !== 'set' && e.op !== 'setAttribute' && e.op !== 'removeAttribute');
  check(structural.length === 0, `${what}: structural mutations ${structural.map((e) => e.op)}`);
  const stray = log.filter((e) => !allowed.some((r) => within(e.node, r)));
  check(stray.length === 0, `${what}: writes outside ${allowed.length} allowed nodes: ${JSON.stringify(stray.map((e) => [e.node._name, e.op, e.key, e.value]))}`);
  console.log(`${what}: ${log.length} writes (${log.map((e) => e.key).join(', ')}), 0 nodes created`);
}

// ---------- Test ----------

async function main() {
  require(path.resolve(jsPath));
  await settle();

  // 1. No token stored: the session is asked for (none: 401), then the
  //    login form; the token form is behind a link.
  check(!container.textContent.includes('Loading coalesce'), 'placeholder removed');
  check(find('login-handle') && find('login-password'), 'login form shown');
  check(requests.length === 1 && requests[0].url === '/api/v1/session', 'only the session asked for: ' + requests.map((r) => r.url));
  click(find('use-token'));
  await settle();
  const input = find('token-input');
  check(input && input._name === 'INPUT', 'token input shown');

  // 2. Sign in: type the token, submit the form.
  setValue('input', input, ' tok ');
  const form = all(container).find((n) => n._name === 'FORM');
  const submit = dispatch('submit', form);
  check(submit.defaultPrevented, 'submit: default prevented (no page reload)');
  await settle();
  check(storage.get('coalesce.token') === 'tok', 'token stored: ' + storage.get('coalesce.token'));
  const who = requests.find((r) => r.url === '/api/v1/whoami');
  check(who && who.init.headers.Authorization === 'Bearer tok', 'whoami sent with the bearer token');
  check(who && who.init.credentials === 'same-origin', 'credentials: same-origin');
  check(find('project-entry') && find('project-entry').textContent.startsWith('Demo'), 'home: the project list');
  check(find('me') && find('me').textContent.startsWith('ilias'), 'signed in as ilias');
  window.location.hash = '#/p/demo';
  await settle();
  check(storage.get('coalesce.project') === 'demo', 'project remembered');
  console.log('requests: ' + requests.map((r) => r.method + ' ' + r.url).join(', '));

  // 3. The tree: open tasks, children under their parent.
  check(JSON.stringify(rowIds()) === JSON.stringify(['pppp0000', 'aaaa0001', 'bbbb0002', 'cccc0003', 'dddd0004', 'eeee0005']),
        'tree rows: ' + rowIds());
  check(find('summary').textContent === '6 of 7 tasks match', 'summary: ' + find('summary').textContent);
  const badges = (id) => all(row(id)).filter((n) => hasClass(n, 'badge')).map((n) => n.textContent).join(' ');
  check(badges('aaaa0001') === 'in progress ready', 'a badges: ' + badges('aaaa0001'));
  check(badges('bbbb0002') === 'todo blocked', 'b badges: ' + badges('bbbb0002'));
  check(badges('pppp0000') === 'in progress', 'p badges: ' + badges('pppp0000'));
  const link = all(row('dddd0004')).find((n) => n._name === 'A');
  check(link && link._attrs.href === '#/p/demo/tasks/dddd0004', 'row links to the task page');

  // 4. A task changes on the server; Reload refetches the tree: only its
  // row (and nothing else) is written to.
  const d = server.tasks.find((t) => t.id === 'dddd0004');
  d.title = 'Write the user guide, v2';
  d.status = 'in_progress';
  d.effective_status = 'in_progress';
  const reload = find('reload');
  await inPlace('reload with one task changed', [row('dddd0004')], () => click(reload));
  check(row('dddd0004').textContent.includes('v2'), 'd title updated');
  check(badges('dddd0004') === 'in progress ready', 'd badges: ' + badges('dddd0004'));

  // 5. Collapse p: its children go, the other rows stay the same nodes.
  const kept = ['pppp0000', 'dddd0004', 'eeee0005'].map(row);
  click(find('toggle', row('pppp0000')));
  await settle();
  check(JSON.stringify(rowIds()) === JSON.stringify(['pppp0000', 'dddd0004', 'eeee0005']), 'collapsed: ' + rowIds());
  check(kept.every((r, i) => r === rows()[i]), 'collapse: remaining rows are the same nodes');
  click(find('toggle', row('pppp0000')));
  await settle();
  check(rows().length === 6, 'expanded again');

  // 6. Filters: owner claude keeps b and c, with their parent dimmed.
  setValue('change', all(find('filter-owner')).find((n) => n._name === 'SELECT'), 'claude');
  await settle();
  check(JSON.stringify(rowIds()) === JSON.stringify(['pppp0000', 'bbbb0002', 'cccc0003']), 'owner filter: ' + rowIds());
  check(hasClass(row('pppp0000'), 'dim'), 'parent dimmed');
  setValue('input', find('filter-text'), 'tree');
  await settle();
  check(JSON.stringify(rowIds()) === JSON.stringify(['pppp0000', 'cccc0003']), 'text filter: ' + rowIds());

  // 7. Back to the home route: the project list; then the project again.
  window.location.hash = '#/';
  await settle();
  check(find('project-entry'), 'home: the project list');
  window.location.hash = '#/p/demo';
  await settle();

  // 8. The task page: follow a row's link.
  click(all(find('filters')).find((n) => n._name === 'BUTTON' && n.textContent === 'Reset'));
  await settle();
  window.location.hash = all(row('aaaa0001')).find((n) => n._name === 'A')._attrs.href;
  await settle();
  check(find('task-title') && find('task-title').textContent === 'Spike: ocaml-vdom', 'task page title');
  check(all(container).filter((n) => hasClass(n, 'task-line')).length === 3, 'prerequisite and dependents listed');
  const buttonText = (t) => all(container).find((n) => n._name === 'BUTTON' && n.textContent === t);
  // Claim is refused (agent-1 has it in progress): the 409 reason is shown.
  check(buttonText('Steal') && !buttonText('Start'), 'actions: Steal, no Start');
  click(buttonText('Steal'));
  await settle();
  const claim = requests.find((r) => r.url.endsWith('/claim'));
  check(claim && claim.method === 'POST' && claim.url.endsWith('/claim') && JSON.parse(claim.init.body).steal === true,
        'steal sends a claim with steal: ' + (claim && claim.url));
  // (The stub server refuses every claim.)
  check(find('error') && find('error').textContent.includes('steal_required'), 'conflict shown: ' + (find('error') && find('error').textContent));

  // Edit the title: PATCH with If-Match, then the page shows the new title.
  click(buttonText('Edit'));
  await settle();
  setValue('input', all(container).find((n) => n._name === 'INPUT' && hasClass(n, 'edit-title')), 'Spike, renamed');
  dispatch('submit', all(container).find((n) => n._name === 'FORM' && hasClass(n, 'edit')));
  await settle();
  const patch = requests.find((r) => r.init.method === 'PATCH');
  check(patch && patch.init.headers['If-Match'] === '"sample"', 'PATCH with If-Match');
  check(patch && patch.init.body === '{"title":"Spike, renamed"}', 'PATCH body: ' + (patch && patch.init.body));
  check(find('task-title').textContent === 'Spike, renamed', 'new title shown: ' + find('task-title').textContent);
  check(!all(container).some((n) => n._name === 'FORM' && hasClass(n, 'edit')), 'edit form closed');

  // Post a message: it appears in the timeline, the composer is emptied.
  const composer = find('composer-body');
  setValue('input', composer, 'Hello @agent-1');
  dispatch('submit', all(container).find((n) => n._name === 'FORM' && hasClass(n, 'composer')));
  await settle();
  const post = requests.find((r) => r.init.method === 'POST' && r.url.endsWith('/entries'));
  check(post && post.init.body === '{"kind":"message","body":"Hello @agent-1"}', 'POST entry: ' + (post && post.init.body));
  check(container.textContent.includes('Hello @agent-1'), 'message in the timeline');
  check(composer.value === '', 'composer emptied: ' + JSON.stringify(composer.value));

  // 9. Live updates: the stream was opened at sign-in, with the token.
  check(streams.length === 1, 'one live stream: ' + streams.length);
  const live = requests.find((r) => r.url === '/api/v1/events');
  check(live && live.init.headers.Authorization === 'Bearer tok' && live.init.headers.Accept === 'text/event-stream',
        'stream request with the bearer token');
  let stream = streams[0];
  stream.push(sse('hello', { projects: [{ project: 'demo', revision: 'r1' }] }));
  await settle();
  check(find('live') && find('live').textContent === '● live', 'live indicator: ' + (find('live') && find('live').textContent));
  check(requests.some((r) => r.url === '/api/v1/inbox'), 'hello: inbox fetched');
  // A notification, split across chunks: the inbox count appears.
  const n1 = { id: 'r2-0', project: 'demo', revision: 'r2', at: '2026-11-11T12:00:00Z', kind: 'task_ready', message: 'bbbb0002 is ready', task: 'bbbb0002' };
  server.inbox.push(n1);
  const text = sse('notification', n1);
  stream.push(text.slice(0, 20));
  stream.push(text.slice(20));
  await settle();
  check(find('count') && find('count').textContent === '1', 'unread count: ' + (find('count') && find('count').textContent));

  // A revision of demo: the tree on screen is refetched, and only the
  // changed row is written to.
  window.location.hash = '#/p/demo';
  await settle();
  check(rows().length === 6, 'tree again: ' + rows().length);
  const e = server.tasks.find((t) => t.id === 'eeee0005');
  e.title = 'Release v1, live';
  const fetches = requests.length;
  await inPlace('revision event', [row('eeee0005')], async () => {
    stream.push(': keep-alive\n\n');
    stream.push(sse('revision', { project: 'demo', revision: 'r3', actor: 'claude', tasks: ['eeee0005'], project_changed: false }));
  });
  check(row('eeee0005').textContent.includes('live'), 'e title updated live');
  // One refetch of the tree, and of the questions waiting on ilias.
  check(requests.slice(fetches).map((r) => r.url).join() === '/api/v1/projects/demo/tasks,/api/v1/projects/demo/tasks?waiting_on=ilias',
    'one refetch: ' + requests.slice(fetches).map((r) => r.url));

  // The inbox: the notification, linked to its task; mark it read.
  window.location.hash = '#/inbox';
  await settle();
  const notes = all(container).filter((n) => hasClass(n, 'notification'));
  check(notes.length === 1, 'one notification: ' + notes.length);
  check(all(notes[0]).some((n) => n._name === 'A' && n._attrs.href === '#/p/demo/tasks/bbbb0002'), 'notification links to its task');
  click(all(notes[0]).find((n) => hasClass(n, 'ack')));
  await settle();
  const ack = requests.find((r) => r.url === '/api/v1/inbox/ack');
  check(ack && ack.init.body === '{"ids":["r2-0"]}', 'ack: ' + (ack && ack.init.body));
  check(!find('notification') && !find('count'), 'inbox emptied');

  // The ready view: the caller's ready tasks.
  window.location.hash = '#/p/demo/ready';
  await settle();
  check(requests.some((r) => r.url === '/api/v1/projects/demo/tasks?readiness=ready&owner=ilias'), 'ready request');
  check(JSON.stringify(rowIds()) === JSON.stringify(['dddd0004']), 'ready rows: ' + rowIds());

  // The stream ends: offline, then a new stream after the backoff delay.
  stream.end();
  await settle();
  check(find('live').textContent === 'offline, retrying in 1 s', 'offline: ' + find('live').textContent);
  check(pendingDelays().includes(1000), 'reconnect timer: ' + pendingDelays());
  await settle(1000);
  check(streams.length === 2, 'reconnected: ' + streams.length);
  stream = streams[1];
  stream.push(sse('hello', { projects: [{ project: 'demo', revision: 'r3' }] }));
  await settle();
  check(find('live').textContent === '● live', 'live again');

  // 10. Sign out: the token is forgotten, the stream closed.
  const signOut = all(find('me')).find((n) => n._name === 'BUTTON');
  click(signOut);
  await settle();
  check(!storage.has('coalesce.token'), 'token removed on sign out');
  check(find('login-handle'), 'login form again');
  check(stream.aborted, 'stream closed on sign-out');

  if (failures > 0) {
    console.error(`dom_test: ${failures} failure(s)`);
    process.exit(1);
  }
  console.log('dom_test: OK');
}

main().catch((e) => {
  console.error(e);
  process.exit(1);
});
