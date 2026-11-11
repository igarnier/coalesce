// Runs the compiled web UI spike (web/main.bc.js, js_of_ocaml + ocaml-vdom)
// under node, against a minimal DOM stub that records every mutation, with
// the sample tasks of web/index.html. Clicks "Complete" buttons through
// vdom's delegated event listener and checks that vdom patches the existing
// nodes in place: no node is created, moved or removed, and only the rows
// whose task changed are touched. Also checks the same-origin GET /api call,
// against a stub XMLHttpRequest.
//
// Usage: node dom_test.js INDEX_HTML MAIN_BC_JS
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

const [htmlPath, jsPath] = process.argv.slice(2);
const html = fs.readFileSync(htmlPath, 'utf8');
const sample = html.match(/<script type="application\/json" id="sample-tasks">([\s\S]*?)<\/script>/);
if (!sample) throw new Error('no #sample-tasks in ' + htmlPath);
// The server serves main.bc.js at /assets/main.js (lib/server/static.ml).
check(html.includes('<script src="/assets/main.js"></script>'), 'index.html loads /assets/main.js');

// ---------- Recording DOM stub ----------
// Nodes are wrapped in a Proxy that logs every property write (className,
// disabled, nodeValue, ...). Internal fields start with '_' and are not
// logged.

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
  getBoundingClientRect() { return { left: 0, top: 0, right: 0, bottom: 0, width: 0, height: 0 }; }
  get outerHTML() { return '<' + this._name.toLowerCase() + '>'; }
}

const animationFrames = [];
const timeouts = [];
const container = record(new Element('div'));
const sampleElement = { textContent: sample[1] };
const serverElement = { textContent: '' };
const requests = [];
globalThis.XMLHttpRequest = class {
  constructor() { this.readyState = 0; requests.push(this); }
  open(method, url) { this.method = method; this.url = url; this.readyState = 1; }
  setRequestHeader() {}
  send() { this.sent = true; }
};

globalThis.window = {
  requestAnimationFrame(f) { animationFrames.push(f); return animationFrames.length; },
  setTimeout(f) { timeouts.push(f); return timeouts.length; },
  getComputedStyle() { return {}; },
  innerHeight: 800,
};
globalThis.document = {
  createElement(tag) { created++; return record(new Element(tag)); },
  createElementNS(_ns, tag) { created++; return record(new Element(tag)); },
  createTextNode(text) { created++; return record(new Text(text)); },
  getElementById(id) { return { app: container, 'sample-tasks': sampleElement, server: serverElement }[id] || null; },
};

function flush() {
  for (let n = 0; animationFrames.length || timeouts.length; n++) {
    if (n > 100) throw new Error('flush: no fixpoint');
    animationFrames.splice(0).forEach((f) => f(0));
    timeouts.splice(0).forEach((f) => f());
  }
}

// ---------- Helpers ----------

function all(node, acc = []) {
  acc.push(node);
  node._children.forEach((c) => all(c, acc));
  return acc;
}
const rows = () => all(container).filter((n) => n._name === 'LI');
const row = (id) => rows().find((r) => r._attrs['data-id'] === id);
const within = (node, ancestor) => { for (; node; node = node._parent) if (node === ancestor) return true; return false; };
const byClass = (r, cls) => all(r).find((n) => n.className === cls);
const button = (id) => all(row(id)).find((n) => n._name === 'BUTTON');
const status = (id) => byClass(row(id), 'status').textContent;
const summary = () => byClass(container, 'summary').textContent;

function click(target) {
  const event = {
    type: 'click', target, clientX: 0, clientY: 0, pageX: 0, pageY: 0, buttons: 0,
    altKey: false, ctrlKey: false, shiftKey: false, preventDefault() {}, stopPropagation() {},
  };
  (container._listeners.click || []).forEach((f) => f(event));
}

// Click "Complete" on [id]; check that the DOM was patched in place and that
// only the rows [touched] (and the summary line) were written to.
function complete(id, touched) {
  const before = all(container);
  log = [];
  created = 0;
  click(button(id));
  flush();
  const after = all(container);
  check(created === 0, `complete ${id}: ${created} nodes created`);
  check(after.length === before.length && after.every((n, i) => n === before[i]),
        `complete ${id}: the DOM nodes are not the same objects`);
  const structural = log.filter((e) => e.op !== 'set' && e.op !== 'setAttribute' && e.op !== 'removeAttribute');
  check(structural.length === 0, `complete ${id}: structural mutations ${structural.map((e) => e.op)}`);
  const allowed = touched.map(row).concat([byClass(container, 'summary'), byClass(container, 'error')]);
  const stray = log.filter((e) => !allowed.some((r) => within(e.node, r)));
  check(stray.length === 0, `complete ${id}: writes outside the changed rows: ${JSON.stringify(stray.map((e) => [e.op, e.key, e.value]))}`);
  console.log(`complete ${id}: ${log.length} writes (${log.map((e) => e.key).join(', ')}), 0 nodes created`);
}

// ---------- Test ----------

require(path.resolve(jsPath));
flush();

const initial = all(container).length;
check(rows().length === 7, 'initial render: 7 rows');
check(container._listeners.click && container._listeners.click.length === 1, 'one delegated click listener');
check(summary() === '7 tasks, 1 closed', 'initial summary: ' + summary());
check(status('bbbb0002') === 'todo · blocked', 'b blocked: ' + status('bbbb0002'));
check(button('bbbb0002').disabled === true && button('dddd0004').disabled === false, 'buttons enabled iff ready');
console.log(`initial render: ${initial} nodes, ${rows().length} rows`);

complete('dddd0004', ['dddd0004']);
check(status('dddd0004') === 'done', 'd done: ' + status('dddd0004'));
check(row('dddd0004').className === 'task status-done', 'd row class: ' + row('dddd0004').className);
check(summary() === '7 tasks, 2 closed', 'summary after d: ' + summary());

// Completing a unblocks its dependents b and c: computed in the browser by coalesce.core.
complete('aaaa0001', ['aaaa0001', 'bbbb0002', 'cccc0003']);
check(status('aaaa0001') === 'done', 'a done: ' + status('aaaa0001'));
check(status('bbbb0002') === 'todo · ready' && status('cccc0003') === 'todo · ready', 'b and c ready');
check(button('bbbb0002').disabled === false, 'b button enabled');
check(status('eeee0005') === 'todo · blocked', 'e still blocked');

// e is blocked (its prerequisite p is not done) and its button disabled.
// Clicking it anyway (the stub ignores `disabled`) is rejected by
// coalesce.core: only the error line changes.
check(button('eeee0005').disabled === true, 'e button disabled');
complete('eeee0005', []);
const error = byClass(container, 'error').textContent;
check(error !== '', 'error shown');
check(status('eeee0005') === 'todo · blocked', 'e unchanged');
console.log('rejected: ' + error);

// Same-origin GET /api: the page shows the server's version.
check(requests.length === 1 && requests[0].method === 'GET' && requests[0].url === '/api' && requests[0].sent,
      'one GET /api request: ' + JSON.stringify(requests));
if (requests.length === 1) {
  Object.assign(requests[0], { readyState: 4, status: 200, responseText: '{"versions":["v1"],"server":"9.8.7"}' });
  requests[0].onreadystatechange();
  check(serverElement.textContent.includes('9.8.7'), 'server version shown: ' + serverElement.textContent);
  console.log('GET /api: ' + serverElement.textContent);
}

if (failures > 0) {
  console.error(`dom_test: ${failures} failure(s)`);
  process.exit(1);
}
console.log('dom_test: OK');
