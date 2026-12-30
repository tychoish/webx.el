import assert from 'node:assert/strict';
import {test} from 'node:test';
import {createPopupMenu} from '../../assets/dist/popup-menu.mjs';

class Node {
  constructor(doc, tag = 'div') {
    this.ownerDocument = doc;
    this.tagName = tag;
    this.attrs = {};
    this.listeners = new Map();
    this.children = [];
    this.parentNode = null;
    this.open = false;
  }
  setAttribute(k, v) { this.attrs[k] = String(v); }
  getAttribute(k) { return this.attrs[k] ?? null; }
  removeAttribute(k) { delete this.attrs[k]; }
  addEventListener(k, f) {
    if (!this.listeners.has(k)) this.listeners.set(k, new Set());
    this.listeners.get(k).add(f);
  }
  removeEventListener(k, f) { this.listeners.get(k)?.delete(f); }
  emit(k, event = {}) {
    const e = {
      key: '',
      target: this,
      defaultPrevented: false,
      preventDefault() { this.defaultPrevented = true; },
      ...event,
    };
    for (const f of [...(this.listeners.get(k) || [])]) f(e);
    return e;
  }
  append(...nodes) {
    for (const node of nodes) node.parentNode = this;
    this.children.push(...nodes);
  }
  contains(node) {
    if (!node) return false;
    if (node === this) return true;
    return this.children.some(child => child.contains(node));
  }
  matches(selector) {
    if (selector === 'summary') return this.tagName === 'summary';
    const match = selector.match(/^\[([^=\]]+)(?:=([^\]]+))?\]$/);
    if (!match) return false;
    return match[2]
      ? this.getAttribute(match[1]) === match[2]
      : this.getAttribute(match[1]) !== null;
  }
  closest(selector) {
    return this.matches(selector) ? this : this.parentNode?.closest(selector) || null;
  }
  focus() { this.ownerDocument.activeElement = this; }
  querySelector(s) { return this.querySelectorAll(s)[0] || null; }
  querySelectorAll(s) {
    const all = this.children.flatMap(n => [n, ...n.querySelectorAll('*')]);
    if (s === '*') return all;
    return all.filter(n => n.matches(s));
  }
}

function makeFixture() {
  const doc = new Node(null, 'document');
  doc.ownerDocument = doc;
  doc.activeElement = null;
  const root = new Node(doc, 'details');
  const summary = new Node(doc, 'summary');
  const list = new Node(doc, 'ul');
  const items = ['alpha', 'beta', 'gamma'].map(value => {
    const li = new Node(doc, 'li');
    const btn = new Node(doc, 'button');
    btn.setAttribute('role', 'menuitem');
    btn.setAttribute('data-value', value);
    li.append(btn);
    list.append(li);
    return btn;
  });
  const outside = new Node(doc, 'div');
  root.append(summary, list);
  doc.append(root, outside);
  return {doc, root, summary, items, outside};
}

test('popup menu supports Escape to close and returns focus to summary', () => {
  const {doc, root, summary, items} = makeFixture();
  const menu = createPopupMenu({root, document: doc});
  root.open = true;
  root.setAttribute('open', '');
  items[0].focus();
  const event = root.emit('keydown', {key: 'Escape'});
  assert.strictEqual(event.defaultPrevented, true);
  assert.strictEqual(root.open, false);
  assert.strictEqual(root.getAttribute('open'), null);
  assert.strictEqual(doc.activeElement, summary);
  menu.destroy();
});

test('popup menu closes on click outside without stealing focus', () => {
  const {doc, root, outside} = makeFixture();
  const menu = createPopupMenu({root, document: doc});
  root.open = true;
  outside.focus();
  doc.emit('click', {target: outside});
  assert.strictEqual(root.open, false);
  assert.strictEqual(doc.activeElement, outside);
  menu.destroy();
});

test('popup menu supports ArrowDown, ArrowUp, Home, and End navigation', () => {
  const {doc, root, summary, items} = makeFixture();
  const menu = createPopupMenu({root, document: doc});
  summary.focus();
  root.emit('keydown', {key: 'ArrowDown'});
  assert.strictEqual(root.open, true);
  assert.strictEqual(doc.activeElement, items[0]);
  root.emit('keydown', {key: 'ArrowDown'});
  assert.strictEqual(doc.activeElement, items[1]);
  root.emit('keydown', {key: 'End'});
  assert.strictEqual(doc.activeElement, items[2]);
  root.emit('keydown', {key: 'ArrowDown'});
  assert.strictEqual(doc.activeElement, items[0]);
  root.emit('keydown', {key: 'ArrowUp'});
  assert.strictEqual(doc.activeElement, items[2]);
  root.emit('keydown', {key: 'Home'});
  assert.strictEqual(doc.activeElement, items[0]);
  menu.destroy();
});

test('popup menu calls onSelect and destroy removes listeners', () => {
  const {doc, root, items} = makeFixture();
  const selected = [];
  const menu = createPopupMenu({
    root,
    document: doc,
    onSelect: (value, item) => selected.push([value, item]),
  });
  root.open = true;
  root.emit('click', {target: items[1]});
  assert.strictEqual(root.open, false);
  assert.deepStrictEqual(selected, [['beta', items[1]]]);

  root.open = true;
  menu.destroy();
  root.emit('keydown', {key: 'Escape'});
  assert.strictEqual(root.open, true);
  root.emit('click', {target: items[0]});
  assert.strictEqual(selected.length, 1);
});
