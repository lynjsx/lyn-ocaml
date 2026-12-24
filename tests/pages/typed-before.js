// Runs the cases of tests/test_typed_before.mjs, in jsdom, which has a browser's own rules for inputs: a served page in
// which a visitor typed or chose something before the page's scripts ran. They are lyn-php's (tests/js/typed-before.js
// there), where some blocks build the server's inputs again; here both, a plain one (keep-...) and one with markup in
// its markup (deep-...), keep them.
//
//   node tests/pages/typed-before.js <page.html>
'use strict';
const assert = require('node:assert');
const { JSDOM, VirtualConsole } = require('jsdom');
const html = require('node:fs').readFileSync(process.argv[2], 'utf8');

const none = { $: 'None' }, some = value => ({ $: 'Some', a: [value] }); // an option, as the browser has it

const SAVED = {
  text: 'saved', search: 'saved', email: 'saved@example.com', number: '5', range: '5', date: '2026-01-02',
  null: '', false: '', zero: '0', hidden: 'saved',
};
const TYPED = {
  text: 'typed', search: 'typed', email: 'typed@example.com', number: '7', range: '7', date: '2026-03-04',
  null: 'typed', false: 'typed', zero: '12', free: '80',
};
const BOTH = ['keep', 'deep'];

/** Opens the page; before($) is the visitor, who comes before the scripts; edit changes the state it carries. */
async function open(before = () => {}, edit = (page) => page) {
  const scripts = [];
  const page = edit(html).replace(/<script(?![^>]*\bsrc=)([^>]*)>([\s\S]*?)<\/script>/g, (all, attrs, code) => {
    if (/type="(?!text\/javascript|module)/.test(attrs)) return all; // data
    scripts.push(code);
    return '';
  });
  const errors = [];
  const say = new VirtualConsole();
  for (const type of ['jsdomError', 'error', 'warn']) say.on(type, (...all) => errors.push(all.map(String).join(' ')));
  const win = new JSDOM(page, { url: 'http://localhost/', runScripts: 'outside-only', virtualConsole: say }).window;
  Object.assign(win, { matchMedia: () => ({ matches: false, addEventListener() {} }), scrollTo() {} });
  const $ = (id) => {
    const el = win.document.querySelector('[id="' + id + '"]');
    assert.ok(el, 'on the page: ' + id);
    return el;
  };
  before($);
  const served = $('keep-text');
  for (const code of scripts) win.eval(code);
  if (win.document.readyState === 'loading') await new Promise((done) => win.document.addEventListener('DOMContentLoaded', done));
  assert.strictEqual($('keep-text'), served, 'the block keeps the server\'s inputs');
  const S = win.document.querySelector('[data-pe-id]').__peState;
  assert.ok(S, 'the page has started');
  return { $, S, errors, win, settle: () => new Promise((done) => setTimeout(done, 5)) };
}

const values = ($, block, of) => Object.fromEntries(Object.keys(of).map((id) => [id, $(block + '-' + id).value]));
const checks = ($, ids) => ids.filter((id) => $(id).checked);
const fire = (p, el, type) => el.dispatchEvent(new p.win.Event(type, { bubbles: true }));

function type($) {
  for (const block of BOTH) for (const [id, value] of Object.entries(TYPED)) $(block + '-' + id).value = value;
}

function choose($) {
  for (const block of BOTH) {
    $(block + '-on').checked = false;
    $(block + '-off').checked = true;
    $(block + '-c').checked = true;
  }
  $('row-2').checked = true;
  $('both-keep').checked = true;
}

const cases = {
  async untouched() {
    const p = await open();
    for (const n of [0, 1]) { // the first render, and another
      p.S.n = n;
      await p.settle();
      for (const block of BOTH) {
        assert.deepStrictEqual(values(p.$, block, SAVED), SAVED, block);
        assert.strictEqual(p.$(block + '-true').value, '1', 'the server writes value={true} without a text: the state counts');
        assert.deepStrictEqual(checks(p.$, ['on', 'off', 'a', 'b', 'c'].map((id) => block + '-' + id)), [block + '-on', block + '-a']);
        assert.strictEqual(p.$(block + '-on').value, 'saved');
        assert.deepStrictEqual(['off', 'alone'].map((id) => p.$(block + '-' + id).value), ['', ''], 'one without a value attribute has the state\'s too');
      }
      assert.deepStrictEqual(checks(p.$, ['row-1', 'row-2', 'row-3']), ['row-1']);
    }
    Object.assign(p.S, { text: 'new', none: some('x'), pick: 'b', yes: false, zero: 2 });
    await p.settle();
    for (const block of BOTH) {
      assert.deepStrictEqual(['text', 'null', 'false', 'hidden', 'on'].map((id) => p.$(block + '-' + id).value), ['new', 'x', '', 'new', 'new']);
      assert.deepStrictEqual(checks(p.$, ['on', 'off', 'a', 'b', 'c'].map((id) => block + '-' + id)), [block + '-b']);
      assert.strictEqual(p.$(block + '-true').value, '');
    }
    assert.deepStrictEqual(checks(p.$, ['row-1', 'row-2', 'row-3']), ['row-3']);
    assert.strictEqual(p.$('keep-text').defaultValue, 'new', 'what a form\'s reset brings back');
    return p;
  },

  // Also what a browser fills in after a reload: it sets the values the same way, without an event
  async typed() {
    const p = await open(($) => {
      type($);
      for (const block of BOTH) $(block + '-true').value = 'typed';
    });
    for (const block of BOTH) {
      assert.deepStrictEqual(values(p.$, block, TYPED), TYPED, block + ': kept');
      assert.strictEqual(p.$(block + '-true').value, '1', 'the server\'s markup has another value: the state counts');
      assert.strictEqual(p.$(block + '-hidden').value, 'saved');
    }
    p.S.n = 1; // nothing told the state
    await p.settle();
    assert.deepStrictEqual(values(p.$, 'keep', SAVED), SAVED, 'the next render shows the state');
    assert.deepStrictEqual(values(p.$, 'deep', SAVED), SAVED);
    return p;
  },

  async reported() {
    for (const block of BOTH) {
      const p = await open(type);
      fire(p, p.$(block + '-text'), 'input'); // (typing on: the browser's event says what the input shows)
      assert.strictEqual(p.S.text, 'typed', 'the first handler sees what was typed before');
      fire(p, p.$(block + '-number'), 'input');
      assert.strictEqual(p.S.num, 7);
      await p.settle();
      for (const other of BOTH) {
        assert.deepStrictEqual(['text', 'search', 'number', 'range', 'hidden'].map((id) => p.$(other + '-' + id).value), ['typed', 'typed', '7', '7', 'typed']);
      }
      assert.deepStrictEqual(p.errors, []);
    }
    return open();
  },

  async chosen() {
    const p = await open(choose);
    const all = (block) => ['on', 'off', 'a', 'b', 'c'].map((id) => block + '-' + id);
    for (const block of BOTH) assert.deepStrictEqual(checks(p.$, all(block)), [block + '-off', block + '-c'], 'kept');
    assert.deepStrictEqual(checks(p.$, ['row-1', 'row-2', 'row-3']), ['row-2'], 'a group over the rows of a list');
    assert.deepStrictEqual(checks(p.$, ['both-keep', 'both-deep']), ['both-keep'], 'a group over two blocks');
    fire(p, p.$('deep-on'), 'change');
    assert.strictEqual(p.S.yes, false, 'the first handler sees what was chosen before');
    await p.settle();
    for (const block of BOTH) assert.deepStrictEqual(checks(p.$, all(block)), [block + '-a'], 'the next render shows the state');
    return p;
  },

  // A page whose markup isn't of its state (one cached before a change): the state counts, whatever was typed
  async anotherState() {
    const p = await open(($) => { type($); choose($); $('deep-file').value = 'typed'; }, (page) => {
      const changes = [['id="deep-file" type="file"', 'id="deep-file" type="text"'], ['"text":"saved"', '"text":"newer"'], ['"num":5', '"num":6'], [`"none":${JSON.stringify(none)}`, `"none":${JSON.stringify(some('some'))}`], ['"zero":0', '"zero":2'], ['"yes":true', '"yes":false'], ['"no":false', '"no":true']];
      return changes.reduce((all, [from, to]) => {
        assert.strictEqual(all.split(from).length, 2, 'once in the page: ' + from);
        return all.replace(from, to);
      }, page);
    });
    for (const block of BOTH) {
      assert.deepStrictEqual(
        ['text', 'search', 'number', 'range', 'null', 'false', 'zero', 'true', 'hidden', 'on'].map((id) => p.$(block + '-' + id).value),
        ['newer', 'newer', '6', '6', 'some', '1', '2', '', 'newer', 'newer'], block,
      );
      assert.strictEqual(p.$(block + '-email').value, 'typed@example.com', 'the ones of the same value keep theirs');
      assert.strictEqual(p.$(block + '-file').value, '', 'nothing typed goes into an input of another type');
      assert.deepStrictEqual(checks(p.$, ['on', 'off', 'left', 'alone'].map((id) => block + '-' + id)), [block + '-off']);
    }
    assert.deepStrictEqual(checks(p.$, ['row-1', 'row-2', 'row-3']), ['row-3']);
    return p;
  },

  async anotherChoice() {
    const p = await open(($) => { for (const block of BOTH) $(block + '-c').checked = true; }, (page) => page.replace('"pick":"a"', '"pick":"b"'));
    assert.strictEqual(p.S.pick, 'b');
    for (const block of BOTH) assert.deepStrictEqual(checks(p.$, ['a', 'b', 'c'].map((id) => block + '-' + id)), [block + '-b'], 'one is checked: the state\'s');
    return p;
  },

  // Text of several values right before an input: the server's text is one piece, the block's is several. The inputs are
  // the server's all the same.
  async mixedText() {
    let served;
    const p = await open(($) => { served = ['mixed', 'mixed-end'].map($); for (const el of served) el.value = 'typed'; });
    const now = () => [served[0].parentNode.textContent, ...['mixed', 'mixed-end'].map((id, i) => p.$(id) === served[i])];
    assert.deepStrictEqual([now(), served.map((el) => el.value)], [['0 of 5  0 left, 0 seen ', true, true], ['typed', 'typed']]);
    p.S.n = 3;
    await p.settle();
    assert.deepStrictEqual(now(), ['3 of 5  0 left, 3 seen ', true, true]);
    return p;
  },

  // No script can choose a file: the inputs that are kept have it still, and nothing sets it
  async chosenFile() {
    const p = await open(($) => {
      for (const block of BOTH) Object.defineProperty($(block + '-file'), 'value', { get: () => 'C:\\fakepath\\a.txt', set() { throw new Error('InvalidStateError'); } });
    });
    assert.deepStrictEqual(BOTH.map((block) => p.$(block + '-file').value), ['C:\\fakepath\\a.txt', 'C:\\fakepath\\a.txt']);
    return p;
  },
};

(async () => {
  let failed = 0;
  for (const [name, one] of Object.entries(cases)) {
    try {
      const p = await one();
      assert.deepStrictEqual(p.errors, []);
      console.log(`ok ${name}`);
    } catch (e) {
      failed++;
      console.log(`FAIL ${name}: ${e && e.stack || e}`);
    }
  }
  process.exit(failed ? 1 : 0);
})();
