'use strict';
// Exercise the actual page's parser and playback scheduler without audio hardware.
const fs = require('fs');
const vm = require('vm');
const assert = require('assert');
const page = fs.readFileSync('expert/ui/fifth.html', 'utf8');
function starterText(id) {
  return page.match(new RegExp('<textarea id="' + id + '"[^>]*>([^<]+)</textarea>'))[1];
}
const fields = {
  position: 'above', cantus: starterText('cantus'), scale: 'major',
  counterpoint: starterText('counterpoint')
};
function element(id) {
  return {value: fields[id] || '', dataset: {}, classList: {toggle() {}},
    tBodies: [{replaceChildren() {}, append() {}}], addEventListener() {}, append() {},
    setAttribute() {}, replaceChildren() {}};
}
const elements = new Map();
const document = {
  getElementById(id) { if (!elements.has(id)) elements.set(id,element(id)); return elements.get(id); },
  createElement() { return element(''); }, querySelectorAll() { return []; }
};
const source = fs.readFileSync('expert/ui/fifth.js','utf8');
vm.runInNewContext(source + `
  const input = base();
  assert.strictEqual(input.cantus.length, 8);
  assert.strictEqual(formatMeasures(input.measures), $('counterpoint').value);
  const events = counterpointEvents(input.measures, 2.4);
  assert.strictEqual(events.length, 14);
  assert.strictEqual(events[0].when, 1.2);
  assert.strictEqual(events[0].duration, 2.4);
  assert(Math.abs(events[1].when - 3.6) < 1e-8);
  assert(Math.abs(events[1].duration - 1.8) < 1e-8);
  assert(Math.abs(events[9].when - 12.6) < 1e-8);
  assert(Math.abs(events[9].duration - 0.3) < 1e-8);
  assert.throws(() => parseMeasures('rest:h C5:h~ | ~D5:h E5:h | C5:w', 3), /tie/);
  assert.throws(() => parseMeasures('rest:h C5:q | C5:w | C5:w', 3), /whole note/);
`, {document, window: {addEventListener() {}}, assert});
