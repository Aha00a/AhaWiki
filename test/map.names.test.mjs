// The names on a map of places (public/js/AhaWiki.Map.js): which have room, and what is asked of
// Google's API for them. The API itself is not here: it is a map with a zoom and a projection, and
// markers that say what they were told. What a map looks like was looked at on the live site.
import test from 'node:test';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import vm from 'node:vm';

const load = () => {
    const window = {};
    // Ten px to a letter.
    const document = { createElement: () => ({ getContext: () => ({ measureText: (text) => ({ width: text.length * 10 }) }) }) };
    const sandbox = { window, document };
    vm.createContext(sandbox);
    for (const file of ['AhaWiki.Color.js', 'AhaWiki.Map.js']) vm.runInContext(fs.readFileSync('public/js/' + file, 'utf8').replace(/^\ufeff/, ''), sandbox);
    return window.AhaWiki;
};
const { Map: places, Color } = load();
const room = (...list) => [...places.withRoom(list)];

// A dot of radius 10 with a name of 50px, 20px under its middle, unless said otherwise.
const at = (x, y, more = {}) => ({ x, y, radius: 10, drop: 20, width: 50, ...more });

test('names apart from each other are all written', () => {
    assert.deepEqual(room(at(0, 0), at(200, 0), at(0, 100)), [true, true, true]);
    assert.deepEqual(room(), []);
});

test('of two names that would lie on each other the first is written', () => {
    assert.deepEqual(room(at(0, 0), at(30, 5)), [true, false]);
    assert.deepEqual(room(at(30, 5), at(0, 0)), [true, false]);
    assert.deepEqual(room(at(0, 0), at(30, 30)), [true, true], 'the one name under the other');
});

test('a name left out keeps no other from being written', () => {
    // The second is in the way of the first; the third would be in the way of the second only.
    assert.deepEqual(room(at(0, 0), at(40, 0), at(80, 0)), [true, false, true]);
});

test('a name may lie on a lesser place\'s dot, and not on a better one\'s', () => {
    const above = at(0, 0), below = at(0, 25);
    assert.deepEqual(room(above, below), [true, true], 'the better one above: its name is over the other\'s dot');
    assert.deepEqual(room(below, above), [true, false], 'the better one below, where the other\'s name would be');
});

test('a dot whose own name has no room is still in the way of a lesser name', () => {
    const first = at(0, 0), crowded = at(20, 0), under = at(20, -20, { width: 10 });
    assert.deepEqual(room(first, crowded, under), [true, false, false]);
});

// Google's projection answers points on a square of 256; its px at a zoom are those times 2^zoom.
const google = (zoom) => {
    const listeners = {};
    return {
        ready: true, zoom, listeners,
        getProjection() { return this.ready ? { fromLatLngToPoint: ({ lat, lng }) => ({ x: lng, y: -lat }) } : undefined; },
        getZoom() { return this.zoom; },
        addListener(name, does) { listeners[name] = does; },
        to(newZoom) { this.zoom = newZoom; listeners.zoom_changed(); },
    };
};
const drawn = (text, lng, rank, color = '#d40000') => {
    const said = { labels: [], z: null };
    return {
        said, rank, icon: { scale: 10, labelOrigin: { x: 0, y: 2 } }, label: { fontWeight: 'bold', color, text },
        marker: { getPosition: () => ({ lat: 0, lng }), setLabel: (label) => said.labels.push(label && label.text), setZIndex: (z) => { said.z = z; }, last: () => said.labels.at(-1) },
    };
};

test('zooming in brings out the names that had no room, and out again puts them away', () => {
    const map = google(0);
    const [best, next, far] = [drawn('best', 0, 0), drawn('next', 4, 1), drawn('far', 200, 2)];
    places.nameWriter(map)([far, next, best]);
    assert.deepEqual([best, next, far].map((p) => p.said.labels), [['best'], [null], ['far']], 'in the order of their ranks, not as they were given');
    map.to(4);
    assert.deepEqual([best, next, far].map((p) => p.said.labels), [['best'], [null, 'next'], ['far']], 'and only what changed is said again');
    map.to(0);
    assert.equal(next.marker.last(), null);
});

test('a better place is drawn over a lesser one', () => {
    const list = [drawn('c', 0, 2), drawn('a', 1, 0), drawn('b', 2, 1)];
    places.nameWriter(google(0))(list);
    assert.deepEqual(list.map((p) => p.said.z), [1, 3, 2]);
});

test('a map not set up yet gets its names when it is', () => {
    const map = google(0);
    map.ready = false;
    const place = drawn('name', 0, 0);
    places.nameWriter(map)([place]);
    assert.deepEqual(place.said.labels, []);
    map.ready = true;
    map.listeners.projection_changed();
    assert.deepEqual(place.said.labels, ['name']);
});

test('the places a filter leaves are named afresh', () => {
    const map = google(0);
    const write = places.nameWriter(map);
    write([drawn('best', 0, 0), drawn('next', 4, 1)]);
    const alone = drawn('next', 4, 1);
    write([alone]);
    assert.deepEqual(alone.said.labels, ['next']);
});

test('every score\'s colour can be read as a text on the white rim, and keeps its hue', () => {
    const rgb = (hex) => [1, 3, 5].map((i) => parseInt(hex.slice(i, i + 2), 16));
    // The rims InterpreterMap.Location gives no score, and scores of 2, 5, 7.5 and 10.
    for (const color of ['#757575', '#d4bd53', '#d4af00', '#d48000', '#d40000']) {
        const said = [];
        const place = drawn('name', 0, 0, color);
        place.marker.setLabel = (label) => said.push(label);
        places.nameWriter(google(0))([place]);
        assert.equal(said[0].className, 'mapPlaceName');
        assert.equal(said[0].fontWeight, 'bold');
        assert.ok(Color.contrast(rgb(said[0].color), [255, 255, 255]) >= 4.5, `${color} as ${said[0].color}`);
    }
    assert.equal(place('#d40000'), '#d40000', 'red as it was');
    const [r, g, b] = rgb(place('#d4af00'));
    assert.ok(r > g && g > b + 60, `yellow to a dark yellow, not a grey: ${r},${g},${b}`);
    function place(color) { let shown; const p = drawn('n', 0, 0, color); p.marker.setLabel = (label) => { shown = label.color; }; places.nameWriter(google(0))([p]); return shown; }
});
