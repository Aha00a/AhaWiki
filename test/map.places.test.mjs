// What a map of places reckons by itself (public/js/AhaWiki.Map.js): where things are on Google's
// square, which view the map opens on, where the names go, and what is open now. And the colours of the
// scores (app/assets/_map.less). What it looks like and what its buttons do is measured in a browser:
// test/manual/map-layout/.
import test from 'node:test';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import vm from 'node:vm';

const read = (file) => fs.readFileSync(file, 'utf8').replace(/^\ufeff/, '');
const load = () => {
    const window = {};
    const sandbox = { window, document: { addEventListener() {} } };
    vm.createContext(sandbox);
    for (const file of ['AhaWiki.Color.js', 'AhaWiki.Map.js']) vm.runInContext(read('public/js/' + file), sandbox);
    return window.AhaWiki;
};
const { Map: map, Color } = load();
// What comes from the script is of another realm, whose arrays and objects are not this one's.
const plain = (value) => JSON.parse(JSON.stringify(value));
const near = (a, b, by, what) => assert.ok(Math.abs(a - b) <= by, `${what || ''} ${a}, not ${b}`);

const home = { lat: 37.5563, lng: 126.9101 };
/** Places around one, `step` degrees apart: a square of `n` by `n`. */
const block = (n, step, { lat, lng } = home) => Array.from({ length: n * n }, (_, i) => ({ lat: lat + (i % n) * step, lng: lng + Math.floor(i / n) * step }));
const cities = [{ lat: 35.1587, lng: 129.1604 }, { lat: 35.8151, lng: 127.1531 }, { lat: 33.4996, lng: 126.5312 }, { lat: 37.7519, lng: 128.8761 }];

test('a place is where Google has it', () => {
    // The example of Google's own page on its coordinates: Chicago, and its px at zoom 3.
    // https://developers.google.com/maps/documentation/javascript/examples/map-coordinates
    const chicago = map.worldOf({ lat: 41.85, lng: -87.65 });
    near(chicago.x, 65.67111111111112, 1e-9);
    near(chicago.y, 95.17492654697409, 1e-9);
    assert.deepEqual([Math.floor(chicago.x * 8), Math.floor(chicago.y * 8)], [525, 761]);
});

test('and back', () => {
    for (const place of [home, ...cities, { lat: -33.8568, lng: 151.2153 }, { lat: 0, lng: 0 }]) {
        const { lat, lng } = map.placeOf(map.worldOf(place));
        near(lat, place.lat, 1e-9);
        near(lng, place.lng, 1e-9);
    }
});

test('how far two places are, and how it is said', () => {
    near(map.metres({ lat: 0, lng: 0 }, { lat: 1, lng: 0 }), 111195, 1, 'a degree of a meridian');
    near(map.metres(home, cities[0]), 331000, 5000, 'Mangwon to Haeundae');
    assert.equal(map.metres(home, home), 0);
    assert.deepEqual([4, 83, 994, 995, 1449, 9949, 9950, 331000].map(map.distanceText), ['0m', '80m', '990m', '1.0km', '1.4km', '9.9km', '10km', '331km']);
});

test('a map whose places are mostly near one another opens on those', () => {
    const near = block(5, 0.004), all = [...cities, ...near], opens = map.crowd(all);
    assert.ok(opens.length >= all.length * 0.6 && opens.every((place) => near.includes(place)), 'twenty-five near home, and four in four other cities: six in ten of all, near home');
    // Not so far apart: ten sights of one city and its suburbs.
    const sights = [...block(2, 0.01), ...block(2, 0.05), { lat: 37.6, lng: 127.0 }];
    assert.equal(map.crowd(sights).length, sights.length, 'some of them a few times farther than the others: all');
    assert.equal(map.crowd(cities).length, cities.length, 'no two near each other: all');
});

test('one place, two, and several at one point', () => {
    assert.equal(map.crowd([home]).length, 1);
    assert.equal(map.crowd([home, cities[0]]).length, 2);
    assert.equal(map.crowd([home, home, home]).length, 3, 'all of them at one address');
    assert.equal(map.crowd([home, home, home, cities[0]]).length, 3, 'three at one, and one far away');
});

/** What something gives, and how many ms of the processor's time it took: what else the machine does meanwhile, a compile beside the tests for one, is none of it. */
const timed = (does) => { const began = process.cpuUsage(), gave = does(), { user } = process.cpuUsage(began); return [gave, user / 1000]; };

test('of thousands of places the crowd is found too, and soon', () => {
    const many = [...block(60, 0.0004), ...cities], [found, took] = timed(() => map.crowd(many));
    assert.ok(found.length >= many.length * 0.6 && !cities.some((city) => found.includes(city)), String(found.length));
    assert.ok(took < 3000, `${took}ms`);
});

const size = { width: 800, height: 600 };
const room = { top: 70, right: 60, bottom: 40, left: 60 };
/** Where a view has a place, in px from the map's top left. */
const onMap = (view, place) => {
    const c = map.worldOf(view), p = map.worldOf(place), px = 2 ** view.zoom;
    return { x: size.width / 2 + (p.x - c.x) * px, y: size.height / 2 + (p.y - c.y) * px };
};

test('a view holds its places, with the room asked for at each side', () => {
    for (const places of [block(5, 0.004), cities, [home, cities[2]]]) {
        const view = map.viewOf(places, size, room), at = places.map((place) => onMap(view, place));
        const [left, right] = [Math.min(...at.map((p) => p.x)), Math.max(...at.map((p) => p.x))];
        const [top, bottom] = [Math.min(...at.map((p) => p.y)), Math.max(...at.map((p) => p.y))];
        assert.ok(left >= 60 - 0.01 && right <= 740.01 && top >= 70 - 0.01 && bottom <= 560.01, `${left}..${right}, ${top}..${bottom}`);
        // As near as that allows: they fill the room one way or the other.
        assert.ok(right - left > 679 || bottom - top > 489, `${right - left} by ${bottom - top}`);
        const inSight = map.sightOf(view, size);
        assert.ok(places.every((place) => inSight(map.worldOf(place))));
    }
});

test('a place alone is shown with the streets around it, in the middle of the room', () => {
    const view = map.viewOf([home], size, room);
    assert.equal(view.zoom, 17);
    const { x, y } = onMap(view, home);
    near(x, 400, 0.01);
    near(y, (70 + 560) / 2, 0.01);
});

test('a map with a home opens round it, on the nearest places, as many as it holds with the streets named', () => {
    // Its home at the corner of a hundred places some 150m apart.
    const all = [...cities, ...block(10, 0.0015).reverse()], view = map.viewRound(home, all, size, room);
    const clear = (place) => { const { x, y } = onMap(view, place); return x >= 60 - 0.01 && x <= 740.01 && y >= 70 - 0.01 && y <= 560.01; };
    assert.ok(view.zoom >= 16 && view.zoom < 16.5, `zoom ${view.zoom}`);
    // Not in the middle: nothing lies on its other side.
    const { x, y } = onMap(view, home);
    assert.ok(clear(home) && x < 300 && y > 400, `the home at ${x}, ${y}`);
    // The first of them that is not there would have taken it farther out.
    const near = all.slice().sort((a, b) => map.metres(home, a) - map.metres(home, b)), first = near.findIndex((place) => !clear(place));
    assert.ok(first > 20 && first < 100, `the nearest ${first} are there`);
    assert.ok(map.viewOf(near.slice(0, first + 1), size, room).zoom < 16);
});

test('and with others only far away, on three of them', () => {
    const view = map.viewRound(home, [...cities, home], size, room), inSight = map.sightOf(view, size);
    assert.ok(view.zoom < 10);
    assert.ok(inSight(map.worldOf(home)));
    const nearest = cities.slice().sort((a, b) => map.metres(home, a) - map.metres(home, b));
    assert.ok(nearest.slice(0, 2).every((place) => inSight(map.worldOf(place))), 'the home and the two nearest');
    // Two places, and one alone: all there are.
    assert.deepEqual(plain(map.viewRound(home, [home, cities[0]], size, room)), plain(map.viewOf([home, cities[0]], size, room)));
    assert.deepEqual(plain(map.viewRound(home, [home], size, room)), plain(map.viewOf([home], size, room)));
});

test('round the home of thousands of places too, and soon', () => {
    const [view, took] = timed(() => map.viewRound(home, block(60, 0.0004), size, room));
    assert.ok(view.zoom >= 16 && map.sightOf(view, size)(map.worldOf(home)));
    assert.ok(took < 1000, `${took}ms`);
});

test('what is in sight is what is on the map', () => {
    const view = { ...home, zoom: 15 }, inSight = map.sightOf(view, size);
    const c = map.worldOf(home), at = (x, y) => ({ x: c.x + x / 2 ** 15, y: c.y + y / 2 ** 15 });
    assert.deepEqual([at(399, 299), at(-399, -299), at(401, 0), at(0, -301)].map(inSight), [true, true, false, false]);
});

// A dot of radius 10 with a name of 50px, unless said otherwise.
const at = (x, y, more = {}) => ({ x, y, radius: 10, width: 50, ...more });
const names = (...list) => plain(map.placeNames(list));

test('a name is written under its dot where there is room', () => {
    assert.deepEqual(names(at(0, 0), at(200, 0), at(0, 100)), ['under', 'under', 'under']);
    assert.deepEqual(names(), []);
});

test('or beside it, or over it, where it lies on no other name and no dot', () => {
    // The better place's name is under it, on the way of the lesser one's: the lesser one's goes beside.
    assert.deepEqual(names(at(0, 0), at(40, 0)), ['under', 'right']);
    assert.deepEqual(names(at(40, 0), at(0, 0)), ['under', 'left']);
    // With dots at both sides and under it, over it.
    assert.deepEqual(names(at(0, 0), at(35, 0), at(-35, 0), at(0, 25))[0], 'over');
});

test('a name with no room is left out, and keeps no other from being written', () => {
    const all = names(at(0, 0), at(12, 6), at(-12, 6), at(0, 14), at(0, -14), at(200, 0));
    assert.ok(all.slice(0, 5).includes(''), all.join());
    assert.equal(all[5], 'under');
});

test('a name is seen whole on the map, or not at all', () => {
    const sight = { left: 0, right: 400, top: 0, bottom: 300, over: [{ left: 340, right: 390, top: 200, bottom: 290 }] };
    const seen = (...list) => plain(map.placeNames(list, sight));
    // At the edges: away from them.
    assert.deepEqual(seen(at(12, 100), at(388, 100), at(200, 285), at(200, 12)), ['right', 'left', 'right', 'under']);
    assert.deepEqual(names(at(12, 100), at(388, 100), at(200, 285), at(200, 12)), ['under', 'under', 'under', 'under'], 'and where that is not asked for, under the dot');
    // Beside a button: not under it.
    assert.deepEqual(seen(at(330, 250)), ['left']);
    // With no room but at the edge: none.
    assert.equal(seen(at(12, 100, { width: 380 }))[0], '');
    // Out of sight, to be dragged to: its name is out of sight too.
    assert.deepEqual(seen(at(-15, 100), at(-100, 100), at(415, 100), at(200, 312)), ['left', 'under', 'right', 'under']);
    assert.deepEqual(seen(at(200, -12)), ['right']);
});

test('no name lies on another name or on a dot of another place, however many there are', () => {
    // Three hundred places thrown on a map, the same ones every time.
    let seed = 7;
    const random = () => { seed = (seed * 16807) % 2147483647; return seed / 2147483647; };
    const list = Array.from({ length: 300 }, () => at(random() * 1200, random() * 800, { radius: 7 + random() * 8, width: 20 + random() * 90 }));
    const written = names(...list);
    const boxOf = ({ x, y, radius, width }, where) => ({
        under: { left: x - width / 2, right: x + width / 2, top: y + radius + 1, bottom: y + radius + 17 },
        over: { left: x - width / 2, right: x + width / 2, top: y - radius - 17, bottom: y - radius - 1 },
        right: { left: x + radius + 4, right: x + radius + 4 + width, top: y - 8, bottom: y + 8 },
        left: { left: x - radius - 4 - width, right: x - radius - 4, top: y - 8, bottom: y + 8 },
    })[where];
    const crossing = (a, b) => a.left < b.right && b.left < a.right && a.top < b.bottom && b.top < a.bottom;
    const boxes = list.map((place, i) => written[i] && boxOf(place, written[i]));
    const dots = list.map(({ x, y, radius }) => ({ left: x - radius, right: x + radius, top: y - radius, bottom: y + radius }));
    boxes.forEach((box, i) => {
        if (!box) return;
        assert.ok(!boxes.some((other, j) => other && j !== i && crossing(box, other)), `the name of ${i} is on another`);
        assert.ok(!dots.some((dot, j) => j !== i && crossing(box, dot)), `the name of ${i} is on a dot`);
    });
    assert.ok(boxes.filter(Boolean).length > 60, 'and many are written: ' + boxes.filter(Boolean).length);
    assert.ok(new Set(written).size === 5, 'at every side of a dot: ' + [...new Set(written)].join());
});

test('dots are drawn small where most lie on one another', () => {
    const row = (apart) => Array.from({ length: 20 }, (_, i) => ({ x: i * apart, y: 0 }));
    assert.equal(map.crowded(row(10)), true);
    assert.equal(map.crowded(row(30)), false);
    // Nine in twenty: the others can be read, and are.
    assert.equal(map.crowded([...row(30).slice(0, 11), ...Array.from({ length: 9 }, (_, i) => ({ x: 1000 + i * 5, y: 0 }))]), false);
    assert.equal(map.crowded([{ x: 0, y: 0 }]), false);
});

test('and large where no more than twenty of them are in sight, however they lie', () => {
    const row = (n) => Array.from({ length: n }, (_, i) => ({ x: i * 10, y: 0 }));
    const sight = (right) => ({ left: 0, right, top: -50, bottom: 50, over: [] });
    assert.equal(map.crowded(row(60)), true);
    assert.equal(map.crowded(row(60), sight(600)), true);
    assert.equal(map.crowded(row(60), sight(200)), true, 'twenty-one');
    assert.equal(map.crowded(row(60), sight(195)), false, 'twenty');
    assert.equal(map.crowded(row(60).map(({ x }) => ({ x, y: 80 })), sight(600)), false, 'none');
});

test('the time of a Korean place is Korea\'s, wherever it is read', () => {
    // A Saturday, 18:30 in Seoul; and past midnight there, when it is still Saturday in London.
    assert.deepEqual(plain(map.clock(true, new Date('2026-12-26T09:30:00Z'))), { day: 6, minute: 18 * 60 + 30 });
    assert.deepEqual(plain(map.clock(true, new Date('2026-12-26T15:10:00Z'))), { day: 7, minute: 10 });
    const now = new Date(2026, 11, 28, 7, 5);
    assert.deepEqual(plain(map.clock(false, now)), { day: 1, minute: 425 }, 'any other place\'s is the reader\'s own');
});

test('a place is open until its hours end, and yesterday\'s may go on past midnight', () => {
    const minutes = (h, m = 0) => h * 60 + m;
    // Fridays and Saturdays 17:00-02:00, and Saturdays for lunch.
    const hours = [[5, minutes(17), minutes(26)], [6, minutes(11, 30), minutes(14)], [6, minutes(17), minutes(26)]];
    const until = (day, h, m) => map.openUntil(hours, { day, minute: minutes(h, m) });
    assert.equal(until(5, 16, 59), 0);
    assert.equal(until(5, 17), minutes(26));
    assert.equal(until(6, 1, 59), minutes(2), 'Friday\'s, on Saturday morning');
    assert.equal(until(6, 2), 0);
    assert.equal(until(6, 12), minutes(14));
    assert.equal(until(6, 15), 0);
    assert.equal(until(7, 0, 30), minutes(2), 'Saturday\'s');
    assert.equal(until(1, 0, 30), 0, 'a Sunday has none');
    // A week goes round: Sunday's hours on Monday morning.
    assert.equal(map.openUntil([[7, minutes(18), minutes(25)]], { day: 1, minute: 30 }), minutes(1));
    assert.equal(map.openUntil([], { day: 1, minute: 30 }), 0);
});

test('a time of the day, and of the night after it', () => {
    assert.deepEqual([0, 570, 1290, 1440, 1560].map(map.timeText), ['00:00', '09:30', '21:30', '24:00', '02:00']);
});

// ---- how the scores look: the same classes in three places, and colours a text can be read on

const looks = (() => {
    const less = read('app/assets/_map.less');
    const mixin = less.slice(less.indexOf('.mapLooks() {'), less.indexOf('\n}', less.indexOf('.mapLooks() {')));
    const [light, dark] = mixin.split('html.theme-ahawiki-dark & {');
    const of = (text) => Object.fromEntries([...text.matchAll(/\.(\w+) \{ ([^}]+) \}/g)].map(([, name, rules]) => [name, Object.fromEntries([...rules.matchAll(/(--[\w-]+): (#[0-9a-f]{6});/g)].map(([, key, value]) => [key, value]))]));
    return { light: of(light), dark: { ...of(light), ...of(dark) } };
})();
const rgb = (hex) => [1, 3, 5].map((i) => parseInt(hex.slice(i, i + 2), 16));

test('every look has its colours, its dot and its scores', () => {
    const drawn = Object.keys(looks.light).sort();
    assert.deepEqual(drawn, ['defunct', 'home', 'score5', 'score6', 'score7', 'score8', 'score9', 'unscored', 'wish']);
    const [, sizes] = /const dotSizes = \{([^}]+)\}/.exec(read('public/js/AhaWiki.Map.js'));
    assert.deepEqual([...sizes.matchAll(/(\w+): \d+/g)].map((m) => m[1]).sort(), drawn, 'the dots of the map');
    const [, scores] = /val Looks: [^=]+= Seq\((.+)\)/.exec(read('app/logics/wikis/interpreters/InterpreterMap.scala'));
    assert.deepEqual([...scores.matchAll(/"(\w+)"/g)].map((m) => m[1]).sort(), drawn.filter((look) => look.startsWith('score')), 'the scores of the server');
});

test('a score can be read on its colour, in both themes', () => {
    for (const [theme, all] of Object.entries(looks)) {
        for (const [look, colours] of Object.entries(all)) {
            const ratio = Color.contrast(rgb(colours['--look']), rgb(colours['--look-text']));
            assert.ok(ratio >= 4.5, `${look} in the ${theme} theme: ${ratio.toFixed(2)}`);
        }
    }
});

test('a mark with a rim of its own is seen by it', () => {
    // The place with no score, the one to visit and the one out of business: as pale, or as dark, as the page around them.
    const page = { light: '#ffffff', dark: '#14171c' };
    for (const [theme, all] of Object.entries(looks)) {
        for (const look of ['unscored', 'wish', 'defunct']) {
            const ratio = Color.contrast(rgb(all[look]['--look-rim']), rgb(page[theme]));
            assert.ok(ratio >= 3, `${look} in the ${theme} theme: ${ratio.toFixed(2)}`);
        }
    }
});
