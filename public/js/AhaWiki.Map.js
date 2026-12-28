// A #!Map, and a #!Query with `view map`: the map itself, and what goes on between it, the list of its
// places and their table. app/views/Wiki/map.scala.html writes the list, the buttons and the table, and
// this script's data beside them; app/assets/_map.less says where they go. What it is for, and why it is
// like this: wiki page InterpreterMap.
//
// The list is of the places in sight, in the order chosen: it follows the map as the reader moves it.
// So the map's view -- its middle and its zoom -- is reckoned here, with the arithmetic Google's own
// maps use, and the list is right before Google has answered, or when it never does.
//
// What is asked for of a column -- a tag, a score -- is a filter of the table, which has always had one
// for each: its answer is the row, filtered or not. So an address with `?Score=>=6&Tag=...` means what
// it did, and the table shows the same places as the map. What no column answers -- the words looked
// for, been there or not, open now -- is asked here.
(function () {
    'use strict';

    // ---- where things are: Google's square of 256 px that holds the world at zoom 0, twice as wide at each zoom

    const tile = 256;
    const worldOf = ({ lat, lng }) => {
        const s = Math.sin(lat * Math.PI / 180);
        return { x: tile * (0.5 + lng / 360), y: tile * (0.5 - Math.log((1 + s) / (1 - s)) / (4 * Math.PI)) };
    };
    const placeOf = ({ x, y }) => ({
        lat: Math.atan(Math.sinh(Math.PI * (1 - 2 * y / tile))) * 180 / Math.PI,
        lng: (x / tile - 0.5) * 360,
    });

    /** Metres between two places. https://www.movable-type.co.uk/scripts/latlong.html */
    function metres(a, b) {
        const rad = Math.PI / 180;
        const h = Math.sin((b.lat - a.lat) * rad / 2) ** 2 + Math.cos(a.lat * rad) * Math.cos(b.lat * rad) * Math.sin((b.lng - a.lng) * rad / 2) ** 2;
        return 6371000 * 2 * Math.atan2(Math.sqrt(h), Math.sqrt(1 - h));
    }
    const distanceText = (m) => (m < 995 ? Math.round(m / 10) * 10 + 'm' : (m / 1000).toFixed(m < 9950 ? 1 : 0) + 'km');

    /**
     * The places most of the others are near: those in the smallest circle round one of them that holds
     * six in ten of all. All of them, unless they lie eight times wider than that: a map of restaurants
     * near one's home, with a few in every other city, opens on the ones near home and not on the country.
     */
    const crowdShare = 0.6;
    const crowdApart = 8;
    function crowd(places) {
        const at = places.map(worldOf);
        const need = Math.ceil(at.length * crowdShare) - 1;
        const from = new Float64Array(at.length);
        // Of thousands of places a few hundred are tried for the middle: one of them is near enough to the best.
        const step = Math.ceil(at.length / 400);
        let middle = null, reach = Infinity;
        for (let c = 0; c < at.length; c += step) {
            at.forEach((p, i) => { from[i] = Math.hypot(p.x - at[c].x, p.y - at[c].y); });
            const r = from.slice().sort()[need];
            if (r < reach) { reach = r; middle = at[c]; }
        }
        const xs = at.map((p) => p.x), ys = at.map((p) => p.y);
        const all = Math.hypot(Math.max(...xs) - Math.min(...xs), Math.max(...ys) - Math.min(...ys)) / 2;
        if (!middle || all < reach * crowdApart) return places;
        return places.filter((p, i) => Math.hypot(at[i].x - middle.x, at[i].y - middle.y) <= reach);
    }

    /** The view -- `{ lat, lng, zoom }` -- that holds these places on a map of a size, `room` px clear at each side. */
    const nearestZoom = 17;
    function viewOf(places, size, room) {
        const at = places.map(worldOf);
        const xs = at.map((p) => p.x), ys = at.map((p) => p.y);
        let left = Math.min(...xs), right = Math.max(...xs), top = Math.min(...ys), bottom = Math.max(...ys);
        // And some 200m around their middle: one place alone, as a filter leaves it, was shown on the
        // roof of its building, with no street by it.
        const around = 0.002 * tile / 360;
        const x = (left + right) / 2, y = (top + bottom) / 2;
        left = Math.min(left, x - around); right = Math.max(right, x + around);
        top = Math.min(top, y - around); bottom = Math.max(bottom, y + around);
        const wide = Math.max(40, size.width - room.left - room.right), high = Math.max(40, size.height - room.top - room.bottom);
        const zoom = Math.max(2, Math.min(nearestZoom, Math.log2(Math.min(wide / (right - left), high / (bottom - top)))));
        const px = 2 ** zoom;
        return { ...placeOf({ x: x + (room.right - room.left) / 2 / px, y: y + (room.bottom - room.top) / 2 / px }), zoom };
    }

    /**
     * The view a map opens at round its home, one of its places: of the places from there on, the nearest
     * first, as many as it holds at a zoom at which the streets have names; but three of them, however far
     * they are. So the home is well inside, and not in the middle when the others lie to one side of it.
     */
    const streetZoom = 16;
    function viewRound(home, places, size, room) {
        const near = places.map((place) => [metres(home, place), place]).sort(([a], [b]) => a - b).map(([, place]) => place);
        const viewOfFirst = (n) => viewOf(near.slice(0, n), size, room);
        let holds = Math.min(3, near.length), most = near.length;
        while (holds < most) {
            const n = Math.ceil((holds + most) / 2);
            if (viewOfFirst(n).zoom >= streetZoom) holds = n; else most = n - 1;
        }
        return viewOfFirst(holds);
    }

    /** Whether a map at the one view is where it is at the other, to a px: a map asked where it is does not say it in the very numbers it was given. */
    function sameView(a, b) {
        const p = worldOf(a), q = worldOf(b);
        return Math.abs(a.zoom - b.zoom) < 0.01 && Math.hypot(p.x - q.x, p.y - q.y) * 2 ** a.zoom < 1;
    }

    /** Whether a point of the square is in sight on a map of a size, at a view. */
    function sightOf(view, size) {
        const c = worldOf(view), x = size.width / 2 / 2 ** view.zoom, y = size.height / 2 / 2 ** view.zoom;
        return (p) => Math.abs(p.x - c.x) <= x && Math.abs(p.y - c.y) <= y;
    }

    // ---- the names on the map

    const crossing = (a, b) => a.left < b.right && b.left < a.right && a.top < b.bottom && b.top < a.bottom;

    /** Boxes on the map, found by where they are: a map of a thousand places asks each only of those around it. */
    function boxes() {
        const cell = 64, cells = new Map();
        const some = (box, does) => {
            for (let x = Math.floor(box.left / cell); x <= Math.floor(box.right / cell); x++) {
                for (let y = Math.floor(box.top / cell); y <= Math.floor(box.bottom / cell); y++) {
                    if (does(x + ',' + y)) return true;
                }
            }
            return false;
        };
        return {
            add: (box) => { some(box, (key) => { if (!cells.has(key)) cells.set(key, []); cells.get(key).push(box); }); },
            crossed: (box, but) => some(box, (key) => (cells.get(key) || []).some((other) => other !== but && crossing(box, other))),
        };
    }

    /**
     * Where the name of each of these places is written, the best place first: under its dot, beside it
     * or over it, wherever it lies on no name written before it and on no dot; '' for a name with no
     * room. A place is the middle of its dot (x, y), the dot's radius and the name's width, in px. So
     * zooming in brings out more of them.
     *
     * With `sight`, the box of what the map shows and of what lies `over` it, a name is seen whole or
     * not at all: cut by the map's edge or under a button, as every third was on a phone, it says
     * something else. A place out of sight has its name out of sight, for a reader who drags the map to it.
     */
    const nameHeight = 16;
    function placeNames(places, sight) {
        const names = boxes(), dots = boxes();
        const own = places.map(({ x, y, radius }) => ({ left: x - radius, right: x + radius, top: y - radius, bottom: y + radius }));
        own.forEach(dots.add);
        const inSight = (box) => box.left >= sight.left && box.right <= sight.right && box.top >= sight.top && box.bottom <= sight.bottom
            && !sight.over.some((button) => crossing(box, button));
        return places.map(({ x, y, radius, width }, i) => {
            const wide = width / 2 + 2, half = nameHeight / 2;
            const sides = [
                ['under', { left: x - wide, right: x + wide, top: y + radius + 1, bottom: y + radius + 1 + nameHeight }],
                ['right', { left: x + radius + 2, right: x + radius + 6 + width, top: y - half, bottom: y + half }],
                ['left', { left: x - radius - 6 - width, right: x - radius - 2, top: y - half, bottom: y + half }],
                ['over', { left: x - wide, right: x + wide, top: y - radius - 1 - nameHeight, bottom: y - radius - 1 }],
            ];
            const here = sight && crossing(own[i], sight);
            const side = sides.find(([, box]) => (!sight || (here ? inSight(box) : !crossing(box, sight))) && !names.crossed(box) && !dots.crossed(box, own[i]));
            if (!side) return '';
            names.add(side[1]);
            return side[0];
        });
    }

    /**
     * Whether the dots are too close for their scores to be read, so that small ones are drawn: when more
     * than half of them have another over their middle. On the owner's map of 213 restaurants that is
     * below zoom 14.5. Not with no more than a handful of them in `sight`, which can be read however they
     * lie: twelve of the 213 in a part of the city, or the ten of a day's trip.
     */
    const crowdedShare = 0.55;
    const dotApart = 18;
    const handful = 20;
    function crowded(places, sight) {
        if (sight && places.filter(({ x, y }) => x >= sight.left && x <= sight.right && y >= sight.top && y <= sight.bottom).length <= handful) return false;
        const middles = boxes();
        const at = places.map(({ x, y }) => ({ left: x - dotApart / 2, right: x + dotApart / 2, top: y - dotApart / 2, bottom: y + dotApart / 2 }));
        at.forEach(middles.add);
        return at.filter((box) => middles.crossed(box, box)).length > at.length * crowdedShare;
    }

    // ---- opening hours: [the day of the week (1 is Monday), from, to] each, in minutes from that day's midnight (OpeningHours.spans)

    const midnight = 24 * 60;

    /** The day and the minute it is, in Korea, or by the reader's own clock. */
    function clock(korean, now) {
        if (!korean) return { day: (now.getDay() + 6) % 7 + 1, minute: now.getHours() * 60 + now.getMinutes() };
        const there = new Date(now.getTime() + 9 * 3600000);
        return { day: (there.getUTCDay() + 6) % 7 + 1, minute: there.getUTCHours() * 60 + there.getUTCMinutes() };
    }

    /** Until which minute of today a place is open, 0 when it is not open now. After midnight it may be yesterday's hours. */
    function openUntil(hours, { day, minute }) {
        const yesterday = (day + 5) % 7 + 1;
        return hours.reduce((until, [on, from, to]) => {
            if (on === day && from <= minute && minute < to) return Math.max(until, to);
            if (on === yesterday && minute + midnight < to) return Math.max(until, to - midnight);
            return until;
        }, 0);
    }
    /** `17:30`; a day's end is 24:00, and past it `02:00`. */
    const timeText = (minute) => {
        const m = minute > midnight ? minute - midnight : minute;
        return String(Math.floor(m / 60)).padStart(2, '0') + ':' + String(m % 60).padStart(2, '0');
    };

    // ---- Google's map

    let loading = null;
    /**
     * Google's API, asked for by the first map that comes near the window: it is 200kB and more, and a map
     * drawn is a map paid for. It says by its callback that all of it is there. Rejected when it does not come.
     */
    function googleMaps(key) {
        if (!loading) {
            loading = new Promise((resolve, reject) => {
                window.ahaWikiMapsReady = resolve;
                window.AhaWiki.loadScript('https://maps.googleapis.com/maps/api/js?loading=async&callback=ahaWikiMapsReady&key=' + encodeURIComponent(key)).catch(reject);
            }).then(() => Promise.all(['core', 'maps'].map((library) => window.google.maps.importLibrary(library)))).then(() => window.google.maps);
        }
        return loading;
    }

    // Pale, so that the colours on the map are the places'; and dark in the dark theme.
    const paint = (featureType, elementType, color) => ({ ...(featureType && { featureType }), elementType, stylers: [{ color }] });
    const without = (featureType, elementType) => ({ featureType, ...(elementType && { elementType }), stylers: [{ visibility: 'off' }] });
    const paints = {
        light: [
            paint('', 'geometry', '#f3f2ef'),
            paint('', 'labels.text.fill', '#757a83'),
            paint('', 'labels.text.stroke', '#ffffff'),
            paint('road', 'geometry', '#ffffff'),
            paint('road.arterial', 'geometry.stroke', '#e6e4df'),
            paint('road.highway', 'geometry', '#efe6d3'),
            paint('transit.line', 'geometry', '#dcdfe5'),
            paint('transit.station.rail', 'labels.text.fill', '#5b6472'),
            paint('water', 'geometry', '#cfdfe9'),
            paint('water', 'labels.text.fill', '#6f8a9c'),
        ],
        dark: [
            paint('', 'geometry', '#1a1e25'),
            paint('', 'labels.text.fill', '#8791a0'),
            paint('', 'labels.text.stroke', '#14171c'),
            paint('road', 'geometry', '#2a303a'),
            paint('road.highway', 'geometry', '#3a3f47'),
            paint('transit.line', 'geometry', '#2c3440'),
            paint('transit.station.rail', 'labels.text.fill', '#9aa6b8'),
            paint('water', 'geometry', '#0e1a26'),
        ],
    };
    /** The map's look. The shops and sights Google knows of are other places than the map's own, and off until asked for. */
    function stylesNow(shops) {
        const dark = document.documentElement.classList.contains('theme-ahawiki-dark');
        return [
            ...paints[dark ? 'dark' : 'light'],
            without('road', 'labels.icon'),
            without('road.local', 'labels'),
            without('transit.station.bus'),
            ...(shops ? [] : [without('poi')]),
            { featureType: 'poi.park', elementType: 'geometry', stylers: [{ visibility: 'on' }, { color: dark ? '#1b2a24' : '#e2ebd9' }] },
        ];
    }

    // ---- the table's filters: what its columns offer to choose from, and what each choice keeps

    const oneOf = (options, keeps) => Object.fromEntries(options.map((option) => [option, (e, n, f, i, $r) => keeps(option, e, n, $r[0].cells[i])]));
    /** `filter_functions` of tablesorter's filter widget, for the columns InterpreterMap.Drawing.script names. */
    function filterFunctions({ score, selects, anyOf, days, weekdays }) {
        const each = (names, functions) => Object.fromEntries(names.map((name) => ['.' + name, functions(name)]));
        return {
            ...each(selects, () => true),
            // A cell of several values, joined with ", ", is picked by any one of them.
            ...each(Object.keys(anyOf), (name) => oneOf(anyOf[name], (option, e) => `, ${e}, `.includes(`, ${option}, `))),
            // A column of opening hours is picked by a day of the week: by the days its cell holds in data-days (1 is Monday).
            ...each(days, () => oneOf(weekdays, (option, e, n, cell) => ` ${cell.dataset.days} `.includes(` ${weekdays.indexOf(option) + 1} `))),
            ...each([score], () => oneOf([9, 8, 7, 6, 5, 4, 3, 2, 1].map((n) => '>=' + n), (option, e, n) => n >= option.slice(2))),
            '.Distance': oneOf([100, 200, 300, 400, 500, 1000, 2000, 3000, 5000, 10000].map((n) => '<=' + n), (option, e, n) => n <= option.slice(2)),
            '.VisitedLast': false,
            '.VisitedFirst': false,
            '.VisitedCount': false,
        };
    }

    // ---- the page

    /** An element with these attributes and children; a text is a text, and '' or null is nothing. */
    const make = (tag, attributes, ...children) => {
        const element = document.createElement(tag);
        for (const [name, value] of Object.entries(attributes || {})) element.setAttribute(name, value);
        element.append(...children.filter((child) => child != null && child !== ''));
        return element;
    };
    const copies = (element) => Array.from(element.childNodes, (node) => node.cloneNode(true));
    const press = (button, on) => button.setAttribute('aria-pressed', on ? 'true' : 'false');
    const words = (text) => text.normalize('NFC').toLowerCase().split(/\s+/).filter(Boolean);

    /** How wide the dot of each look is, in px (InterpreterMap.Looks), and where the dots are close. */
    const dotSizes = { score9: 30, score8: 28, score7: 26, score6: 24, score5: 21, unscored: 18, wish: 24, defunct: 18, home: 28 };
    const smallDot = 14;
    /** The zoom the map goes to for where the reader is, or farther out for the first places from there. */
    const nearbyZoom = 16;
    /** On a map less wide or less high than this a place's window takes most of it, and the buttons give way to it (_map.less). */
    const small = { width: 600, height: 400 };

    /** The maps in the page. The editor's preview draws a page's anew at every pause in the typing. */
    let maps = [];
    let ticking = 0;
    const tell = (what, ...said) => {
        maps = maps.filter((map) => map.box.isConnected);
        maps.forEach((map) => map[what](...said));
    };

    function setUp(script, index) {
        if (script.dataset.ready) return;
        script.dataset.ready = 'true';
        const data = JSON.parse(script.textContent);
        const { columns, header, filters } = data;
        const say = (key, fill) => Object.entries(fill || {}).reduce((text, [name, value]) => text.replace('{' + name + '}', () => value), data.text['map.js.' + key] || key);
        const box = script.closest('.interpreterMap');
        const $ = (selector) => box.querySelector(selector);
        const all = (selector) => Array.from(box.querySelectorAll(selector));
        const body = $('.mapBody'), side = $('.mapSide'), head = $('.mapHead'), list = $('.mapList');
        // Neither is in a preview.
        const area = $('.mapArea'), canvas = $('.map');
        const table = $('.tableArea table'), $table = window.jQuery(table);
        // The button that opens any one place of the list: on a map of two places and more.
        const any = $('.mapAny');
        // The year to see the places of: on a map whose places were gone to in two years and more.
        const yearSelect = $('.mapYears');

        // ---- the places: what the script was told of each, its card in the list and its row of the table

        const places = data.places.map((place) => ({ ...place, world: worldOf(place), hours: place.hours || [], years: place.years || {}, out: false, until: 0 }));
        const written = Array.from(list.children, (card) => places[card.dataset.i]);
        for (const card of list.children) {
            const place = places[card.dataset.i];
            place.card = card;
            // How often it was gone to and when last, as the server wrote them: a year asked for has its own.
            place.times = card.querySelector('.placeVisits > b');
            place.when = card.querySelector('.placeVisits + span');
            place.said = [place.times, place.when].map((element) => (element ? element.textContent : ''));
            place.sign = card.querySelector('.mapBadge');
            place.name = card.querySelector('.placeName').firstElementChild.textContent;
            place.look = Object.keys(dotSizes).find((look) => card.classList.contains(look));
        }
        for (const row of table.tBodies[0].rows) {
            const place = places[row.dataset.i];
            place.row = row;
            // What a row says, but for its web addresses, which show as numbers.
            place.text = Array.from(row.cells).slice(0, header.length).filter((cell) => !cell.querySelector('span > a[target]'))
                .flatMap((cell) => words(cell.textContent)).join(' ');
        }
        /** The place the map opens round, when its block names one. */
        const home = places[data.home];
        let best = data.best.map((i) => places[i]);
        // The home is the last in the list. On the map it is before all: its name is written first, and its dot lies over the others.
        const rank = () => best.forEach((place, i) => { place.rank = i; place.turn = place === home ? -1 : i; });
        rank();

        // ---- what is asked for

        const sortSelect = $('.mapSort'), find = $('.mapFind > input');
        const asks = { find: '', kind: '', year: '', open: false, sort: sortSelect.options[0].value };
        const holds = (place, text) => words(text).every((word) => place.text.includes(word));
        /** Been to, yet to visit, or out of business: the home is one been to. */
        const kindOf = (place) => (place.look === 'wish' || place.look === 'defunct' ? place.look : 'been');
        /**
         * One out of business is no place to go to, and a map is looked at to choose one: it is not among the
         * places until it is asked for -- by its own button, by a year, where one went in it being a record
         * it is part of, or by words, which may be its name (since 2026-12-28). Where there is no button to
         * ask for them by, on a small map or on one of nothing else, they are there as the others are.
         */
        const apart = !data.mini && !!$('.mapKinds > button[data-kind="defunct"]');
        const there = apart ? places.filter((place) => place.look !== 'defunct') : places;
        const wanted = (place) => !apart || place.look !== 'defunct' || asks.kind === 'defunct' || !!asks.year || !!asks.find.trim();
        const passes = (place) => !place.out
            && wanted(place)
            && (!asks.kind || asks.kind === kindOf(place))
            && (!asks.year || place.years[asks.year] > 0)
            && (!asks.open || place.until > 0)
            && holds(place, asks.find);
        /** How often a place was gone to: in the year asked for, when one is. */
        const gone = (place) => (asks.year ? place.years[asks.year] || 0 : place.visits);
        /** The places that answer all of it. */
        let passing = there;
        /** Whether they are the ones that are there with nothing asked for. */
        const unasked = () => passing.length === there.length && passing.every((place, i) => place === there[i]);

        const orders = {
            score: (a, b) => a.rank - b.rank,
            near: (a, b) => a.metres - b.metres,
            often: (a, b) => gone(b) - gone(a) || a.rank - b.rank,
            lately: (a, b) => (b.last || '').localeCompare(a.last || '') || a.rank - b.rank,
        };
        const inOrder = () => {
            const answering = new Set(passing);
            const those = written.filter((place) => answering.has(place));
            return asks.sort === 'written' ? those : those.sort(orders[asks.sort]);
        };

        // ---- the map's view, and the list of the places in it

        let api = null, map = null, pins = null;    // Google's, once they are there
        let view = null;                            // { lat, lng, zoom }: none before the map has a size in the page
        let mover = '';                             // what moves the map now: 'asked' for a filter or a button, 'pick' for a place's window, or the reader
        let away = null;                            // the view the map left by itself for what is asked for
        let me = null;                              // where the reader is
        let picked = null, hot = null;              // the place opened, and the one pointed at

        // Google's button for the whole screen takes the map out of its place in the page, which stays as it was.
        const frame = () => { const whole = document.fullscreenElement; return canvas && whole && canvas.contains(whole) ? whole : canvas; };
        const size = () => { const shows = frame(); return { width: shows ? shows.clientWidth : 0, height: shows ? shows.clientHeight : 0 }; };
        const isSmall = () => size().width < small.width || size().height < small.height;
        const drawn = () => !!view && size().width > 0;

        let shown = written;
        /** The places of the list there is a choice among: the home is no place to choose, nor one that has gone out of business. */
        const choosable = () => shown.filter((place) => place !== home && place.look !== 'defunct');
        /** Whether it is another list than it was. */
        function showList() {
            const before = shown, onMap = drawn();
            shown = inOrder();
            if (onMap) {
                const seen = sightOf(view, size());
                shown = shown.filter((place) => seen(place.world));
            }
            const other = shown.length !== before.length || shown.some((place, i) => place !== before[i]);
            if (other) list.replaceChildren(...shown.map((place) => place.card));
            const [opening, closing] = onMap ? say('inSight').split('{places}') : ['', ''];
            const count = [opening, make('b', {}, say('count', { n: shown.length.toLocaleString() })), closing];
            const beyond = passing.length - shown.length;
            if (beyond > 0) {
                const others = make('button', { type: 'button', class: 'mapBeyond' }, say('outside', { n: beyond.toLocaleString() }));
                others.addEventListener('click', () => { away = null; fit(passing); });
                count.push(others);
            }
            $('.mapCount').replaceChildren(...count.filter(Boolean));
            $('.mapNone').hidden = shown.length > 0;
            if (any) any.disabled = !choosable().length;
            return other;
        }

        /** Back to the first of the list, whose places are others now, for a reader who was further down it. */
        function toStart() {
            if (!area) return;
            const stuckAt = (element) => { const { position, top } = getComputedStyle(element); return position === 'sticky' ? parseFloat(top) : NaN; };
            // Beside the map the list begins under the bar; below the map, under the map.
            const top = [stuckAt(head), stuckAt(area) + area.offsetHeight].find((px) => !Number.isNaN(px)) || 0;
            const past = side.getBoundingClientRect().top - top;
            if (past < -4) window.scrollBy({ top: past, behavior: 'instant' });
        }

        function goTo(newView) {
            view = newView;
            if (map) {
                mover = 'asked';
                map.moveCamera({ center: { lat: view.lat, lng: view.lng }, zoom: view.zoom });
            } else showList();
        }

        const edge = 50;                // the buttons at a map's top and at its right are 40px, and 10 from its edge

        /** The room to leave at each side of the map, so that no place it goes to is under a button. At first the map may go on under the window's edge, and they do not. */
        const clear = edge + 16;        // and half a dot
        function room(margin = 40) {
            const { width, height } = size();
            const under = Math.max(0, canvas.getBoundingClientRect().bottom - window.innerHeight);
            const aside = Math.min(margin + 40, width / 10);
            return {
                left: aside, right: Math.max(aside, clear),
                top: Math.max(clear, Math.min(margin + 30, height / 5)), bottom: Math.min(margin, height / 8) + (under < height / 2 ? under : 0),
            };
        }
        /** Shows these places, all of them. */
        function fit(which, margin) {
            if (which.length && size().width) goTo(viewOf(which, size(), room(margin)));
        }

        /** To what is asked for, when all of it is somewhere else; and back, when nothing is asked for any more. */
        function follow() {
            if (!drawn()) return;
            const seen = sightOf(view, size());
            if (passing.length && !passing.some((place) => seen(place.world))) {
                away = away || view;
                fit(passing);
            } else if (away && unasked()) {
                const back = away;
                away = null;
                goTo(back);
            }
        }

        // ---- the places on the map

        const ruler = document.createElement('canvas').getContext('2d');
        const popup = make('div', { class: 'mapPopup' });
        const here = make('div', { class: 'mapHere', title: say('here') });
        const moveTo = (element, { x, y }) => { element.style.transform = `translate(${Math.round(x)}px, ${Math.round(y)}px)`; };

        /** A place's dot, as its score has it: its colour, its size, what it says, and which lies over which. */
        function dress(place) {
            place.pin.classList.remove(...Object.keys(dotSizes));
            place.pin.classList.add('mapPin', place.look);
            place.pin.style.setProperty('--full', dotSizes[place.look] + 'px');
            place.pin.style.setProperty('--z', String(places.length - place.turn));
            place.pin.setAttribute('aria-label', place.sign.getAttribute('aria-label'));
            place.pin.firstElementChild.replaceChildren(...copies(place.sign));
        }

        function makePins() {
            const overlay = new api.OverlayView();
            const layer = make('div', { class: 'mapPins', style: `--small: ${smallDot}px` });
            let namedAt = null;             // the zoom the names were given their places at; none, for them to be given anew
            overlay.onAdd = () => {
                for (const place of best) {
                    // Not in the keyboard's way: it has the list, where each place is once.
                    place.pin = make('button', { type: 'button', tabindex: '-1' }, make('i'), make('b', {}, place.name));
                    dress(place);
                    place.latLng = new api.LatLng(place.lat, place.lng);
                    api.OverlayView.preventMapHitsFrom(place.pin);
                    // A map dragged by one of its dots brings the dot along, and the button's click with it.
                    let from = null;
                    place.pin.addEventListener('pointerdown', (e) => { from = e; });
                    place.pin.addEventListener('click', (e) => {
                        if (from && Math.hypot(e.clientX - from.clientX, e.clientY - from.clientY) > 6) return;
                        pick(place === picked ? null : place);
                    });
                    place.pin.addEventListener('pointerenter', () => point(place));
                    place.pin.addEventListener('pointerleave', () => point(null));
                    layer.append(place.pin);
                }
                overlay.getPanes().overlayMouseTarget.append(layer);
                overlay.getPanes().floatPane.append(popup);
            };
            overlay.onRemove = () => { layer.remove(); popup.remove(); };
            /** What the map shows, and what lies over it -- the buttons, Google's logo and its terms -- in the px of what is drawn on it. */
            const sightNow = (projection) => {
                const middle = map.getCenter(), drawnAt = projection.fromLatLngToDivPixel(middle), shownAt = projection.fromLatLngToContainerPixel(middle);
                const left = drawnAt.x - shownAt.x, top = drawnAt.y - shownAt.y, { width, height } = size(), at = frame().getBoundingClientRect();
                const over = all('.map .mapOver > button, .map .gm-control-active, .map .gm-style-cc, .map a:not(.mapPopup a)')
                    .map((element) => element.getBoundingClientRect()).filter((r) => r.width)
                    .map((r) => ({ left: r.left - at.left + left, right: r.right - at.left + left, top: r.top - at.top + top, bottom: r.bottom - at.top + top }));
                return { left, right: left + width, top, bottom: top + height, over };
            };
            overlay.draw = () => {
                const projection = overlay.getProjection(), zoom = map.getZoom();
                if (!projection || !best[0].pin) return;
                for (const place of passing) moveTo(place.pin, Object.assign(place, projection.fromLatLngToDivPixel(place.latLng)));
                if (namedAt !== zoom) {
                    namedAt = zoom;
                    const answering = new Set(passing), named = passing.slice().sort((a, b) => a.turn - b.turn), sight = sightNow(projection);
                    for (const place of places) place.pin.hidden = !answering.has(place);
                    // Where Google has them: between two whole zooms its scale is a little off 2 ** zoom, for the tiles' sake.
                    overlay.small = crowded(named, sight);
                    layer.classList.toggle('small', overlay.small);
                    ruler.font = getComputedStyle(best[0].pin.lastElementChild).font;
                    placeNames(named.map((place) => ({ x: place.x, y: place.y, radius: overlay.dot(place) / 2, width: ruler.measureText(place.name).width })), sight)
                        .forEach((where, i) => { named[i].pin.dataset.name = where; });
                }
                if (me) {
                    moveTo(here, projection.fromLatLngToDivPixel(new api.LatLng(me.lat, me.lng)));
                    if (!here.isConnected) layer.append(here);
                }
                if (picked) placePopup();
            };
            overlay.dot = (place) => (overlay.small ? smallDot : dotSizes[place.look]);
            overlay.again = () => { namedAt = null; if (overlay.getProjection()) overlay.draw(); };
            overlay.setMap(map);
            return overlay;
        }

        // ---- one place: pointed at in the list or on the map, and opened

        const mark = (place, name, on) => { for (const element of place ? [place.card, place.pin] : []) if (element) element.classList.toggle(name, on); };
        function point(place) {
            if (hot === place) return;
            mark(hot, 'hot', false);
            hot = place;
            mark(hot, 'hot', true);
        }

        const placePopup = () => moveTo(popup, { x: picked.x, y: picked.y - pins.dot(picked) / 2 - 16 });

        /** Google's own buttons, which it draws over whatever is on its map. */
        const googleButtons = () => { const shown = !picked || !isSmall(); return { zoomControl: shown, fullscreenControl: shown }; };

        /** Opens a place's window over its dot, or with no place closes the one that is open. */
        function pick(place, byKey) {
            const projection = pins && pins.getProjection();
            if (!projection) return;
            mark(picked, 'picked', false);
            picked = place;
            mark(picked, 'picked', true);
            popup.replaceChildren();
            box.classList.toggle('hasPick', !!picked);
            map.setOptions(googleButtons());
            if (!place) return;
            const { width, height } = size(), tight = isSmall(), opened = popupOf(place), dot = pins.dot(place);
            // On a map that is not small the buttons stay, over whatever is on it, and a window is clear of them: under
            // those at the top, where the parts of the country take a line or two, and beside those at the right.
            const top = tight ? 0 : Math.max(edge, $('.mapAreas').getBoundingClientRect().bottom - frame().getBoundingClientRect().top + 6);
            const right = tight ? 0 : edge;
            // What a window can take of the map's height: over the dot there are its edge and its arrow, and under
            // it the dot's name, but for a small map's.
            opened.style.setProperty('--room', Math.max(160, height - dot * 1.2 - (tight ? 48 : 76 + top)) + 'px');
            popup.append(opened);
            api.OverlayView.preventMapHitsAndGesturesFrom(opened);
            Object.assign(place, projection.fromLatLngToDivPixel(place.latLng));
            placePopup();
            // Into sight, with room for what has opened over it. The list stays as the reader has it.
            const at = projection.fromLatLngToContainerPixel(place.latLng);
            const tall = opened.offsetHeight + dot / 2 + 20 + top, half = opened.offsetWidth / 2 + 4, low = dot * .7 + (tight ? 4 : 28);
            const across = at.x < half ? at.x - half : at.x > width - right - half ? at.x - width + right + half : 0;
            const down = at.y > height - low ? at.y - height + low : at.y < tall ? at.y - Math.min(tall, height - low) : 0;
            if (across || down) {
                mover = 'pick';
                map.panBy(across, down);
            }
            // The map itself, where it does not stay in the window: on a phone on its side.
            const shown = canvas.getBoundingClientRect();
            if (shown.bottom < 100 || shown.top > window.innerHeight - 100) canvas.scrollIntoView({ block: 'nearest' });
            if (byKey) opened.querySelector('.popupClose').focus({ preventScroll: true });
        }
        function close() {
            const { sign } = picked;
            pick(null);
            sign.focus({ preventScroll: true });
        }

        let lucky = null;                           // the place chosen for the reader on a page with no map, where nothing opens
        const chooseWithoutMap = (place) => { mark(lucky, 'picked', false); lucky = place; mark(lucky, 'picked', true); };
        /**
         * Any one place of the list -- of what is asked for, in sight -- for a reader who cannot choose: opened
         * as one pressed is, and its row where it can be seen. Another than the one that is open, when there is another.
         */
        function pickAny() {
            const those = choosable(), others = those.filter((place) => place !== picked && place !== lucky);
            const among = others.length ? others : those;
            const place = among[Math.floor(Math.random() * among.length)];
            if (!place) return;
            if (pins) pick(place); else chooseWithoutMap(place);
            place.card.scrollIntoView({ block: 'nearest', behavior: 'instant' });
        }

        /** Everything a place's row says, for the window over its dot. */
        function popupOf(place) {
            const { cells } = place.row;
            const said = (i) => (i == null ? '' : cells[i].textContent.trim());
            const link = (href, text) => make('a', { href, target: '_blank', rel: 'noopener' }, text);
            const facts = [], links = [];
            const fact = (name, ...what) => facts.push(make('dt', {}, name), make('dd', {}, ...what));

            if (said(columns.address)) fact(say('address'), ...copies(cells[columns.address]));
            if (place.hours.length) {
                const { day } = clock(place.korean, new Date());
                const today = place.hours.filter(([on]) => on === day).map(([, from, to]) => `${timeText(from)}–${timeText(to)}`).join(', ');
                fact(say('today'), today || say('closedToday'), place.until ? ' ' : '', place.until ? openMark(place) : '');
            }
            if (place.visits) {
                const [before, after] = say('visited', { n: place.visits }).split('{day}');
                fact(say('visits'), before, make('a', { href: '/w/' + window.AhaWiki.PageNameUrl.encode(place.last) }, place.last), after);
            } else if (place.look === 'wish') fact(say('visits'), say('wish'));
            const told = [columns.name, columns.score, columns.address, columns.tag, columns.kind, columns.note];
            header.forEach((name, i) => {
                if (told.includes(i) || !said(i)) return;
                // A cell of web addresses has them numbered.
                const addresses = Array.from(cells[i].querySelectorAll('span > a[target]'));
                if (addresses.length) addresses.forEach((a, n) => links.push(link(a.href, addresses.length > 1 ? `${name} ${n + 1}` : name)));
                else {
                    fact(name, ...copies(cells[i]));
                    // The whole week's hours: on a small map today's are enough.
                    if (place.hours.length && i === columns.hours) facts.slice(-2).forEach((element) => element.classList.add('allHours'));
                }
            });

            const where = place.card.querySelector('.placeWhere');
            const query = encodeURIComponent([where && where.textContent, place.name].filter(Boolean).join(' '));
            // The maps a reader looks a place up on: for one in Korea the two that know it best, in the order the
            // owner asked for on 2026-12-29 (Kakao's was first until then), and Google's after them, which had
            // been only for a place abroad.
            const google = link('https://www.google.com/maps/search/?api=1&query=' + query, say('google'));
            const elsewhere = place.korean
                ? [link('https://map.naver.com/p/search/' + query, say('naver')), link(`https://map.kakao.com/link/map/${encodeURIComponent(place.name)},${place.lat},${place.lng}`, say('kakao')), google]
                : [google];

            const shut = make('button', { type: 'button', class: 'popupClose', title: say('close'), 'aria-label': say('close') }, make('i', { class: 'fas fa-xmark' }));
            shut.addEventListener('click', close);
            // What it is, and for a page the reader may change its rating, to be changed here.
            const kinds = [said(columns.kind), said(columns.tag)].filter((text, i, both) => text && both.indexOf(text) === i).join(' · ');
            const rating = columns.score == null ? null : cells[columns.score].querySelector('.ratingEdit');
            const about = [kinds, kinds && rating ? ' · ' : '', ...(rating ? ['★ ', rating.cloneNode(true)] : [])];
            const opened = make('div', { class: 'popupBox ' + place.look, role: 'dialog', 'aria-label': place.name },
                make('div', { class: 'popupText' },
                    make('div', { class: 'popupHead' },
                        place.sign.hasChildNodes() ? make('span', { class: 'mapBadge' }, ...copies(place.sign)) : '',
                        make('div', {}, place.card.querySelector('.placeName').firstElementChild.cloneNode(true), kinds || rating ? make('small', {}, ...about) : '')),
                    said(columns.note) ? make('p', {}, ...copies(cells[columns.note])) : '',
                    facts.length ? make('dl', {}, ...facts) : '',
                    make('div', { class: 'popupLinks' }, ...elsewhere, ...links)),
                shut);
            // Google keeps the clicks of what is on its map from the page, and AhaWiki.Rating.js listens there.
            opened.addEventListener('click', (e) => { const button = e.target.closest('button.ratingEdit'); if (button) window.AhaWiki.Rating.open(button); });
            return opened;
        }

        // ---- open now

        const openMark = (place) => make('span', { class: 'placeOpen' }, say('openUntil', { time: timeText(place.until) }));
        function tellTime() {
            const now = new Date();
            for (const place of places) {
                place.until = openUntil(place.hours, clock(place.korean, now));
                const facts = place.card.querySelector('.placeFacts'), old = facts.querySelector('.placeOpen');
                if (old) old.remove();
                if (place.until) facts.append(openMark(place));
            }
            const count = $('.mapOpen > small');
            if (count) count.textContent = places.filter((place) => place.until).length;
        }

        // ---- where the reader is

        /** How far each place is from a point -- where the reader is, or on a small map the place it is of: said beside its name, and in the table. */
        function tellFar(from) {
            for (const place of places) {
                place.metres = metres(from, place);
                const aside = place.card.querySelector('.placeAside'), old = aside.querySelector('.placeFar');
                if (old) old.remove();
                aside.prepend(make('span', { class: 'placeFar' }, distanceText(place.metres)));
                place.row.querySelector('td.distance').textContent = Math.round(place.metres).toLocaleString();
            }
            // Not updateAll, which has the table forget what is asked of its columns.
            $table.trigger('update', [true]);
        }

        function askWhere(then, otherwise) {
            if (!navigator.geolocation) { otherwise(); return; }
            navigator.geolocation.getCurrentPosition(({ coords }) => {
                me = { lat: coords.latitude, lng: coords.longitude };
                tellFar(me);
                if (pins) pins.again();
                then();
            }, otherwise, { enableHighAccuracy: true, timeout: 15000, maximumAge: 60000 });
        }

        /** The list from the nearest place on, and the map around the reader, as wide as it takes to hold the first three. */
        function aroundMe() {
            askWhere(() => {
                sortBy('near');
                if (picked) pick(null);
                away = null;
                const { width, height } = size();
                if (width) {
                    const c = worldOf(me);
                    const px = inOrder().slice(0, 3).map(({ world }) => Math.min((width / 2 - 30) / Math.abs(world.x - c.x), (height / 2 - 50) / Math.abs(world.y - c.y)));
                    goTo({ ...me, zoom: Math.max(2, Math.log2(Math.min(...px, 2 ** nearbyZoom))) });
                }
                showList();
                toStart();
                remember();
            }, () => {
                sortBy(asks.sort);
                window.alert(say('notHere'));
            });
        }

        // ---- the table, whose filters are what is asked of a column

        const filtersNow = () => Array.from(table.config.lastSearch || [], (value) => value || '');
        function filterBy(i, value) {
            const now = filtersNow();
            while (now.length < table.config.columns) now.push('');
            now[i] = value;
            // Not setFilters(), which does nothing when the last filter is taken off.
            $table.trigger('search', [now]);
        }
        const readTable = () => { for (const place of places) place.out = place.row.classList.contains('filtered'); };

        // The columns with buttons of their own in the bar.
        const groups = [[$('.mapTags'), columns.tag], [$('.mapScores'), columns.score]].filter(([group]) => group);
        const choices = (group) => Array.from(group.tagName === 'SELECT' ? group.options : group.children);
        const valueOf = (choice) => (choice.tagName === 'OPTION' ? choice.value : choice.dataset.value);

        /** The buttons say what is asked for. A filter of a column with no button for it is one itself, to take it off. */
        function tellAsks() {
            const now = filtersNow();
            for (const [group, i] of groups) {
                const held = choices(group).find((choice) => valueOf(choice) === now[i]);
                if (group.tagName === 'SELECT') {
                    group.value = held ? now[i] : '';
                    group.classList.toggle('asked', !!held);
                } else for (const button of group.children) press(button, button === held);
                if (held) now[i] = '';
            }
            $('.mapOthers').replaceChildren(...now.flatMap((value, i) => {
                if (!value) return [];
                const th = table.config.$headerIndexed[i];
                const button = make('button', { type: 'button', 'aria-pressed': 'true' }, `${th ? th.text().trim() : ''}: ${value}`, make('i', { class: 'fas fa-xmark' }));
                button.addEventListener('click', () => filterBy(i, ''));
                return [button];
            }));
            for (const button of all('.mapKinds > button')) press(button, button.dataset.kind === asks.kind);
            if (yearSelect) {
                yearSelect.value = asks.year;
                yearSelect.classList.toggle('asked', !!asks.year);
            }
            if ($('.mapOpen')) press($('.mapOpen'), asks.open);
        }

        /** Each row says how often its place was gone to and when last: in the year asked for, how often in that year. */
        function tellYear() {
            for (const place of places) {
                const [times, when] = asks.year ? [say('times', { n: gone(place) }), asks.year] : place.said;
                if (place.times) place.times.textContent = times;
                if (place.when) place.when.textContent = when;
            }
        }

        /** What is asked for goes into the page's address, to be kept, handed on and come back to. */
        let begun = false;
        function remember() {
            // Not a small map's: it is under a page that is about something else, and has nothing to ask for.
            if (!begun || !data.draw || data.mini) return;
            const url = new URL(window.location.href), now = filtersNow();
            // What says so already is left as it is written: a parameter set or taken out writes all of them anew.
            const put = (name, value) => {
                if ((url.searchParams.get(name) || '') === value) return;
                if (value) url.searchParams.set(name, value); else url.searchParams.delete(name);
            };
            header.forEach((name, i) => { if (name) put(name, now[i] || ''); });
            put('mapFind', asks.find.trim());
            put('mapKind', asks.kind);
            put('mapYear', asks.year);
            put('mapOpen', asks.open ? 'now' : '');
            put('mapSort', asks.sort === sortSelect.options[0].value ? '' : asks.sort);
            put('mapView', body.hidden ? 'table' : '');
            if (url.href !== window.location.href) window.history.replaceState(window.history.state, '', url);
        }

        function sortBy(sort) {
            asks.sort = sort;
            sortSelect.value = sort;
        }

        /** What is asked for has changed: the rows, the dots and the list are those that answer it. */
        function changed() {
            const before = passing;
            passing = places.filter(passes);
            for (const place of places) place.row.classList.toggle('mapOut', !place.out && !passes(place));
            tellAsks();
            if (before.length !== passing.length || before.some((place, i) => place !== passing[i])) {
                if (picked && !passing.includes(picked)) pick(null);
                if (lucky && !passing.includes(lucky)) chooseWithoutMap(null);
                if (pins) pins.again();
                follow();
                showList();
                toStart();
            }
            remember();
        }

        // ---- the buttons

        const pressed = (group, does) => { if (group) group.addEventListener('click', (e) => { const button = e.target.closest('button'); if (button) does(button); }); };
        const around = (selector) => { const button = $(selector); return button && button.parentNode; };
        let typing = 0;
        find.addEventListener('input', (e) => {
            clearTimeout(typing);
            // A Korean syllable half typed may be found nowhere: the list waits a moment for the rest of it.
            const half = e.isComposing && !places.some((place) => holds(place, find.value));
            typing = setTimeout(() => { asks.find = find.value; changed(); }, half ? 900 : 150);
        });
        pressed($('.mapKinds'), (button) => { asks.kind = button.dataset.kind; changed(); });
        if (yearSelect) {
            yearSelect.addEventListener('change', () => {
                asks.year = yearSelect.value;
                tellYear();
                changed();
                // The same places may be in another order: the ones gone to most often in that year first.
                showList();
            });
        }
        pressed(around('.mapOpen'), () => { asks.open = !asks.open; changed(); });
        for (const [group, i] of groups) {
            if (group.tagName === 'SELECT') group.addEventListener('change', () => filterBy(i, group.value));
            else pressed(group, (button) => filterBy(i, button.getAttribute('aria-pressed') === 'true' ? '' : button.dataset.value));
        }
        sortSelect.addEventListener('change', () => {
            if (sortSelect.value === 'near' && !me) { aroundMe(); return; }
            sortBy(sortSelect.value);
            showList();
            toStart();
            remember();
        });
        pressed($('.mapViews'), (button) => {
            const asTable = button.dataset.view === 'table';
            body.hidden = asTable;
            $('.tableArea').hidden = !asTable;
            for (const each of button.parentNode.children) press(each, each === button);
            // The list is not there to choose from.
            if (any) any.parentNode.hidden = asTable;
            // Set up out of sight, its columns had no widths to be kept at.
            if (asTable) window.jQuery.tablesorter.fixColumnWidth(table);
            remember();
        });
        pressed($('.mapAreas'), (button) => {
            if (picked) pick(null);
            away = null;
            if (button.dataset.area) fit(data.areas[button.dataset.area].map((i) => places[i]), 90);
            else fit(places);
        });
        pressed(around('.mapNear'), aroundMe);
        if (any) any.addEventListener('click', pickAny);
        let shops = false;
        pressed(around('.mapShops'), (button) => {
            shops = !shops;
            press(button, shops);
            map.setOptions({ styles: stylesNow(shops) });
        });

        const placeAt = (e) => { const card = e.target.closest('.mapPlace'); return card ? places[card.dataset.i] : null; };
        list.addEventListener('pointerover', (e) => point(placeAt(e)));
        list.addEventListener('pointerleave', () => point(null));
        // Where the keyboard is. A window closed with the mouse gives its row the focus too, and its dot is not to stay as one pointed at.
        list.addEventListener('focusin', (e) => { if (e.target.matches(':focus-visible')) point(placeAt(e)); });
        list.addEventListener('focusout', () => point(null));
        list.addEventListener('click', (e) => {
            const place = placeAt(e);
            // A name marked with the mouse, to be copied, is no press.
            if (!place || e.target.closest('a') || String(window.getSelection())) return;
            pick(place === picked ? null : place, e.detail === 0);
        });
        box.addEventListener('keydown', (e) => { if (e.key === 'Escape' && picked && !e.defaultPrevented) close(); });

        const sync = $('.refreshLink');
        if (sync) sync.addEventListener('click', () => readSheetAgain(sync));

        // ---- begin: the table, then what the address asks for

        const from = new URL(window.location.href).searchParams;
        if (data.draw && !data.mini) {
            asks.find = from.get('mapFind') || '';
            asks.kind = all('.mapKinds > button').map((button) => button.dataset.kind).find((kind) => kind === from.get('mapKind')) || '';
            asks.year = (yearSelect ? Array.from(yearSelect.options, (option) => option.value) : []).find((year) => year && year === from.get('mapYear')) || '';
            asks.open = !!$('.mapOpen') && from.get('mapOpen') === 'now';
            const sort = Array.from(sortSelect.options, (option) => option.value).find((value) => value === from.get('mapSort'));
            if (sort && sort !== 'near') asks.sort = sort;
        }
        find.value = asks.find;
        tellYear();
        sortBy(asks.sort);

        // The table is set up when the page is, as the other sortable tables are. Until 2026-12-21 it was
        // set up in the map's callback, and had no sorting or filter at all when its map did not load.
        window.AhaWiki.Tablesorter.setUp($table, {
            widthFixed: true,
            widgetOptions: { filter_onlyAvail: 'onlyAvail', filter_matchType: { input: 'match', select: 'exact' }, filter_functions: filterFunctions(filters) },
        }).on('filterEnd', () => { readTable(); changed(); });
        // A #!Query map comes sorted by the server; its column is marked so, as a #!Query table's is.
        window.AhaWiki.Tablesorter.markServerSort(table);
        // A small map is of one place and those near it, which come the nearest first: each says how far it is from there.
        if (data.mini && home) tellFar(home);

        const bar = $('.mapBar');
        const watch = (element, does) => { if (window.ResizeObserver) new ResizeObserver(does).observe(element); };
        watch(bar, () => box.style.setProperty('--map-bar', bar.offsetHeight + 'px'));

        tellTime();
        readTable();
        changed();
        showList();
        begun = true;

        /** The list is all there is, and is of all the places: Google did not come, or does not take the site's key, or this is a preview. */
        function withoutMap() {
            box.classList.add('noMap');
            for (const place of places) place.sign.disabled = true;
            if (!canvas || !canvas.isConnected) return;
            api = map = pins = view = picked = null;
            box.classList.remove('hasPick');
            canvas.remove();
            area.replaceChildren(make('p', { class: 'mapNotDrawn' }, say('noMap')));
            showList();
        }

        maps.push({
            box,
            withoutMap,
            minute: () => {
                tellTime();
                if (asks.open) changed();
            },
            /** A page has another rating: in the list, on the map, in the window over it and in the table. */
            rated: (page, rating) => {
                // The home has its sign and no score, and so has a place that has gone out of business.
                const those = places.filter((place) => place.name === page && place !== home && place.look !== 'defunct');
                if (!those.length) return;
                for (const place of those) {
                    const was = place.look, text = rating.replace(/\.0$/, '');
                    place.score = parseFloat(rating) || 0;
                    place.look = (data.looks.find(([least]) => place.score >= least) || [0, 'unscored'])[1];
                    for (const holder of [place.card, place.row, ...(place === picked ? [popup] : [])]) {
                        for (const element of [holder, ...holder.querySelectorAll('.' + was)]) element.classList.replace(was, place.look);
                        for (const badge of holder.querySelectorAll('.mapBadge')) badge.textContent = text;
                        for (const button of holder.querySelectorAll('.ratingEdit')) {
                            if (button.dataset.rating === rating) continue;
                            button.dataset.rating = button.textContent = rating;
                            if (holder === place.row) $table.trigger('updateCell', [button.closest('td'), false]);
                        }
                    }
                    place.sign.setAttribute('aria-label', [place.name, text].filter(Boolean).join(' ') + ', ' + place.sign.title);
                }
                best = best.slice().sort((a, b) => (a === home) - (b === home) || (a.look === 'defunct') - (b.look === 'defunct') || (a.look === 'wish') - (b.look === 'wish') || b.score - a.score || b.visits - a.visits);
                rank();
                if (!pins || !best[0].pin) return;
                places.forEach(dress);
                pins.again();
            },
        });
        ticking = ticking || setInterval(() => { if (!document.hidden) tell('minute'); }, 60000);

        // ---- and the map

        if (!data.draw) {
            withoutMap();
            return;
        }

        // Come back to with the browser's Back, or loaded again: as it was left, and with the way back it had. A map nobody has moved
        // is not kept: it opens by its rule again, which may have another view by then, for a home its block names or for a window of another size.
        const kept = ((window.history.state || {}).movedMaps || {})[index];
        let first = null;                           // the view it opened with by that rule
        function keep() {
            const state = window.history.state || {}, moved = first && sameView(first, view) ? undefined : { view, away };
            // Safari takes a hundred of these in half a minute, and no more.
            try { window.history.replaceState({ ...state, movedMaps: { ...state.movedMaps, [index]: moved } }, ''); } catch (e) { /* the next one */ }
        }

        // A finger or a wheel on a map that fills its part of the window moves the map: the list beside it
        // or under it is where the page is scrolled. Over a small one the page scrolls.
        const gestures = () => ({ gestureHandling: canvas.clientHeight > window.innerHeight * 0.7 || side.offsetWidth > body.offsetWidth * 0.8 ? 'greedy' : 'cooperative' });

        function drawMap() {
            mover = 'asked';
            map = new api.Map(canvas, {
                center: { lat: view.lat, lng: view.lng },
                zoom: view.zoom,
                isFractionalZoomEnabled: true,
                styles: stylesNow(shops),
                backgroundColor: getComputedStyle(canvas).backgroundColor,
                clickableIcons: false,
                mapTypeControl: false,
                streetViewControl: false,
                cameraControl: false,
                fullscreenControlOptions: { position: api.ControlPosition.TOP_RIGHT },
                ...googleButtons(),
                ...gestures(),
            });
            const near = $('.mapNear');
            // Beside Google's button for the whole screen; an iPhone's browser has no such thing, nor the map the button.
            canvas.classList.toggle('noFullscreen', !document.fullscreenEnabled && !document.webkitFullscreenEnabled);
            map.controls[api.ControlPosition.TOP_LEFT].push($('.mapAreas'));
            map.controls[api.ControlPosition.TOP_RIGHT].push(near.parentNode);
            map.controls[api.ControlPosition.RIGHT_BOTTOM].push(around('.mapShops'));
            pins = makePins();
            // Google puts all the buttons on the map once its tiles are there, and they come back when a place is closed on a small one.
            watch(near, () => { if (pins && near.offsetWidth) pins.again(); });
            map.addListener('click', () => { if (picked) pick(null); });
            map.addListener('dragstart', () => { mover = ''; });
            map.addListener('idle', () => {
                // Google may refuse the key with the map drawn.
                if (!map) return;
                const was = view, by = mover;
                view = { lat: map.getCenter().lat(), lng: map.getCenter().lng(), zoom: map.getZoom() };
                mover = '';
                // Moved by the reader, it is where the reader wants it. It can come to rest twice and be moved once: when its size is another, for one.
                if (!by && !sameView(was, view)) away = null;
                keep();
                // While the map moves, the names go with it as they are; at rest each is whole again.
                pins.again();
                if (by !== 'pick' && showList()) toStart();
            });
            window.AhaWikiD3CanvasControls.whileInPage(canvas, {
                theme: () => { if (map) map.setOptions({ styles: stylesNow(shops) }); },
                fonts: () => { if (pins) pins.again(); },
            });
        }

        const measure = () => {
            box.classList.toggle('smallMap', isSmall());
            if (map) map.setOptions({ ...googleButtons(), ...gestures() });
        };
        canvas.addEventListener('fullscreenchange', measure);
        // The first view, once there is a size to reckon it by: a map behind its table has none.
        watch(canvas, () => {
            if (!size().width) return;
            measure();
            if (!view) {
                if (kept) {
                    away = kept.away;
                    goTo(kept.view);
                    return;
                }
                // A small map holds all of its few places, which are near one another.
                if (data.mini) fit(places);
                else if (home) {
                    goTo(viewRound(home, places, size(), room()));
                    follow();
                } else fit(passing.length && !unasked() ? passing : crowd(there));
                first = view;
                return;
            }
            follow();
            showList();
        });
        if (places.length) {
            const near = new IntersectionObserver((entries) => {
                if (!entries.some((entry) => entry.isIntersecting)) return;
                near.disconnect();
                googleMaps(data.key).then((google) => {
                    if (!canvas.isConnected) return;
                    api = google;
                    drawMap();
                }).catch((error) => {
                    console.error(error);
                    withoutMap();
                });
            }, { rootMargin: '600px' });
            near.observe(canvas);
        }

        // How far each place is, for a reader who has let the wiki know where they are before.
        if (navigator.permissions) {
            navigator.permissions.query({ name: 'geolocation' }).then(({ state }) => {
                if (state !== 'granted') return;
                if (from.get('mapSort') === 'near') aroundMe();
                else askWhere(showList, () => {});
            }, () => {});
        }
    }

    /** Reads a map's Google Spreadsheet again, and shows the page that has it. */
    function readSheetAgain(button) {
        const { action, csrf, page, url, sheet, confirm, unchanged, failed } = button.dataset;
        if (!window.confirm(confirm)) return;
        const said = (text) => { window.AhaWiki.Loader.close(); window.alert(text); };
        window.AhaWiki.Loader.open();
        fetch(csrf, { credentials: 'same-origin' }).then((response) => response.json()).then((token) => fetch(action, {
            method: 'POST',
            credentials: 'same-origin',
            headers: { 'Csrf-Token': token.value, 'Content-Type': 'application/x-www-form-urlencoded; charset=UTF-8' },
            body: new URLSearchParams({ pageName: page, url, sheetName: sheet }).toString(),
        })).then((response) => response.text().then((text) => {
            // A refusal comes with its reason, unless it is that the page may not be written.
            if (!response.ok) said((response.status === 403 && text) || failed);
            else if (text === 'NotChanged') said(unchanged);
            else window.location.reload();
        })).catch(() => said(failed));
    }

    const initAll = (root) => (root || document).querySelectorAll('script.mapData[data-map-id]').forEach(setUp);

    window.AhaWiki = window.AhaWiki || {};
    window.AhaWiki.Map = { initAll, worldOf, placeOf, metres, distanceText, crowd, viewOf, viewRound, sightOf, placeNames, crowded, clock, openUntil, timeText, filterFunctions };

    document.addEventListener('DOMContentLoaded', () => initAll(document));
    // A rating set in the table, in the page or in the window over a dot (AhaWiki.Rating.js).
    document.addEventListener('ahawiki:ratingSaved', ({ detail }) => tell('rated', detail.page, detail.rating));
    // Google calls this when it does not take the site's key.
    window.gm_authFailure = () => tell('withoutMap');
})();
