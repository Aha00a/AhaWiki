// A stand-in for Google's Maps JavaScript API: what public/js/AhaWiki.Map.js asks of it, and no more.
//
// A harness has no key for Google, and a map it drew would be one the wiki pays for. This one is a
// grid that can be dragged and zoomed, and it can be asked where it has put things. What a page counts
// on in Google's it does as Google's does: what a script draws on the map is in panes that move with
// it; a click on something handed to preventMapHitsFrom goes no further than that thing, so neither
// the map nor the page hears of it; `idle` comes once the map has come to rest; and its own buttons,
// for the zoom and for the whole screen, stand in its corners.
//
// And what was found on the real one, on 2026-12-26, that this one did otherwise until then: all that
// is on the map is 11px Arial unless it says so itself; the buttons, the page's own among them, are
// put on it a tenth of a second after it is there; the one for the whole screen goes under those at the
// top right unless it is asked for there, and is not there at all in a browser that has no whole screen,
// as an iPhone's; its logo and its terms are links that open a window of their own; and between two
// whole zooms its tiles are a whole number of px wide, so that its scale is up to 0.2% off.
//
// Loaded after AhaWiki.ScriptLoader.js, it answers for Google's script when the page asks for that, as
// the network would; with window.googleDoesNotCome set, as a network that does not reach Google.
// Where a place is on the map it asks AhaWiki.Map.js (worldOf, placeOf), whose arithmetic
// test/map.places.test.mjs holds against the example in Google's own documentation.
(function () {
    'use strict';

    const worldOf = (at) => window.AhaWiki.Map.worldOf(at), placeOf = (at) => window.AhaWiki.Map.placeOf(at);
    /** For the harness: the maps drawn so far. */
    const made = window.StandInMaps = [];

    const element = (className, style, ...children) => {
        const e = document.createElement('div');
        e.className = className;
        Object.assign(e.style, style);
        e.append(...children);
        return e;
    };

    class LatLng {
        constructor(lat, lng) { this.at = { lat, lng }; }
        lat() { return this.at.lat; }
        lng() { return this.at.lng; }
    }
    const plain = (at) => (at instanceof LatLng ? at.at : { lat: at.lat, lng: at.lng });

    const ControlPosition = { TOP_LEFT: 1, TOP_RIGHT: 3, RIGHT_TOP: 7, RIGHT_BOTTOM: 9 };
    /** How many px wide the square of the world is at a zoom, by 256. */
    const scaleOf = (zoom) => { const whole = Math.round(zoom); return Math.round(256 * 2 ** (zoom - whole)) / 256 * 2 ** whole; };

    class StandInMap {
        constructor(div, options) {
            this.div = div;
            this.options = {};
            this.listeners = {};
            this.overlays = new Set();
            this.moving = 0;
            const { lat, lng } = plain(options.center);
            this.at = worldOf({ lat, lng });
            this.zoom = options.zoom;

            div.style.position = 'relative';
            div.style.overflow = 'hidden';
            const pane = (z) => element('', { position: 'absolute', left: 0, top: 0, zIndex: z });
            this.panes = { overlayMouseTarget: pane(1), floatPane: pane(2) };
            this.moved = element('', { position: 'absolute', left: 0, top: 0, zIndex: 1 }, this.panes.overlayMouseTarget, this.panes.floatPane);
            // As Google's own buttons are: 40px, and 10px from the map's edges.
            const button = (label, does, className = '') => {
                const b = document.createElement('button');
                b.className = 'gm-control-active' + className;
                Object.assign(b.style, { display: 'block', width: '40px', height: '40px', border: 0, background: '#fff', font: '20px/1 sans-serif' });
                b.type = 'button';
                b.title = label;
                b.textContent = { 'Zoom in': '+', 'Zoom out': '−' }[label] || '⛶';
                b.addEventListener('click', (e) => { e.stopPropagation(); does(); });
                return b;
            };
            const corner = (style) => {
                const e = element('gm-corner', { display: 'flex', ...style });
                return { element: e, push: (control) => e.prepend(control) };
            };
            const gap = (className, ...buttons) => element('gm-own' + className, { margin: '10px', boxShadow: '0 1px 4px rgba(0,0,0,.3)' }, ...buttons);
            this.own = {
                fullscreenControl: gap('', button('Toggle fullscreen view', () => {}, ' gm-fullscreen-control')),
                zoomControl: gap(' gm-bundled-control', button('Zoom in', () => this.look(this.at, this.zoom + 1)), button('Zoom out', () => this.look(this.at, this.zoom - 1))),
            };
            this.controls = {
                [ControlPosition.TOP_LEFT]: corner({ position: 'absolute', zIndex: 2, left: 0, top: 0 }),
                [ControlPosition.TOP_RIGHT]: corner({}),
                [ControlPosition.RIGHT_TOP]: corner({ flexDirection: 'column' }),
                [ControlPosition.RIGHT_BOTTOM]: corner({ position: 'absolute', zIndex: 2, right: 0, bottom: '14px', flexDirection: 'column' }),
            };
            const { position = ControlPosition.RIGHT_TOP } = options.fullscreenControlOptions || {};
            if (document.fullscreenEnabled) this.controls[position].push(this.own.fullscreenControl);
            this.controls[ControlPosition.RIGHT_BOTTOM].push(this.own.zoomControl);
            const at = (position) => this.controls[position].element;
            const link = (className, style, text) => {
                const a = document.createElement('a');
                Object.assign(a, { href: 'https://maps.google.com/maps', target: '_blank', rel: 'noopener', textContent: text });
                Object.assign(a.style, { display: 'block' });
                return element(className, { position: 'absolute', bottom: 0, zIndex: 2, overflow: 'hidden', ...style }, a);
            };
            this.root = element('gm-style', { position: 'absolute', inset: 0, overflow: 'hidden', cursor: 'grab', touchAction: 'none', font: '400 11px Roboto, Arial, sans-serif' }, this.moved);
            div.append(this.root);
            setTimeout(() => this.root.append(
                at(ControlPosition.TOP_LEFT), at(ControlPosition.RIGHT_BOTTOM),
                element('', { position: 'absolute', zIndex: 2, right: 0, top: 0, display: 'flex', flexDirection: 'column', alignItems: 'flex-end' }, at(ControlPosition.TOP_RIGHT), at(ControlPosition.RIGHT_TOP)),
                link('', { left: '5px', width: '66px', height: '26px' }, 'Google'), link('gm-style-cc', { right: 0, width: '34px', height: '14px' }, 'Terms'),
            ), 100);
            this.setOptions(options);
            this.takeHand();
            new ResizeObserver(() => this.look(this.at, this.zoom)).observe(div);
            this.look(this.at, this.zoom, true);
            made.push(this);
        }

        // ---- what a script asks

        getDiv() { return this.div; }
        getZoom() { return this.zoom; }
        getCenter() { const { lat, lng } = placeOf(this.at); return new LatLng(lat, lng); }
        setOptions(options) {
            Object.assign(this.options, options);
            for (const [name, own] of Object.entries(this.own)) own.hidden = this.options[name] === false;
            this.draw();
        }
        moveCamera({ center, zoom }) { this.look(center ? worldOf(plain(center)) : this.at, zoom == null ? this.zoom : zoom); }
        panBy(x, y) { const px = scaleOf(this.zoom); this.look({ x: this.at.x + x / px, y: this.at.y + y / px }, this.zoom); }
        addListener(name, does) { (this.listeners[name] = this.listeners[name] || []).push(does); }

        // ---- what it does

        say(name) { (this.listeners[name] || []).forEach((does) => does()); }
        /** Looks at a point of the world from a zoom; what is drawn on it is placed anew when the zoom is another. */
        look(at, zoom, first) {
            const again = first || zoom !== this.zoom;
            this.at = at;
            this.zoom = zoom;
            if (again) this.origin = { x: at.x * scaleOf(zoom), y: at.y * scaleOf(zoom) };
            this.draw();
            if (again) this.overlays.forEach((overlay) => overlay.draw());
            clearTimeout(this.moving);
            this.moving = setTimeout(() => { this.moving = 0; this.say('idle'); }, 20);
        }
        middle() { const px = scaleOf(this.zoom); return { x: this.at.x * px, y: this.at.y * px }; }
        draw() {
            if (!this.root || !this.origin) return;
            const { x, y } = this.middle(), width = this.div.clientWidth / 2, height = this.div.clientHeight / 2;
            this.moved.style.transform = `translate(${this.origin.x - x + width}px, ${this.origin.y - y + height}px)`;
            const dark = JSON.stringify(this.options.styles || '').includes('#1a1e25'), line = dark ? '#2a303a' : '#ffffff';
            this.root.style.background = `repeating-linear-gradient(${line} 0 3px, transparent 3px 96px) 0 ${-y % 96}px, repeating-linear-gradient(90deg, ${line} 0 3px, transparent 3px 96px) ${-x % 96}px 0, ${dark ? '#1a1e25' : '#f3f2ef'}`;
        }
        takeHand() {
            let from = null, dragged = false;
            this.root.addEventListener('pointerdown', (e) => { from = { x: e.clientX, y: e.clientY }; dragged = false; });
            window.addEventListener('pointermove', (e) => {
                if (!from || !e.buttons) return;
                const x = from.x - e.clientX, y = from.y - e.clientY;
                if (!dragged && Math.hypot(x, y) < 4) return;
                if (!dragged) { dragged = true; this.say('dragstart'); }
                from = { x: e.clientX, y: e.clientY };
                this.panBy(x, y);
            });
            window.addEventListener('pointerup', () => { from = null; });
            this.root.addEventListener('click', () => { if (!dragged) this.say('click'); });
            this.root.addEventListener('wheel', (e) => {
                e.preventDefault();
                this.look(this.at, Math.max(2, Math.min(21, this.zoom - Math.sign(e.deltaY) / 2)));
            }, { passive: false });
        }
    }

    const stop = (names) => (target) => names.forEach((name) => target.addEventListener(name, (e) => e.stopPropagation()));
    const hits = ['click', 'dblclick', 'contextmenu'];
    class OverlayView {
        static preventMapHitsFrom(target) { stop(hits)(target); }
        static preventMapHitsAndGesturesFrom(target) { stop([...hits, 'pointerdown', 'mousedown', 'touchstart', 'wheel'])(target); }
        setMap(map) {
            this.map = map;
            map.overlays.add(this);
            // Google's asks for it once the map is ready, not at once.
            setTimeout(() => { this.ready = true; this.onAdd(); this.draw(); }, 0);
        }
        getPanes() { return this.map.panes; }
        getProjection() {
            if (!this.ready) return undefined;
            const { map } = this;
            const from = (latLng, origin) => { const p = worldOf(plain(latLng)), px = scaleOf(map.zoom); return { x: p.x * px - origin.x, y: p.y * px - origin.y }; };
            return {
                fromLatLngToDivPixel: (latLng) => from(latLng, map.origin),
                fromLatLngToContainerPixel: (latLng) => {
                    const { x, y } = map.middle();
                    return from(latLng, { x: x - map.div.clientWidth / 2, y: y - map.div.clientHeight / 2 });
                },
            };
        }
    }

    const maps = { Map: StandInMap, LatLng, OverlayView, ControlPosition, importLibrary: () => Promise.resolve(maps) };
    const load = window.AhaWiki.loadScript;
    window.AhaWiki.loadScript = async (url) => {
        if (!url.startsWith('https://maps.googleapis.com/maps/api/js?')) return load(url);
        await new Promise((come) => setTimeout(come, 50));
        if (window.googleDoesNotCome) throw new Error(`${url} did not load`);
        window.google = { maps };
        window[new URL(url).searchParams.get('callback')]();
    };
})();
