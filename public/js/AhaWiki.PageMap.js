// Draws [[PageMap]]: the wiki's pages as a map, each group of pages tied to each other a region of a
// colour, under a name.
//
// What app/views/macros/PageMap.scala.html writes is the canvas, three buttons, and a
// <script type="application/json" class="pageMapData"> with the groups, what most pages of each are
// (kinds) or what a group is called that goes by no page (titles), the links, the pages that have a value in common -- an actor, a series -- and how much
// each page is tied, which the server finds (logics.wikis.PageGroups, MacroPageMap). Here they are
// laid out and drawn. The view, the fingers and the mouse are every graph's
// (AhaWiki.D3CanvasControls.js).
//
// It is a map and not a graph like #!Graph's. A page has its place and keeps it: pressed and moved,
// the map moves. The whole of it is in sight at first. And a name is written only where it lies on
// no other, the most linked pages first, so zooming in brings out more of them. Until 2026-12-26
// PageMap was #!Graph's drawing, with every name at once: wiki page MacroPageMap has the why.
//
// initAll(root) draws every map under root not drawn yet: on the page once it has loaded, and on the
// edit screen's preview after each drawing of it (Wiki/edit.page.js).
(function () {
    'use strict';

    // The layout's own measures, which the zoom multiplies.
    const landRadius = 24;          // how far a region reaches around each of its pages
    // On the screen, in px.
    const landMargin = 3;           // and further, however far the map is zoomed out
    const edge = { x: 40, y: 10 };  // kept free around the whole map, for names; less on a phone, below
    const barHeight = 46;           // the buttons at the foot, and the edge under them (adjacent.less)
    const nameSize = 11.5;
    const nameLength = 26;          // letters; a longer name is cut, except a region's
    const reach = 7;                // how near a small dot the mouse or a finger has to be

    const largestWhole = 1.6;       // a small wiki is not blown up to fill the canvas
    const sliceMs = 12;             // of layout at a time: the page stays usable meanwhile
    const redrawMs = 200;           // between two pictures of a map taking shape

    // Hues far apart for groups that follow each other in size, whatever their number.
    const hueOf = (group) => (group * 137.5 + 230) % 360;
    const palettes = {
        light: { land: '0.955 0.03', dot: '0.58 0.14', line: '0.72 0.06', heading: '0.36 0.11' },
        dark: { land: '0.27 0.045', dot: '0.72 0.12', line: '0.6 0.07', heading: '0.88 0.08' }
    };
    const colour = (lightnessAndChroma, group, alpha) => `oklch(${lightnessAndChroma} ${hueOf(group)} / ${alpha === undefined ? 1 : alpha})`;

    // The pages and what ties them, from what the server wrote.
    function read(data) {
        const pages = [];
        data.groups.forEach((names, group) => names.forEach((name, place) => pages.push({
            id: name, group, first: place === 0, tied: new Set(), weight: data.weights[pages.length]
        })));
        const links = [];
        const tie = (a, b, isLink) => {
            if (pages[a].tied.has(pages[b])) return;
            pages[a].tied.add(pages[b]);
            pages[b].tied.add(pages[a]);
            links.push({ source: pages[a], target: pages[b], within: pages[a].group === pages[b].group, isLink });
        };
        data.links.forEach(([a, b]) => tie(a, b, true));
        data.shared.forEach((places) => places.forEach((a, i) => places.slice(i + 1).forEach((b) => tie(a, b, false))));
        pages.forEach((page) => { page.radius = 1.8 + Math.sqrt(page.weight) * 1.15; });
        const sizes = data.groups.map((names) => names.length);
        // A region under ten pages is one of many on a large map, and its name waits its turn with the rest.
        const headed = sizes.map((size) => size >= 10 || (sizes.length <= 12 && size >= 3));
        pages.forEach((page) => {
            page.heading = page.first && headed[page.group] && !data.titles[page.group];
            page.title = page.heading && data.kinds[page.group] ? data.kinds[page.group] + ' · ' + page.id : page.id;
        });
        // The order names are written in: a region's own, then the most tied.
        const byRank = pages.slice().sort((a, b) => (b.heading - a.heading) || (b.weight - a.weight));
        // Sorted out once: a map is drawn at every step of the mouse that moves it.
        const pagesOf = sizes.map(() => []), linksOf = sizes.map(() => []);
        pages.forEach((page) => pagesOf[page.group].push(page));
        links.forEach((link) => { if (link.within) linksOf[link.source.group].push(link); });
        // Between regions only links are drawn. Films share actors across the whole map, and a line
        // for each would be a veil over it; pointed at, a film shows its own.
        const linksBetween = links.filter((link) => !link.within && link.isLink);
        const titles = data.titles.map((text, group) => ({ text, group })).filter((title) => title.text);
        return { pages, links, sizes, titles, byRank, pagesOf, linksOf, linksBetween };
    }

    // Where each region goes: the regions as discs that do not overlap, those with links between them
    // near each other, spread as wide as the canvas is, or as high.
    function placeRegions(map, ratio) {
        const golden = 2.4;
        const stretch = Math.max(ratio, 1 / ratio);
        const long = 0.03 / stretch, short = 0.045 * stretch ** 2;
        const regions = map.sizes.map((size, i) => ({
            // About what placePages makes of that many pages, with room for a name between two regions.
            radius: 12 * Math.sqrt(size) + 28,
            x: Math.cos(i * golden) * 32 * Math.sqrt(ratio) * Math.sqrt(i),
            y: Math.sin(i * golden) * 32 / Math.sqrt(ratio) * Math.sqrt(i)
        }));
        const between = new Map();
        map.linksBetween.forEach((link) => {
            const [a, b] = [link.source.group, link.target.group].sort((x, y) => x - y);
            between.set(a + ',' + b, (between.get(a + ',' + b) || 0) + 1);
        });
        const ties = Array.from(between, ([key, count]) => {
            const [a, b] = key.split(',').map(Number);
            return { source: regions[a], target: regions[b], count };
        });
        window.d3.forceSimulation(regions)
            .force('ties', window.d3.forceLink(ties).distance((tie) => tie.source.radius + tie.target.radius).strength((tie) => Math.min(0.25, tie.count / 120)))
            .force('apart', window.d3.forceCollide((region) => region.radius).strength(1).iterations(3))
            .force('x', window.d3.forceX(0).strength(ratio > 1 ? long : short))
            .force('y', window.d3.forceY(0).strength(ratio > 1 ? short : long))
            .stop().tick(300);
        // Where a page starts from, inside its region.
        map.pages.forEach((page, i) => {
            const region = regions[page.group];
            const out = region.radius * 0.5 * Math.sqrt((i % 97) / 97);
            page.x = region.x + Math.cos(i * golden) * out;
            page.y = region.y + Math.sin(i * golden) * out;
        });
        return regions;
    }

    // The pages within their regions. Answers the layout, stopped: it is run by its caller. A page
    // tied to many is held by each of them the less, or a dozen films of one actor draw into a knot.
    function placePages(map, regions) {
        const strength = (link) => (link.isLink ? 0.25 : 0.5 / Math.min(link.source.tied.size, link.target.tied.size));
        return window.d3.forceSimulation(map.pages)
            .force('links', window.d3.forceLink(map.links.filter((link) => link.within)).distance((link) => 16 + link.source.radius + link.target.radius).strength(strength))
            .force('apart', window.d3.forceManyBody().strength((page) => -14 - page.weight * 1.5).distanceMax(120).theta(1.2))
            .force('touch', window.d3.forceCollide((page) => page.radius + 4))
            .force('x', window.d3.forceX((page) => regions[page.group].x).strength(0.13))
            .force('y', window.d3.forceY((page) => regions[page.group].y).strength(0.13))
            .alphaDecay(0.045)
            .stop();
    }
    const pageTicks = 130;

    function draw(element) {
        if (element.getAttribute('data-map-started')) return;
        element.setAttribute('data-map-started', 'true');
        const id = element.getAttribute('data-map-id');
        const canvas = document.getElementById('pageMap-' + id);
        const ctx = canvas.getContext('2d');
        const controls = window.AhaWikiD3CanvasControls;
        const map = read(JSON.parse(element.textContent));

        let begun = false;      // the pages are somewhere, and there is something to draw
        let laidOut = false;    // every page has its place, and names are written
        let whole = true;       // the view is the whole map, and stays so when the canvas changes size
        let wholeView = '';     // that view as last set, to tell a reader's change of it from the rest
        let pointed = null;     // the page under the mouse
        let names = [];         // the names as last written: their boxes and pages
        const widths = new Map();

        const zoom = {
            minScale: 0.05,
            maxScale: 4,
            zoomIn: '.pageMapZoomIn-' + id,
            zoomOut: '.pageMapZoomOut-' + id,
            // Told of a change of view, and also of the canvas's size, the first time as soon as it is
            // watched: before there is a map, that is no reader's change.
            onChange: () => {
                if (!begun) return;
                if (viewNow() !== wholeView) whole = false;
                paintSoon();
            }
        };
        const view = controls.createView(canvas, zoom);
        const viewNow = () => [view.scale, view.panX, view.panY].join();

        function showWhole() {
            const xs = map.pages.map((page) => page.x), ys = map.pages.map((page) => page.y);
            const left = Math.min(...xs), right = Math.max(...xs), top = Math.min(...ys), bottom = Math.max(...ys);
            // On a canvas higher than wide, a phone's, the buttons' corner is too much of the map's foot.
            const foot = view.height > view.width ? barHeight : 0;
            view.scale = Math.min(largestWhole,
                (view.width - 2 * (Math.min(edge.x, view.width * 0.04) + landMargin)) / (right - left + 2 * landRadius),
                (view.height - foot - 2 * (edge.y + landMargin)) / (bottom - top + 2 * landRadius));
            view.panX = view.width / 2 - view.scale * (left + right) / 2;
            view.panY = (view.height - foot) / 2 - view.scale * (top + bottom) / 2;
            zoom.minScale = view.scale * 0.8;
            wholeView = viewNow();
        }

        // Once for all that changed since the last picture: the mouse moves oftener than the screen shows.
        let asked = 0;
        function paintSoon() {
            if (!asked) asked = requestAnimationFrame(paint);
        }

        function paint() {
            asked = 0;
            view.fit();
            if (whole) showWhole();
            const style = getComputedStyle(canvas);
            const palette = palettes[document.documentElement.classList.contains('theme-ahawiki-dark') ? 'dark' : 'light'];
            const near = pointed ? pointed.tied : null;
            const isLit = (page) => !pointed || page === pointed || near.has(page);
            const dotScale = 0.8 * Math.max(0.45, Math.min(2.2, Math.sqrt(view.scale * 1.6)));
            map.pages.forEach((page) => {
                page.at = view.toScreen(page.x, page.y);
                page.dot = page.radius * dotScale;
            });
            ctx.clearRect(0, 0, view.width, view.height);

            // The regions: a disc under each page, all of a group's filled at once, so where they
            // overlap there is no darker patch.
            const reachOfLand = landRadius * view.scale + landMargin;
            map.pagesOf.forEach((pages, group) => {
                ctx.fillStyle = colour(palette.land, group);
                ctx.beginPath();
                pages.forEach((page) => {
                    ctx.moveTo(page.at.x + reachOfLand, page.at.y);
                    ctx.arc(page.at.x, page.at.y, reachOfLand, 0, Math.PI * 2);
                });
                ctx.fill();
            });

            // The links: within a region in its colour, what is only shared fainter; between regions so
            // faint that they read as a direction and not as lines. The pointed page's are drawn over
            // the rest.
            const line = (link) => {
                ctx.moveTo(link.source.at.x, link.source.at.y);
                ctx.lineTo(link.target.at.x, link.target.at.y);
            };
            ctx.lineWidth = 0.7;
            map.linksOf.forEach((links, group) => {
                [[true, 0.5], [false, 0.2]].forEach(([isLink, alpha]) => {
                    ctx.strokeStyle = colour(palette.line, group, pointed ? 0.1 : alpha);
                    ctx.beginPath();
                    links.forEach((link) => { if (link.isLink === isLink) line(link); });
                    ctx.stroke();
                });
            });
            if (!pointed) {
                ctx.strokeStyle = style.getPropertyValue('--color-text') || '#777';
                ctx.globalAlpha = 0.07;
                ctx.beginPath();
                map.linksBetween.forEach(line);
                ctx.stroke();
                ctx.globalAlpha = 1;
            } else {
                ctx.lineWidth = 1.4;
                ctx.strokeStyle = colour(palette.dot, pointed.group);
                ctx.beginPath();
                map.links.forEach((link) => { if (link.source === pointed || link.target === pointed) line(link); });
                ctx.stroke();
            }

            map.pages.forEach((page) => {
                ctx.globalAlpha = isLit(page) ? 1 : 0.3;
                ctx.fillStyle = colour(palette.dot, page.group);
                ctx.beginPath();
                ctx.arc(page.at.x, page.at.y, page.dot, 0, Math.PI * 2);
                ctx.fill();
            });
            ctx.globalAlpha = 1;

            names = [];
            if (laidOut) writeNames(style, palette, isLit);
        }

        // Each name where it lies on no other: beside its dot, or a region's over, beside or under it. A
        // name with no such place is left out, and has one when the map is zoomed in.
        function writeNames(style, palette, isLit) {
            const font = controls.fontOf(canvas), text = style.color, ground = style.getPropertyValue('--color-bg') || '#fff';
            ctx.textBaseline = 'middle';
            ctx.lineJoin = 'round';
            const headingSize = (group) => Math.min(19, nameSize + Math.sqrt(map.sizes[group]) * 0.55);
            // A region's title that is no page's name stands over its middle, and is nothing to press.
            if (!pointed) {
                map.titles.forEach(({ text: title, group }) => {
                    const pages = map.pagesOf[group];
                    const size = headingSize(group);
                    const width = widthOf(title, `700 ${size}px ${font}`);
                    const middle = pages.reduce((sum, page) => ({ x: sum.x + page.at.x / pages.length, y: sum.y + page.at.y / pages.length }), { x: 0, y: 0 });
                    const top = Math.min(...pages.map((page) => page.at.y));
                    write(null, title, size, width, colour(palette.heading, group), [0.25, 0.5, 0, 0.75, 1].map((down) => [middle.x - width / 2, top + (middle.y - top) * down]));
                });
            }
            const order = pointed ? [pointed].concat(map.byRank.filter((page) => page !== pointed && isLit(page))) : map.byRank;
            order.forEach((page) => {
                const { x, y } = page.at;
                if (x < 0 || x > view.width || y < 0 || y > view.height) return;
                const size = page.heading ? headingSize(page.group) : nameSize;
                const uncut = page.heading || page === pointed || page.id.length <= nameLength;
                const name = uncut ? page.title : page.id.slice(0, nameLength - 1) + '…';
                const width = widthOf(name, `${page.heading ? 700 : 400} ${size}px ${font}`);
                const right = [x + page.dot + 3, y], left = [x - page.dot - 3 - width, y];
                const places = page.heading ? [[x - width / 2, y - page.dot - size * 0.7], right, [x - width / 2, y + page.dot + size * 0.7], left] : [right, left];
                write(page, name, size, width, page.heading ? colour(palette.heading, page.group) : text, places);
            });

            function widthOf(name, itsFont) {
                ctx.font = itsFont;
                const key = itsFont + name;
                if (!widths.has(key)) widths.set(key, ctx.measureText(name).width);
                return widths.get(key);
            }

            // Writes a name, in the font last measured with, at the first of its places that is free.
            function write(page, name, size, width, fill, places) {
                const half = size * 0.62;
                const isFree = ([at, middle]) => at >= 2 && at + width <= view.width - 2 && middle >= half && middle <= view.height - half
                    && !names.some((other) => at - 2 < other.right && at + width + 2 > other.left && middle - half < other.bottom && middle + half > other.top);
                // A name pointed at stays where it was, whatever side is free now: it would move from
                // under the mouse, and the click after it would find nothing there.
                const kept = page && pointed && places[page.side];
                const place = kept && isFree(kept) ? kept : places.find(isFree);
                if (page && !pointed) page.side = places.indexOf(place);
                if (!place) return;
                names.push({ page, left: place[0] - 2, right: place[0] + width + 2, top: place[1] - half, bottom: place[1] + half });
                // The ground's colour around the letters, for the dots and lines they lie on.
                ctx.globalAlpha = 0.85;
                ctx.strokeStyle = ground;
                ctx.lineWidth = 3;
                ctx.strokeText(name, place[0], place[1]);
                ctx.globalAlpha = 1;
                ctx.fillStyle = fill;
                ctx.fillText(name, place[0], place[1]);
            }
        }

        // The page at a point of the canvas: the one whose name is there, or the nearest dot within reach.
        function pageAt(x, y) {
            const named = names.find((name) => name.page && x >= name.left && x <= name.right && y >= name.top && y <= name.bottom);
            if (named) return named.page;
            let nearest = null, least = Infinity;
            map.pages.forEach((page) => {
                if (!page.at) return;
                const away = Math.hypot(page.at.x - x, page.at.y - y);
                if (away <= Math.max(reach, page.dot + 2) && away < least) {
                    nearest = page;
                    least = away;
                }
            });
            return nearest;
        }

        controls.bindActionControl('.pageMapWhole-' + id, () => {
            whole = true;
            paint();
        });
        controls.bindMouse(canvas, view, {
            nodeAt: pageAt,
            simulation: () => null,
            // At each move of the mouse, and the map is drawn again only when it comes to another page.
            onHover: (page) => {
                if (page === pointed) return;
                pointed = page;
                canvas.style.cursor = page ? 'pointer' : '';
                paintSoon();
            },
            draw: () => {},
            nodesStay: true,
            linkToPages: true,
            onLeave: () => {}
        });
        controls.whileInPage(canvas, {
            theme: () => { if (begun) paint(); },
            // The names are measured and written again.
            fonts: () => {
                widths.clear();
                if (laidOut) paint();
            }
        });

        controls.withD3(() => {
            if (!canvas.isConnected) return;
            view.fit();
            const layout = placePages(map, placeRegions(map, view.width / view.height));
            begun = true;
            paint();
            const still = window.matchMedia('(prefers-reduced-motion: reduce)').matches;
            let left = pageTicks, drawnAt = 0;
            (function slice() {
                // The editor's preview puts another map in this one's place while it is being laid out.
                // Until 2026-12-26 each went on to its end, and the last waited for them all.
                if (!canvas.isConnected) return;
                const until = performance.now() + sliceMs;
                do {
                    layout.tick();
                    left--;
                } while (left > 0 && performance.now() < until);
                if (left > 0) {
                    if (!still && performance.now() - drawnAt > redrawMs) {
                        paint();
                        drawnAt = performance.now();
                    }
                    setTimeout(slice, 0);
                    return;
                }
                laidOut = true;
                paint();
                canvas.setAttribute('data-map-ready', 'true');
            })();
        });
    }

    function initAll(root) {
        (root || document).querySelectorAll('script.pageMapData[data-map-id]').forEach(draw);
    }

    window.AhaWiki = window.AhaWiki || {};
    window.AhaWiki.PageMap = { initAll };

    document.addEventListener('DOMContentLoaded', () => initAll(document));
})();
