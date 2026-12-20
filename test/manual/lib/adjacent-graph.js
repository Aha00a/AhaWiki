// What the harnesses that draw an Adjacent Pages graph share (graph-widening, graph-rest, graph-touch, graph-hud):
// /api/links answered in the page, and the real script started for a graph.
window.adjacentGraph = (function () {
    'use strict';

    const asked = [];       // what /api/links was asked for, in order: { name, at }
    let waiting = 0;        // asked and not answered yet
    let mostWaiting = 0;

    // Answers /api/links from here. `linksOf(name)` gives a page's links, {src, dst}; each answer is a
    // copy, as one read from JSON is, because the script marks the links it is given. A page it gives
    // null for is never answered, and three of those are as many as the script will wait for: the graph
    // stands at what it was told, for as long as it takes to count it.
    function answerLinks(linksOf) {
        const ajax = $.ajax;
        $.ajax = function (options) {
            const path = /^\/api\/links\/(.*)$/.exec(options.url);
            if (!path) return ajax.apply(this, arguments);
            const name = decodeURIComponent(path[1]);
            asked.push({ name, at: performance.now() });
            mostWaiting = Math.max(mostWaiting, ++waiting);
            const links = linksOf(name);
            if (links) setTimeout(() => {
                waiting--;
                options.success(links.map((link) => ({ ...link })));
                options.complete();
            });
        };
    }

    // A pane nobody is looking at says it is hidden, and the script asks for nothing while hidden.
    function neverHidden() {
        Object.defineProperty(document, 'hidden', { get: () => false });
    }

    // Runs the script for the graph `id`, whose canvas is in the page by now. Answers with the engine
    // it leaves on the window. The script draws a graph once it is in sight; `engine.render()` draws
    // it at once.
    async function load(file, id) {
        await new Promise((resolve, reject) => {
            const script = document.createElement('script');
            script.setAttribute('data-graph-id', id);
            script.setAttribute('data-enable-wiki-link', 'false');
            script.onload = resolve;
            script.onerror = () => reject(new Error(script.src + ' did not load'));
            script.src = file;
            document.head.appendChild(script);
        });
        await new Promise((resolve) => $(resolve));     // after the script's own $(function…)
        return window['adjacentPagesD3CanvasEngine' + id];
    }

    // A graph without its panels: the canvas, the page's name, the counts the Metrics panel shows, and
    // the buttons a harness presses, unseen. (graph-hud draws the real ones, from their template.)
    let count = 0;
    async function draw(file, root, parent) {
        // A UUID, as a page's graphs have, and one that starts with a digit: not every selector takes it.
        const id = `1000000${count++}-0000-4000-8000-000000000000`;
        const box = document.createElement('div');
        box.className = 'aspectRatioWrapper adjacentPagesGraphWrapper ' + id;
        box.innerHTML = `<canvas id="graphD3Canvas-${id}" class="graph graphD3Canvas ${id}"></canvas><input type="hidden" name="wikiContextName">`
            + ['nodeCountSummary', 'linkCountSummary', 'queueStatus', 'zoomScale'].map((name) => `<span hidden class="${name}D3Canvas ${id}"></span>`).join('')
            + ['more', 'controlZoomOut', 'controlZoomIn', 'toggleFullscreen'].map((name) => `<a hidden class="${name}D3Canvas ${id}"></a>`).join('');
        box.querySelector('input').value = root;
        parent.append(Object.assign(document.createElement('h2'), { textContent: root }), box);
        const engine = await load(file, id);
        engine.render();
        const shown = (name) => box.querySelector(`.${name}D3Canvas`).textContent.split('/').pop().trim();
        return {
            engine,
            box,
            canvas: box.querySelector('canvas'),
            nodes: () => Number(shown('nodeCountSummary')),
            links: () => Number(shown('linkCountSummary')),
            linksWaiting: () => Number(shown('queueStatus')),
            more: () => box.querySelector('.moreD3Canvas').click(),
        };
    }

    return { answerLinks, neverHidden, load, draw, asked, mostWaiting: () => mostWaiting, sleep: (ms) => new Promise((resolve) => setTimeout(resolve, ms)) };
})();
