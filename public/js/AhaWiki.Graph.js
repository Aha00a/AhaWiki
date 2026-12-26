// Draws a #!Graph block: a force graph of the links between pages, on a canvas (and until
// 2026-12-26 the [[PageMap]] macro, which is AhaWiki.PageMap.js's now), with the buttons and panels of _graphD3CanvasLayout.scala.html around it.
//
// What app/views/Wiki/graph.scala.html writes is the canvas and its buttons, and, inside the same
// wrapper, a <script type="application/json" class="wikiGraphData"> holding the page's name and
// the links -- written through logics.HtmlJson, so a name with a quote, a backslash or "</script>"
// arrives as it was. That element also carries the graph's id and whether a node is a link to its
// page. Nothing in it runs.
//
// Until 2026-12-19 all of this was written into the page with each graph, inside the template, as
// one inline script of four hundred lines with the id, the name and the links put in by Twirl. It
// was moved here at the owner's word: a script in a file is cached once instead of sent again in
// every page that draws a graph, can be read and checked without a server (test/manual/graph-block),
// and leaves the page with no code of its own to run. The adjacent-pages graph was already a file
// (AhaWiki.AdjacentPagesGraph.js).
//
// initAll(root) starts every graph under root not started yet. It runs on the page once it has
// loaded, and the edit screen runs it on its preview after drawing it (Wiki/edit.page.js), as it
// does Gantt's and Kanban's: HTML put in with jQuery's .html() runs no data element, and this
// file is not loaded again.
(function () {
    'use strict';

    function start(dataElement) {
        if (dataElement.getAttribute('data-graph-started')) return;
        dataElement.setAttribute('data-graph-started', 'true');
        var id = dataElement.getAttribute('data-graph-id');
        var enableWikiLink = dataElement.getAttribute('data-enable-wiki-link') === 'true';
        var data = JSON.parse(dataElement.textContent);

        var canvasSelector = '#graphD3Canvas-' + id;
        var canvas = $(canvasSelector).get(0);
        var ctx = canvas.getContext('2d');
        var controls = window.AhaWikiD3CanvasControls;
        var glow = window.AhaWikiGraphGlow.create({ canvas: canvas, redraw: function() { draw(); } });
        var view = controls.createView(canvas, {
            minScale: 0.25,
            maxScale: 2.5,
            zoomIn: '.controlZoomInD3Canvas.' + id,
            zoomOut: '.controlZoomOutD3Canvas.' + id,
            onChange: function() { updateMetrics(); draw(); }
        });

        var state = {
            simulation: null,
            nodes: [],
            links: [],
            allLinks: [],
            nodeById: new Map(),
            linkKeySet: new Set(),
            adjacency: new Map(),
            running: false,
            rootNodeName: data.root,
            hoverNodeId: null,
            config: {
                minDegree: 0,
                labelScale: 1,
                nodeScale: 1,
                linkDistance: 80,
                chargeStrength: -120,
            }
        };

        var radiusDefault = 7;
        var radiusHighlight = 15;

        var rawLinks = data.links;

        function cssVar(name, fallback) {
            var value = getComputedStyle(document.documentElement).getPropertyValue(name);
            value = value ? value.trim() : '';
            return value || fallback;
        }

        function graphPalette() {
            return {
                link: cssVar('--color-border', '#999'),
                linkHighlight: cssVar('--color-adjacent-hud-action-active-bg', '#3366cc'),
                root: cssVar('--color-adjacent-dot-root', '#213a9a'),
                hover: cssVar('--color-adjacent-hud-action-active-bg', '#3366cc'),
                neighbor: cssVar('--color-adjacent-dot-hop1', '#3f7bcf'),
                other: cssVar('--color-adjacent-dot-hop2', '#7ea2df'),
                labelRoot: cssVar('--color-adjacent-hud-title', '#213a9a'),
                label: cssVar('--color-adjacent-hud-text', '#333')
            };
        }

        function getNode(id) {
            return state.nodeById.get(id);
        }

        function ensureNode(id) {
            var node = getNode(id);
            if(node) return node;
            node = { id: id };
            state.nodeById.set(id, node);
            state.nodes.push(node);
            return node;
        }

        function linkKey(src, dst) {
            return src + '->' + dst;
        }

        function addAdj(src, dst) {
            if(!state.adjacency.has(src)) state.adjacency.set(src, new Set());
            if(!state.adjacency.has(dst)) state.adjacency.set(dst, new Set());
            state.adjacency.get(src).add(dst);
            state.adjacency.get(dst).add(src);
        }

        function addLink(src, dst) {
            var key = linkKey(src, dst);
            if(state.linkKeySet.has(key)) return false;
            state.linkKeySet.add(key);
            addAdj(src, dst);
            state.links.push({ source: src, target: dst, key: key });
            return true;
        }

        function updateMetrics() {
            var totalNodeCount = state.nodeById.size;
            var totalLinkCount = state.allLinks.length;
            var visibleNodeCount = state.nodes.length;
            var visibleLinkCount = state.links.length;
            var avgDegree = visibleNodeCount ? ((visibleLinkCount * 2) / visibleNodeCount) : 0;
            var connectedSet = new Set();
            state.allLinks.forEach(function (l) {
                connectedSet.add(l.source);
                connectedSet.add(l.target);
            });
            var connectedRatio = totalNodeCount ? ((connectedSet.size / totalNodeCount) * 100) : 0;

            $('.nodeCountSummaryD3Canvas.' + id).text(visibleNodeCount + '/' + totalNodeCount);
            $('.linkCountSummaryD3Canvas.' + id).text(visibleLinkCount + '/' + totalLinkCount);
            $('.avgDegreeD3Canvas.' + id).text(avgDegree.toFixed(2));
            $('.depthCoverageD3Canvas.' + id).text(connectedRatio.toFixed(1) + '%');
            $('.zoomScaleD3Canvas.' + id).text(view.scale.toFixed(2) + 'x');
        }

        function draw() {
            view.fit();
            var palette = graphPalette();
            ctx.clearRect(0, 0, view.width, view.height);
            glow.paint(ctx, state.nodes, state.links, { toScreen: view.toScreen, scale: view.scale });

            var neighbors = state.hoverNodeId ? (state.adjacency.get(state.hoverNodeId) || new Set()) : new Set();

            state.links.forEach(function(l) {
                var src = l.source.id ? l.source.id : l.source;
                var dst = l.target.id ? l.target.id : l.target;
                var sNode = l.source.id ? l.source : getNode(src);
                var tNode = l.target.id ? l.target : getNode(dst);
                if(!sNode || !tNode) return;

                var highlighted = state.hoverNodeId && (src === state.hoverNodeId || dst === state.hoverNodeId);
                ctx.strokeStyle = highlighted ? palette.linkHighlight : palette.link;
                ctx.globalAlpha = highlighted ? 0.95 : 0.55;
                ctx.lineWidth = highlighted ? 1.8 : 1;
                var s = view.toScreen(sNode.x || 0, sNode.y || 0);
                var t = view.toScreen(tNode.x || 0, tNode.y || 0);
                ctx.beginPath();
                ctx.moveTo(s.x, s.y);
                ctx.lineTo(t.x, t.y);
                ctx.stroke();
            });

            ctx.globalAlpha = 1;
            state.nodes.forEach(function(n) {
                var isRoot = n.id === state.rootNodeName;
                var isHover = n.id === state.hoverNodeId;
                var isNeighbor = state.hoverNodeId && neighbors.has(n.id);
                var r = (isRoot || isHover ? radiusHighlight : radiusDefault) * state.config.nodeScale;
                var p = view.toScreen(n.x || 0, n.y || 0);

                ctx.beginPath();
                ctx.fillStyle = isRoot ? palette.root : (isHover ? palette.hover : (isNeighbor ? palette.neighbor : palette.other));
                ctx.arc(p.x, p.y, r, 0, Math.PI * 2);
                ctx.fill();

                var ring = glow.ringColor(n);
                if(ring) {
                    ctx.strokeStyle = ring;
                    ctx.lineWidth = 1.5;
                    ctx.stroke();
                }

                ctx.fillStyle = isRoot ? palette.labelRoot : palette.label;
                ctx.font = (12 * state.config.labelScale) + 'px sans-serif';
                ctx.fillText(n.id, p.x + 12, p.y + 4);
            });
        }

        function createSimulation() {
            if(state.simulation) state.simulation.stop();
            // resetView pins the root at world (0, 0) and pans that point to the canvas centre,
            // so the centring force aims there too. Until 2026-09-10 it aimed at (w/2, h/2), the
            // frame of adjacentPagesD3Canvas this view was made from, which here is the canvas's
            // bottom-right corner: every node but the root was pulled off under the legend box,
            // and a two-node graph showed its root alone.
            state.simulation = d3.forceSimulation(state.nodes)
                .force('link', d3.forceLink(state.links).id(function(d) { return d.id; }).distance(state.config.linkDistance))
                .force('charge', d3.forceManyBody().strength(state.config.chargeStrength))
                .force('center', d3.forceCenter(0, 0));
            // The editor's preview puts another graph in this one's place while it is being laid out.
            state.simulation.on('tick', function() {
                if(canvas.isConnected) draw();
                else state.simulation.stop();
            });
        }

        function restart() {
            if(!state.simulation) return;
            state.simulation.nodes(state.nodes);
            state.simulation.force('link').links(state.links);
            state.simulation.force('link').distance(state.config.linkDistance);
            state.simulation.force('charge').strength(state.config.chargeStrength);
            state.simulation.alpha(0.8).restart();
            updateMetrics();
            draw();
        }

        function start() {
            if(!state.simulation) return;
            state.running = true;
            controls.startLayout(state.simulation);
            $('.controlStartD3Canvas.' + id).addClass('active');
            $('.controlStopD3Canvas.' + id).removeClass('active');
        }

        function stop() {
            state.running = false;
            if(state.simulation) state.simulation.stop();
            $('.controlStartD3Canvas.' + id).removeClass('active');
            $('.controlStopD3Canvas.' + id).addClass('active');
        }

        // The page drawn at a point of the canvas, or null. Its circle is hit in the layout's units,
        // so a graph zoomed out has smaller targets.
        function nodeAt(x, y) {
            var world = view.toWorld(x, y);
            for(var i = state.nodes.length - 1; i >= 0; i--) {
                var n = state.nodes[i];
                var r = (n.id === state.rootNodeName ? radiusHighlight : radiusDefault) * state.config.nodeScale;
                var dx = (n.x || 0) - world.x;
                var dy = (n.y || 0) - world.y;
                if(dx * dx + dy * dy <= (r + 3) * (r + 3)) return n;
            }
            return null;
        }

        function buildGraphData() {
            ensureNode(state.rootNodeName);
            rawLinks.forEach(function(link) {
                if(link.length === 1) {
                    ensureNode(link[0]);
                    return;
                }
                if(link.length >= 2) {
                    ensureNode(link[0]);
                    ensureNode(link[1]);
                    if(addLink(link[0], link[1])) {
                        state.allLinks.push({ source: link[0], target: link[1], key: linkKey(link[0], link[1]) });
                    }
                }
            });
        }

        function applyFilters() {
            var selectedNodeIds = new Set();
            state.nodes = [];
            state.links = [];

            state.nodeById.forEach(function(node, id) {
                var degree = (state.adjacency.get(id) || new Set()).size;
                if(id === state.rootNodeName || degree >= state.config.minDegree) {
                    selectedNodeIds.add(id);
                    state.nodes.push(node);
                }
            });

            state.allLinks.forEach(function(link) {
                if(selectedNodeIds.has(link.source) && selectedNodeIds.has(link.target)) {
                    state.links.push(link);
                }
            });
        }

        function resetView() {
            view.fit();
            view.scale = 1;
            view.panX = view.width / 2;
            view.panY = view.height / 2;
            var root = getNode(state.rootNodeName);
            if(root) {
                root.fx = 0;
                root.fy = 0;
            }
            updateMetrics();
            draw();
        }

        function bindHudControls() {
            controls.bindRangeControl('.degreeFilterD3Canvas.' + id, function() {
                state.config.minDegree = parseInt($(this).val(), 10) || 0;
                $('.degreeFilterValueD3Canvas.' + id).text(state.config.minDegree <= 0 ? 'all' : state.config.minDegree + '+');
                applyFilters();
                restart();
            });

            controls.bindRangeControl('.labelScaleD3Canvas.' + id, function() {
                state.config.labelScale = parseFloat($(this).val()) || 1;
                $('.labelScaleValueD3Canvas.' + id).text(state.config.labelScale.toFixed(1) + 'x');
                draw();
            });

            controls.bindRangeControl('.nodeScaleD3Canvas.' + id, function() {
                state.config.nodeScale = parseFloat($(this).val()) || 1;
                $('.nodeScaleValueD3Canvas.' + id).text(state.config.nodeScale.toFixed(1) + 'x');
                draw();
            });

            controls.bindRangeControl('.linkDistanceD3Canvas.' + id, function() {
                state.config.linkDistance = parseInt($(this).val(), 10) || 80;
                $('.linkDistanceValueD3Canvas.' + id).text(state.config.linkDistance);
                restart();
            });

            controls.bindRangeControl('.chargeStrengthD3Canvas.' + id, function() {
                state.config.chargeStrength = parseInt($(this).val(), 10) || -120;
                $('.chargeStrengthValueD3Canvas.' + id).text(state.config.chargeStrength);
                restart();
            });

            controls.bindActionControl('.controlStartD3Canvas.' + id, function() {
                start();
            });

            controls.bindActionControl('.controlStopD3Canvas.' + id, function() {
                stop();
            });

            controls.bindActionControl('.controlResetViewD3Canvas.' + id, function() {
                resetView();
            });
        }

        function render() {
            state.nodeById = new Map();
            state.linkKeySet = new Set();
            state.adjacency = new Map();
            state.allLinks = [];
            state.hoverNodeId = null;

            buildGraphData();
            applyFilters();

            createSimulation();
            bindHudControls();
            resetView();
            restart();
            start();
        }

        // As in the adjacent-pages graph, from the same function; what this one does with a click is
        // only to go to the page, and only where the block links to pages.
        controls.bindMouse(canvas, view, {
            nodeAt: nodeAt,
            simulation: function() { return state.simulation; },
            onHover: function(node) { state.hoverNodeId = node ? node.id : null; },
            draw: draw,
            linkToPages: enableWikiLink,
            onLeave: stop
        });

        // At once, in sight or not: it is laid out for a few seconds and stops, and a page that is
        // printed before anyone scrolled to the graph has it laid out. From 2026-12-17 to 18 it
        // waited out of sight, and printed as the heap a layout starts from.
        controls.withD3(render);
        controls.whileInPage(canvas, { theme: draw });
    }

    function initAll(root) {
        var elements = (root || document).querySelectorAll('script.wikiGraphData[data-graph-id]');
        for (var i = 0; i < elements.length; i++) start(elements[i]);
    }

    window.AhaWiki = window.AhaWiki || {};
    window.AhaWiki.Graph = { initAll: initAll };

    document.addEventListener('DOMContentLoaded', function () { initAll(document); });
})();
