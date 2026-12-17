// One copy per page instead of one per view: this was inlined until 2026-11-02, and 35KB of every
// page's HTML could not be cached.
window.AhaWikiAdjacentPagesGraph = {
    create: function (id, enableWikiLink) {
        $(function() {
            var canvasSelector = '#graphD3Canvas-' + id;
            var canvas = $(canvasSelector).get(0);
            var ctx = canvas.getContext('2d');
            var glow = window.AhaWikiGraphGlow.create({ canvas: canvas, redraw: function() { draw(); } });

            var state = {
                simulation: null,
                intervalFetch: null,
                intervalGraph: null,
                queueFetch: [],
                queueGraph: [],
                fetchedSet: new Set(),
                inFlightSet: new Set(),
                limit: 500,
                running: false,
                nodeById: new Map(),
                linkKeySet: new Set(),
                adjacency: new Map(),
                nodes: [],
                links: [],
                rootNodeName: null,
                hoverNodeId: null,
                mouseDownAt: 0,
                mouseDownNodeId: null,
                dragNode: null,
                isPanning: false,
                panX: 0,
                panY: 0,
                scale: 1,
                lastMouseX: 0,
                lastMouseY: 0,
                nodeDegree: new Map(),
                depthFromRoot: new Map(),
                focusDepth: 32,
                minDegree: 0,
                nodeScale: 1,
                labelScale: 1,
                linkDistance: 80,
                chargeStrength: -120,
                showThumbnails: true,
                started: false,
                inSight: true,
                imageCache: new Map(),
                imageRetryCount: new Map(),
            };

            // Until 2026-12-17 it asked every 750 ms. The server answers in some 20, so nearly all of the
            // minute a graph took to fill was spent waiting for the next question.
            var intervalFetchMs = 200;
            var maxInFlight = 3;
            // With this many links waiting to be drawn it asks for no more until some of them are. It
            // would only be asking for pages the graph has no room for.
            var maxLinksWaiting = 20;
            // A page with more neighbours than this is drawn, with its lines to the pages that are
            // there, but the graph does not go on through it -- unless it is the page whose graph
            // this is. Two pages that share `ko`, `US` or `schema:Movie` have nothing to do with
            // each other, and one such page filled most of the graph's 500: until 2026-12-17,
            // 260 of them came into one film's graph through `schema:Movie` alone. Why 100, and
            // what else was weighed: the wiki page MacroAdjacentPages.
            var maxNeighborsToGoThrough = 100;
            var intervalAddMs = 100;
            var graphBatchSize = 5;
            var radiusDefault = 7;
            var radiusHighlight = 15;
            var imageNodeRadiusMultiplier = 4;
            var gapBetweenNodes = 4;
            var initialScale = 0.5;
            var minScale = 0.1;
            var maxScale = 2.5;
            var maxPreloadImageCount = 120;
            var maxImageRetryCount = 2;
            var fallbackImagePath = '/assets/img/attachmentFallback.svg';
            var fallbackImage = new Image();
            fallbackImage.onload = function() {
                draw();
            };
            fallbackImage.src = fallbackImagePath;
            var $wrapper = $('.aspectRatioWrapper.' + id);

            function cssVar(name, fallback) {
                var value = getComputedStyle(document.documentElement).getPropertyValue(name);
                value = value ? value.trim() : '';
                return value || fallback;
            }

            // A page's own colour (its #!Schema themeColor, logics.PageColor), in the shade that
            // stands on this theme's graph background -- AhaWiki.Color.js decides that for the
            // infobox and the link preview too. Worked out again at every draw, because the theme
            // can change under a running graph; the answer is remembered per colour and background.
            var shownColors = {};
            function shownColor(hex, palette) {
                if(!hex) return '';
                var api = window.AhaWiki && window.AhaWiki.Color;
                if(!api) return hex;
                var key = hex + '|' + palette.bgStart + '|' + palette.bgEnd;
                if(!(key in shownColors)) {
                    shownColors[key] = api.forBackgrounds(hex, [api.resolveColor(palette.bgStart), api.resolveColor(palette.bgEnd)]) || hex;
                }
                return shownColors[key];
            }

            function graphPalette() {
                return {
                    bgStart: cssVar('--color-surface-alt', '#eef'),
                    bgEnd: cssVar('--color-surface', '#eff'),
                    link: cssVar('--color-border', '#b2bdcf'),
                    linkHop2: cssVar('--color-adjacent-dot-hop2', '#7396df'),
                    linkHighlight: cssVar('--color-adjacent-hud-action-active-bg', '#2b5fc7'),
                    root: cssVar('--color-adjacent-dot-root', '#213a9a'),
                    hover: cssVar('--color-adjacent-hud-action-active-bg', '#2b5fc7'),
                    neighbor: cssVar('--color-adjacent-dot-hop1', '#6a8fe0'),
                    hop1: cssVar('--color-adjacent-dot-hop1', '#3f7bcf'),
                    hop2: cssVar('--color-adjacent-dot-hop2', '#7ea2df'),
                    distant: cssVar('--color-muted', '#9099ab'),
                    imageBg: cssVar('--color-surface', '#fff'),
                    rootRing: cssVar('--color-flash-info-border', '#ffb300'),
                    labelRoot: cssVar('--color-adjacent-hud-title', '#1e2f80'),
                    label: cssVar('--color-adjacent-hud-text', '#23314a')
                };
            }

            function isFullscreen() {
                return document.fullscreenElement === $wrapper.get(0);
            }

            function updateFullscreenButton() {
                var active = isFullscreen();
                var icon = active ? 'compress' : 'expand';
                var text = active ? 'Exit Fullscreen' : 'Fullscreen';
                var $btn = $('.toggleFullscreenD3Canvas.' + id);
                $btn.toggleClass('active', active);
                // The word in data-hud-label, as the template has it, so a phone can show the icon alone.
                $btn.html('<i class="fas fa-' + icon + '"></i> <span data-hud-label="' + text + '"></span>');
            }

            function toggleFullscreen() {
                var el = $wrapper.get(0);
                if(!el) return;
                if(isFullscreen()) {
                    if(document.exitFullscreen) document.exitFullscreen();
                    return;
                }
                if(el.requestFullscreen) el.requestFullscreen();
            }

            function syncCanvasSize() {
                var $el = $(canvasSelector);
                var w = $el.width() || 800;
                var h = $el.height() || 450;
                if(canvas.width !== w || canvas.height !== h) {
                    canvas.width = w;
                    canvas.height = h;
                }
                return { width: w, height: h };
            }

            function addAdj(src, dst) {
                if(!state.adjacency.has(src)) state.adjacency.set(src, new Set());
                if(!state.adjacency.has(dst)) state.adjacency.set(dst, new Set());
                state.adjacency.get(src).add(dst);
                state.adjacency.get(dst).add(src);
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

            function addLink(src, dst) {
                var key = linkKey(src, dst);
                if(state.linkKeySet.has(key)) return false;
                state.linkKeySet.add(key);
                addAdj(src, dst);
                state.links.push({ source: src, target: dst, key: key });
                return true;
            }

            function worldToScreen(x, y) {
                return { x: x * state.scale + state.panX, y: y * state.scale + state.panY };
            }

            function screenToWorld(x, y) {
                return { x: (x - state.panX) / state.scale, y: (y - state.panY) / state.scale };
            }

            function keepViewportCenteredAfterResize(oldWidth, oldHeight) {
                if(!oldWidth || !oldHeight) return;
                var centerWorld = screenToWorld(oldWidth / 2, oldHeight / 2);
                var size = syncCanvasSize();
                state.panX = (size.width / 2) - (centerWorld.x * state.scale);
                state.panY = (size.height / 2) - (centerWorld.y * state.scale);
            }

            function buildDepthMap(originId, maxDepth) {
                var result = new Map();
                if(!originId) return result;
                var queue = [{ id: originId, depth: 0 }];
                result.set(originId, 0);
                while(queue.length > 0) {
                    var cur = queue.shift();
                    if(cur.depth >= maxDepth) continue;
                    var neighbors = state.adjacency.get(cur.id) || new Set();
                    neighbors.forEach(function(nextId) {
                        if(result.has(nextId)) return;
                        result.set(nextId, cur.depth + 1);
                        queue.push({ id: nextId, depth: cur.depth + 1 });
                    });
                }
                return result;
            }

            function recomputeDerivedGraphState() {
                state.nodeDegree = new Map();
                state.links.forEach(function(l) {
                    var src = l.source.id ? l.source.id : l.source;
                    var dst = l.target.id ? l.target.id : l.target;
                    state.nodeDegree.set(src, (state.nodeDegree.get(src) || 0) + 1);
                    state.nodeDegree.set(dst, (state.nodeDegree.get(dst) || 0) + 1);
                });
                state.depthFromRoot = buildDepthMap(state.rootNodeName, 12);
            }

            function isNodeVisible(node) {
                var depth = state.depthFromRoot.has(node.id) ? state.depthFromRoot.get(node.id) : 999;
                var degree = state.nodeDegree.get(node.id) || 0;
                var keepByDepth = depth <= state.focusDepth || node.id === state.rootNodeName;
                var keepByDegree = degree >= state.minDegree || node.id === state.rootNodeName;
                return keepByDepth && keepByDegree;
            }

            function updateCounter() {
                var visibleNodeCount = 0;
                state.nodes.forEach(function(n) {
                    if(isNodeVisible(n)) visibleNodeCount++;
                });

                var visibleLinkCount = 0;
                state.links.forEach(function(l) {
                    var src = l.source.id ? l.source.id : l.source;
                    var dst = l.target.id ? l.target.id : l.target;
                    var sNode = getNode(src);
                    var tNode = getNode(dst);
                    if(sNode && tNode && isNodeVisible(sNode) && isNodeVisible(tNode)) visibleLinkCount++;
                });

                var totalNodes = state.nodes.length;
                var totalLinks = state.links.length;
                var avgDegree = totalNodes > 0 ? ((totalLinks * 2) / totalNodes) : 0;
                var depthCoverage = state.depthFromRoot.size;

                $('.nodeCountSummaryD3Canvas.' + id).text(visibleNodeCount + '/' + totalNodes);
                $('.linkCountSummaryD3Canvas.' + id).text(visibleLinkCount + '/' + totalLinks);
                $('.avgDegreeD3Canvas.' + id).text(avgDegree.toFixed(2));
                $('.depthCoverageD3Canvas.' + id).text(depthCoverage);
                $('.queueStatusD3Canvas.' + id).text(state.queueFetch.length + ' / ' + state.queueGraph.length);
                $('.zoomScaleD3Canvas.' + id).text(state.scale.toFixed(2) + 'x');
            }

            function ensureNodeImage(node) {
                if(!node || !node.imageUrl || !state.showThumbnails) return;
                if(state.imageCache.size >= maxPreloadImageCount && !state.imageCache.has(node.imageUrl)) return;

                var cached = state.imageCache.get(node.imageUrl);
                if(cached && (cached._loading || cached._retryScheduled || cached._failed || (cached.complete && cached.naturalWidth > 0))) return;

                var retryCount = state.imageRetryCount.get(node.imageUrl) || 0;
                var img = new Image();
                img._loading = true;
                img._failed = false;
                img._retryScheduled = false;
                img.onload = function() {
                    img._loading = false;
                    img._failed = false;
                    img._retryScheduled = false;
                    state.imageRetryCount.delete(node.imageUrl);
                    draw();
                };
                img.onerror = function() {
                    img._loading = false;
                    var nextRetryCount = (state.imageRetryCount.get(node.imageUrl) || 0) + 1;
                    state.imageRetryCount.set(node.imageUrl, nextRetryCount);
                    if(nextRetryCount <= maxImageRetryCount) {
                        img._retryScheduled = true;
                        setTimeout(function() {
                            state.imageCache.delete(node.imageUrl);
                            ensureNodeImage(node);
                        }, 300 * nextRetryCount);
                    } else {
                        img._retryScheduled = false;
                        img._failed = true;
                        draw();
                    }
                };

                state.imageCache.set(node.imageUrl, img);
                // A presigned S3 URL (an attachment's thumbnail) signs every query parameter, so one more
                // breaks the signature and S3 answers 403 to every retry. It is retried as it is.
                var signed = /[?&]X-Amz-Signature=/.test(node.imageUrl);
                var retrySuffix = retryCount > 0 && !signed ? ((node.imageUrl.indexOf('?') >= 0 ? '&' : '?') + '_imgRetry=' + retryCount + '_' + Date.now()) : '';
                img.src = node.imageUrl + retrySuffix;
            }



            function drawImageCover(img, dx, dy, dSize) {
                var srcW = img.naturalWidth || img.width;
                var srcH = img.naturalHeight || img.height;
                if(!srcW || !srcH) {
                    ctx.drawImage(img, dx, dy, dSize, dSize);
                    return;
                }
                var srcX = 0;
                var srcY = 0;
                var cropW = srcW;
                var cropH = srcH;
                var srcRatio = srcW / srcH;
                if(srcRatio > 1) {
                    cropW = srcH;
                    srcX = (srcW - cropW) / 2;
                } else if(srcRatio < 1) {
                    cropH = srcW;
                    srcY = (srcH - cropH) / 2;
                }
                ctx.drawImage(img, srcX, srcY, cropW, cropH, dx, dy, dSize, dSize);
            }

            function hasLoadedNodeImage(node) {
                if(!node || !node.imageUrl || !state.showThumbnails) return false;
                var cached = state.imageCache.get(node.imageUrl);
                return !!(cached && cached.complete && !cached._failed && cached.naturalWidth > 0);
            }

            function hasFallbackNodeImage(node) {
                if(!node || !node.imageUrl || !state.showThumbnails) return false;
                var cached = state.imageCache.get(node.imageUrl);
                return !!(cached && cached._failed && fallbackImage.complete && fallbackImage.naturalWidth > 0);
            }

            function getDrawableNodeImage(node) {
                if(hasLoadedNodeImage(node)) return state.imageCache.get(node.imageUrl);
                if(hasFallbackNodeImage(node)) return fallbackImage;
                return null;
            }

            function getNodeRadius(node, isHover, withImage) {
                var degree = state.nodeDegree.get(node.id) || 0;
                var r = (Math.min(18, radiusDefault + Math.log(degree + 1) * 2)) * state.nodeScale;
                if(node.id === state.rootNodeName || isHover) r = Math.max(r, radiusHighlight * state.nodeScale);
                if(withImage === undefined ? getDrawableNodeImage(node) : withImage) r *= imageNodeRadiusMultiplier;
                return r;
            }

            // The room the layout keeps for a node: what is drawn, and a thumbnail's from before it has
            // arrived, so that its neighbours do not have to move when it does. The ones past
            // maxPreloadImageCount are never asked for and get none.
            function getNodeRoom(node) {
                var expectsImage = state.showThumbnails && !!node.imageUrl
                    && (state.imageCache.has(node.imageUrl) || state.imageCache.size < maxPreloadImageCount);
                return getNodeRadius(node, false, expectsImage) + gapBetweenNodes / 2;
            }

            // Two linked thumbnails are wider than the distance a link asks for, and a link that pulled
            // them closer than they fit would hold them on top of each other.
            function getLinkDistance(link) {
                return Math.max(state.linkDistance, getNodeRoom(link.source) + getNodeRoom(link.target));
            }

            function getNodeAlpha(degree, isRoot, isHover, isNeighbor) {
                if(isRoot || isHover || isNeighbor) return 1;
                var normalized = Math.log(degree + 1) / Math.log(13);
                return Math.max(0.42, Math.min(0.96, 0.42 + normalized * 0.54));
            }

            function draw() {
                var size = syncCanvasSize();
                var palette = graphPalette();
                ctx.clearRect(0, 0, size.width, size.height);
                var bg = ctx.createLinearGradient(0, 0, size.width, size.height);
                bg.addColorStop(0, palette.bgStart);
                bg.addColorStop(1, palette.bgEnd);
                ctx.fillStyle = bg;
                ctx.fillRect(0, 0, size.width, size.height);
                glow.paint(ctx, state.nodes.filter(isNodeVisible), state.links, { toScreen: worldToScreen, scale: state.scale });

                var neighbors = state.hoverNodeId ? (state.adjacency.get(state.hoverNodeId) || new Set()) : new Set();
                var hop2 = state.hoverNodeId ? buildDepthMap(state.hoverNodeId, 2) : new Map();

                state.links.forEach(function(l) {
                    var src = l.source.id ? l.source.id : l.source;
                    var dst = l.target.id ? l.target.id : l.target;
                    var sNode = l.source.id ? l.source : getNode(src);
                    var tNode = l.target.id ? l.target : getNode(dst);
                    if(!sNode || !tNode) return;
                    if(!isNodeVisible(sNode) || !isNodeVisible(tNode)) return;

                    var highlighted = state.hoverNodeId && (src === state.hoverNodeId || dst === state.hoverNodeId || (neighbors.has(src) && neighbors.has(dst)));
                    var inHop2 = hop2.has(src) && hop2.has(dst);
                    ctx.strokeStyle = highlighted ? palette.linkHighlight : (inHop2 ? palette.linkHop2 : palette.link);
                    ctx.globalAlpha = highlighted ? 0.95 : (inHop2 ? 0.55 : 0.25);
                    ctx.lineWidth = highlighted ? 2.2 : 1;
                    var s = worldToScreen(sNode.x || 0, sNode.y || 0);
                    var t = worldToScreen(tNode.x || 0, tNode.y || 0);
                    ctx.beginPath();
                    ctx.moveTo(s.x, s.y);
                    ctx.lineTo(t.x, t.y);
                    ctx.stroke();
                });

                ctx.globalAlpha = 1;
                state.nodes.forEach(function(n) {
                    if(!isNodeVisible(n)) return;
                    ctx.globalAlpha = 1;
                    var isRoot = n.id === state.rootNodeName;
                    var isHover = n.id === state.hoverNodeId;
                    var isNeighbor = state.hoverNodeId && neighbors.has(n.id);
                    var depth = state.depthFromRoot.has(n.id) ? state.depthFromRoot.get(n.id) : 99;
                    var degree = state.nodeDegree.get(n.id) || 0;
                    var r = getNodeRadius(n, isHover);
                    var rScreen = Math.max(2, r * state.scale);
                    var p = worldToScreen(n.x || 0, n.y || 0);
                    var nodeAlpha = getNodeAlpha(degree, isRoot, isHover, isNeighbor);

                    ctx.beginPath();
                    ctx.globalAlpha = nodeAlpha;
                    // A page's own colour wins over the distance colours, the root's included (the
                    // root keeps its ring). Hover and its neighbours keep their highlight.
                    var pageColor = shownColor(n.color, palette);
                    ctx.fillStyle = isRoot ? (pageColor || palette.root) : (isHover ? palette.hover : (isNeighbor ? palette.neighbor : (pageColor ? pageColor : (depth <= 1 ? palette.hop1 : (depth <= 2 ? palette.hop2 : palette.distant)))));
                    ctx.arc(p.x, p.y, rScreen, 0, Math.PI * 2);
                    ctx.fill();

                    if(state.showThumbnails && n.imageUrl) {
                        ensureNodeImage(n);
                        var image = getDrawableNodeImage(n);
                        if(image) {
                            var clipRadius = Math.max(2, rScreen - 1.2);
                            ctx.save();
                            ctx.beginPath();
                            ctx.arc(p.x, p.y, clipRadius, 0, Math.PI * 2);
                            ctx.clip();
                            ctx.fillStyle = palette.imageBg;
                            ctx.fillRect(p.x - rScreen, p.y - rScreen, rScreen * 2, rScreen * 2);
                            drawImageCover(image, p.x - rScreen, p.y - rScreen, rScreen * 2);
                            ctx.restore();
                        }
                    }
                    if(isRoot) {
                        ctx.strokeStyle = palette.rootRing;
                        ctx.lineWidth = 2.5;
                        ctx.stroke();
                    } else if(n.color && state.showThumbnails && n.imageUrl) {
                        // The thumbnail covers the fill, so the colour shows as the ring instead.
                        ctx.beginPath();
                        ctx.arc(p.x, p.y, rScreen, 0, Math.PI * 2);
                        ctx.strokeStyle = pageColor;
                        ctx.lineWidth = 2;
                        ctx.stroke();
                    } else {
                        var ring = glow.ringColor(n);
                        if(ring) {
                            ctx.beginPath();
                            ctx.arc(p.x, p.y, rScreen, 0, Math.PI * 2);
                            ctx.strokeStyle = ring;
                            ctx.lineWidth = 1.5;
                            ctx.stroke();
                        }
                    }

                    var labelSize = Math.max(9, (10 + Math.log(degree + 1) * 2) * state.labelScale);
                    if(isRoot || isHover) labelSize = Math.max(labelSize, 13 * state.labelScale);
                    if(isNeighbor) labelSize = Math.max(labelSize * 1.1, 12 * state.labelScale);
                    // label alpha 기준:
                    // 1) 글자 크기(labelSize)가 클수록 진하게 보이도록 선형 매핑
                    // 2) root/hover는 시선 유도를 위해 상한(1.0)에 가깝게 유지
                    // 3) 일반 노드는 약간만 감산해서 너무 흐려지지 않게 유지
                    var labelAlpha = Math.min(1, Math.max(0.2, (labelSize - 7) / 12));
                    if(isHover || isNeighbor) labelAlpha = 1;
                    if(!isRoot && !isHover && !isNeighbor) labelAlpha *= 0.92;
                    if(!isRoot && !isHover && !isNeighbor) labelAlpha *= nodeAlpha;
                    ctx.globalAlpha = labelAlpha;
                    ctx.fillStyle = isRoot ? palette.labelRoot : palette.label;
                    ctx.font = ((isRoot || isHover || isNeighbor) ? 'bold ' : '') + labelSize.toFixed(1) + 'px sans-serif';
                    ctx.fillText(n.id, p.x + rScreen + 4, p.y + 4);
                });

                ctx.globalAlpha = 1;
                updateCounter();
            }

            function createSimulation() {
                if(state.simulation) state.simulation.stop();
                var size = syncCanvasSize();
                recomputeDerivedGraphState();
                state.simulation = d3.forceSimulation(state.nodes)
                    .force('link', d3.forceLink(state.links).id(function(d) { return d.id; }).distance(getLinkDistance))
                    .force('charge', d3.forceManyBody().strength(state.chargeStrength))
                    .force('collide', d3.forceCollide(getNodeRoom))
                    .force('center', d3.forceCenter(size.width / 2, size.height / 2));
                state.simulation.on('tick', draw);
            }

            // Lays the graph out again, after it has grown or a slider has moved. The forces are handed
            // what they had so that they work their sizes out anew, which come from the counts of links
            // recomputed first.
            function restart() {
                if(!state.simulation) return;
                recomputeDerivedGraphState();
                state.simulation.nodes(state.nodes);
                state.simulation.force('link').links(state.links);
                state.simulation.force('charge').strength(state.chargeStrength);
                state.simulation.alpha(0.8).restart();
                updateCounter();
                draw();
            }

            // Neighbours, not links: a page can have several links to one page.
            function countNeighbors(name, links) {
                var neighbors = new Set();
                links.forEach(function(l) { neighbors.add(l.src === name ? l.dst : l.src); });
                return neighbors.size;
            }

            function fetchLinks(name) {
                if(!name || state.fetchedSet.has(name) || state.inFlightSet.has(name)) return;
                state.inFlightSet.add(name);
                $.ajax({
                    url: '/api/links/' + encodeURIComponent(name),
                    success: function(data) {
                        if(name !== state.rootNodeName && countNeighbors(name, data) > maxNeighborsToGoThrough)
                            data.forEach(function(l) { l.onlyBetweenDrawn = true; });
                        state.queueGraph = state.queueGraph.concat(data);
                        state.fetchedSet.add(name);
                        updateCounter();
                    },
                    error: function (jqXHR, textStatus, errorThrown) {
                        console.log(name, jqXHR, textStatus, errorThrown);
                    },
                    complete: function() {
                        state.inFlightSet.delete(name);
                        updateCounter();
                    }
                });
            }

            function processQueueFetch() {
                if(document.hidden || !state.inSight || state.queueFetch.length === 0 || state.nodes.length > state.limit) return;
                if(state.inFlightSet.size >= maxInFlight || state.queueGraph.length >= maxLinksWaiting) return;

                while(state.queueFetch.length > 0) {
                    var next = state.queueFetch.shift();
                    if(!next || state.fetchedSet.has(next) || state.inFlightSet.has(next)) continue;
                    fetchLinks(next);
                    break;
                }
                updateCounter();
            }

            function processQueueGraph() {
                if(!state.inSight || state.queueGraph.length === 0) return;
                var changed = false;
                var consumed = 0;
                while(state.queueGraph.length > 0 && consumed < graphBatchSize) {
                    var v = state.queueGraph.shift();
                    // Asked here and not when the links came: whatever was queued before them is in
                    // the graph by now. Not counted in the batch, since nothing is drawn.
                    if(v.onlyBetweenDrawn && !(getNode(v.src) && getNode(v.dst))) continue;
                    // Nor is a link that is there already: the pages at both its ends answer with it.
                    if(state.linkKeySet.has(linkKey(v.src, v.dst))) continue;
                    if(!getNode(v.src)) {
                        ensureNode(v.src);
                        if(!state.fetchedSet.has(v.src) && !state.inFlightSet.has(v.src)) state.queueFetch.push(v.src);
                        changed = true;
                    }
                    if(!getNode(v.dst)) {
                        ensureNode(v.dst);
                        if(!state.fetchedSet.has(v.dst) && !state.inFlightSet.has(v.dst)) state.queueFetch.push(v.dst);
                        changed = true;
                    }
                    var srcNode = ensureNode(v.src);
                    var dstNode = ensureNode(v.dst);
                    if(v.srcImageUrl && !srcNode.imageUrl) srcNode.imageUrl = v.srcImageUrl;
                    if(v.dstImageUrl && !dstNode.imageUrl) dstNode.imageUrl = v.dstImageUrl;
                    if(v.srcColor && !srcNode.color) srcNode.color = v.srcColor;
                    if(v.dstColor && !dstNode.color) dstNode.color = v.dstColor;
                    changed = addLink(v.src, v.dst) || changed;
                    consumed++;
                }
                if(changed) restart();
                else {
                    recomputeDerivedGraphState();
                    updateCounter();
                }
            }

            function clearIntervals() {
                if(state.intervalFetch) clearInterval(state.intervalFetch);
                if(state.intervalGraph) clearInterval(state.intervalGraph);
                state.intervalFetch = null;
                state.intervalGraph = null;
            }

            // Each batch of links warms the layout again (restart), so it rests once the last is in.
            function start() {
                controls.startLayout(state.simulation);
                if(state.running) return;
                state.running = true;
                state.intervalFetch = setInterval(processQueueFetch, intervalFetchMs);
                state.intervalGraph = setInterval(processQueueGraph, intervalAddMs);
                $('.controlStartD3Canvas.' + id).addClass('active');
                $('.controlStopD3Canvas.' + id).removeClass('active');
            }

            function stop() {
                state.running = false;
                if(state.simulation) state.simulation.stop();
                clearIntervals();
                $('.controlStartD3Canvas.' + id).removeClass('active');
                $('.controlStopD3Canvas.' + id).addClass('active');
                updateCounter();
            }

            function nodeAt(screenX, screenY) {
                for(var i = state.nodes.length - 1; i >= 0; i--) {
                    var n = state.nodes[i];
                    if(!isNodeVisible(n)) continue;
                    var r = getNodeRadius(n, false);
                    var p = worldToScreen(n.x || 0, n.y || 0);
                    var rScreen = Math.max(2, r * state.scale);
                    var dx = p.x - screenX;
                    var dy = p.y - screenY;
                    if(dx * dx + dy * dy <= (rScreen + 3) * (rScreen + 3)) return n;
                }
                return null;
            }

            function bindCanvasEvents() {
                $(canvasSelector).off('.d3canvas' + id);
                $(document).off('.d3canvasDoc' + id);
                $(canvasSelector).on('mousemove.d3canvas' + id, function(e) {
                    var rect = canvas.getBoundingClientRect();
                    var x = e.clientX - rect.left;
                    var y = e.clientY - rect.top;
                    var n = nodeAt(x, y);
                    state.hoverNodeId = n ? n.id : null;
                    draw();
                });
                $(document).on('mousemove.d3canvasDoc' + id, function(e) {
                    if(!state.dragNode && !state.isPanning) return;
                    var rect = canvas.getBoundingClientRect();
                    var x = e.clientX - rect.left;
                    var y = e.clientY - rect.top;
                    var world = screenToWorld(x, y);
                    if(state.dragNode) {
                        state.dragNode.fx = world.x;
                        state.dragNode.fy = world.y;
                        state.simulation.alphaTarget(0.3).restart();
                        draw();
                        return;
                    }
                    if(state.isPanning) {
                        state.panX += (x - state.lastMouseX);
                        state.panY += (y - state.lastMouseY);
                        state.lastMouseX = x;
                        state.lastMouseY = y;
                        draw();
                    }
                });
                $(canvasSelector).on('wheel.d3canvas' + id, function(e) {
                    var oe = e.originalEvent;
                    if(!oe.ctrlKey && !oe.metaKey) {
                        return;
                    }
                    e.preventDefault();
                    var rect = canvas.getBoundingClientRect();
                    var x = oe.clientX - rect.left;
                    var y = oe.clientY - rect.top;
                    var worldBefore = screenToWorld(x, y);
                    var zoomFactor = oe.deltaY < 0 ? 1.1 : 0.9;
                    state.scale = Math.max(minScale, Math.min(maxScale, state.scale * zoomFactor));
                    state.panX = x - worldBefore.x * state.scale;
                    state.panY = y - worldBefore.y * state.scale;
                    draw();
                });
                $(canvasSelector).on('mousedown.d3canvas' + id, function(e) {
                    var rect = canvas.getBoundingClientRect();
                    var x = e.clientX - rect.left;
                    var y = e.clientY - rect.top;
                    var world = screenToWorld(x, y);
                    var n = nodeAt(x, y);
                    state.mouseDownAt = new Date().getTime();
                    state.mouseDownNodeId = n ? n.id : null;
                    state.lastMouseX = x;
                    state.lastMouseY = y;
                    if(n) {
                        state.dragNode = n;
                        n.fx = world.x;
                        n.fy = world.y;
                        state.simulation.alphaTarget(0.3).restart();
                    } else {
                        state.isPanning = true;
                    }
                });
                $(canvasSelector).on('mouseup.d3canvas' + id, function(e) {
                    var rect = canvas.getBoundingClientRect();
                    var x = e.clientX - rect.left;
                    var y = e.clientY - rect.top;
                    finishPointerInteraction(x, y);
                });
                $(document).on('mouseup.d3canvasDoc' + id, function(e) {
                    if(!state.dragNode && !state.isPanning && !state.mouseDownNodeId) return;
                    var rect = canvas.getBoundingClientRect();
                    var x = e.clientX - rect.left;
                    var y = e.clientY - rect.top;
                    finishPointerInteraction(x, y);
                });
                $(canvasSelector).on('mouseleave.d3canvas' + id, function() {
                    state.hoverNodeId = null;
                    draw();
                });
            }

            function finishPointerInteraction(x, y) {
                    var world = screenToWorld(x, y);
                    var n = nodeAt(x, y);
                    var diff = new Date().getTime() - state.mouseDownAt;
                    if(n && state.mouseDownNodeId === n.id && diff < 300) {
                        if (enableWikiLink) {
                        stop();
                        location.href = '/w/' + encodeURIComponent(n.id);
                        }
                    } else if(n) {
                        fetchLinks(n.id);
                    }
                    if(state.dragNode) {
                        state.dragNode.fx = world.x;
                        state.dragNode.fy = world.y;
                        state.dragNode = null;
                    }
                    state.isPanning = false;
                    state.simulation.alphaTarget(0);
                    state.mouseDownNodeId = null;
                    draw();
            }

            function render() {
                state.started = true;
                clearIntervals();
                state.limit = 500;
                state.running = false;
                state.queueFetch = [];
                state.queueGraph = [];
                state.fetchedSet = new Set();
                state.inFlightSet = new Set();
                state.nodeById = new Map();
                state.linkKeySet = new Set();
                state.adjacency = new Map();
                state.nodes = [];
                state.links = [];
                state.nodeDegree = new Map();
                state.depthFromRoot = new Map();
                state.hoverNodeId = null;
                state.panX = 0;
                state.panY = 0;
                state.scale = initialScale;

                var wikiContextName = $('.aspectRatioWrapper.' + id + ' input[name=wikiContextName]').val();
                state.rootNodeName = wikiContextName;
                var size = syncCanvasSize();
                var root = ensureNode(wikiContextName);
                root.fx = size.width / 2;
                root.fy = size.height / 2;
                state.panX = size.width * (1 - state.scale) / 2;
                state.panY = size.height * (1 - state.scale) / 2;
                state.queueFetch = [wikiContextName];

                createSimulation();
                bindCanvasEvents();
                restart();
                start();
            }

            var controls = window.AhaWikiD3CanvasControls;

            controls.bindActionControl('.controlStartD3Canvas.' + id, function() {
                start();
            });

            controls.bindActionControl('.controlStopD3Canvas.' + id, function() {
                stop();
            });

            controls.bindActionControl('.moreD3Canvas.' + id, function() {
                state.limit = state.nodes.length + 500;
                updateCounter();
            });

            controls.bindActionControl('.toggleFullscreenD3Canvas.' + id, function() {
                toggleFullscreen();
            });

            controls.bindRangeControl('.focusDepthD3Canvas.' + id, function() {
                state.focusDepth = parseInt($(this).val(), 10);
                $('.focusDepthValueD3Canvas.' + id).text('≤ ' + state.focusDepth);
                updateCounter();
                draw();
            });

            controls.bindRangeControl('.degreeFilterD3Canvas.' + id, function() {
                state.minDegree = parseInt($(this).val(), 10);
                $('.degreeFilterValueD3Canvas.' + id).text(state.minDegree === 0 ? 'all' : ('≥ ' + state.minDegree));
                updateCounter();
                draw();
            });

            controls.bindRangeControl('.labelScaleD3Canvas.' + id, function() {
                state.labelScale = parseFloat($(this).val());
                $('.labelScaleValueD3Canvas.' + id).text(state.labelScale.toFixed(1) + 'x');
                draw();
            });

            controls.bindRangeControl('.nodeScaleD3Canvas.' + id, function() {
                state.nodeScale = parseFloat($(this).val());
                $('.nodeScaleValueD3Canvas.' + id).text(state.nodeScale.toFixed(1) + 'x');
                restart();
            });

            controls.bindRangeControl('.linkDistanceD3Canvas.' + id, function() {
                state.linkDistance = parseInt($(this).val(), 10);
                $('.linkDistanceValueD3Canvas.' + id).text(state.linkDistance);
                restart();
            });

            controls.bindRangeControl('.chargeStrengthD3Canvas.' + id, function() {
                state.chargeStrength = parseInt($(this).val(), 10);
                $('.chargeStrengthValueD3Canvas.' + id).text(state.chargeStrength);
                restart();
            });

            controls.bindActionControl('.thumbnailToggleD3Canvas.' + id, function() {
                state.showThumbnails = !state.showThumbnails;
                $('.thumbnailToggleD3Canvas.' + id).prop('checked', state.showThumbnails);
                $('.thumbnailToggleValueD3Canvas.' + id).text(state.showThumbnails ? 'ON' : 'OFF');
                restart();
            });

            $(document).on('fullscreenchange.d3canvas' + id, function() {
                var oldWidth = canvas.width;
                var oldHeight = canvas.height;
                keepViewportCenteredAfterResize(oldWidth, oldHeight);
                updateFullscreenButton();
                draw();
            });

            $(document).on('ahawiki:themeChanged.d3canvas' + id, function() {
                draw();
            });

            window['adjacentPagesD3CanvasEngine' + id] = {
                render: render,
                start: start,
                stop: stop,
                restart: restart,
            };

            updateFullscreenButton();
            // The graph sits at the foot of the page, and its layout took 30 seconds of a phone's main
            // thread on a page nobody had scrolled through. It starts when it is about to be seen.
            controls.drawInSight($wrapper.get(0), {
                draw: function() { if(!state.started) render(); },
                runningSimulation: function() { return state.running ? state.simulation : null; },
                onSight: function(inSight) { state.inSight = inSight; },
            });
        });
    }
};

window.AhaWikiAdjacentPagesGraph.create(
    document.currentScript.getAttribute('data-graph-id'),
    document.currentScript.getAttribute('data-enable-wiki-link') === 'true'
);
