(function(window, $) {
    if(window.AhaWikiD3CanvasControls) return;

    // Only the template can give a file its digest, so the address comes on this script's tag.
    var d3Url = document.currentScript && document.currentScript.getAttribute('data-library');

    // The graphs in the page, and what each is to be told (whileInPage).
    var graphs = [];
    function forgetRemoved() {
        graphs = graphs.filter(function(graph) { return graph.canvas.isConnected; });
    }
    function tellGraphs(what) {
        forgetRemoved();
        graphs.forEach(function(graph) { if(graph.told[what]) graph.told[what](); });
    }
    $(document).on('ahawiki:themeChanged', function() { tellGraphs('theme'); });
    // A web font comes in slices, asked for by the letters that need them.
    if(document.fonts && document.fonts.addEventListener) {
        document.fonts.addEventListener('loadingdone', function() { tellGraphs('fonts'); });
    }

    // The faces of a web font once more, under a name for canvases. The page's text takes a slice only
    // if it is there when the page is first drawn (font-display: optional), so that the text does not
    // move when it comes. A graph is drawn later, of names that stand nowhere in the text, and by the
    // same rule had the syllables whose slice was late in the device's own font, in the middle of a
    // name: 15 of the 57 Korean names of a [[PageMap]] one time, none another. Nothing moves in a
    // canvas, so these are used whenever they come. They are the same files, asked for once.
    var canvasFamilies = {};
    function canvasFamily(family) {
        if(family in canvasFamilies) return canvasFamilies[family];
        canvasFamilies[family] = null;
        Array.from(document.styleSheets).some(function(sheet) {
            var rules;
            try { rules = Array.from(sheet.cssRules); }
            catch(e) { return false; } // of another origin
            var faces = rules.filter(function(rule) {
                return rule.type === CSSRule.FONT_FACE_RULE && unquoted(rule.style.getPropertyValue('font-family')) === family;
            });
            faces.forEach(function(face) {
                function its(name) { return face.style.getPropertyValue(name); }
                var files = its('src').replace(/url\(\s*["']?([^"')]+)["']?\s*\)/g, function(all, url) { return 'url("' + new URL(url, sheet.href || document.baseURI) + '")'; });
                var descriptors = { display: 'swap' };
                if(its('font-style')) descriptors.style = its('font-style');
                if(its('font-weight')) descriptors.weight = its('font-weight');
                if(its('unicode-range')) descriptors.unicodeRange = its('unicode-range');
                document.fonts.add(new FontFace(family + ' in a canvas', files, descriptors));
            });
            if(faces.length) canvasFamilies[family] = '"' + family + ' in a canvas"';
            return faces.length > 0;
        });
        return canvasFamilies[family];
    }
    function unquoted(name) { return name.trim().replace(/^(["'])(.*)\1$/, '$2'); }

    window.AhaWikiD3CanvasControls = {
        bindRangeControl: function(selector, onChange) {
            $(selector).off('input change').on('input change', function() {
                onChange.call(this);
            });
        },
        bindActionControl: function(selector, action) {
            $(selector).off('click').on('click', function() {
                action();
                return false;
            });
        },
        // Warms a graph's layout, and leaves it to cool and stop, as it does after a node has been
        // dragged. Until 2026-12-17 both graphs held theirs at 0.3 for as long as the page was open:
        // a third of a core, for a graph that had long stopped changing.
        startLayout: function(simulation) {
            simulation.alpha(Math.max(simulation.alpha(), 0.3)).restart();
        },
        // A colour of the wiki's theme, as it is now.
        cssVar: function(name, fallback) {
            return getComputedStyle(document.documentElement).getPropertyValue(name).trim() || fallback;
        },
        // The typeface of the text around a graph, for the names in it. A graph is to be drawn again
        // when a font has come (whileInPage). Until 2026-12-27 a #!Graph and the graph of adjacent pages
        // wrote in the device's sans-serif, on a page that is in Pretendard since the 20th.
        fontOf: function(canvas) {
            var families = getComputedStyle(canvas).fontFamily;
            var own = canvasFamily(unquoted(families.split(',')[0]));
            return own ? own + ', ' + families : families;
        },
        // The pages a graph holds and the links between them, each there once.
        //   pages.nodes, pages.links        -- {id} and {src, dst, source, target}, as d3 takes them
        //   pages.get(id), pages.put(id)    -- the page of this name; put() makes it if it is not there
        //   pages.linked(src, dst)          -- whether there is a link from the one to the other
        //   pages.link(src, dst)            -- puts one there, and answers whether it is new
        //   pages.neighborsOf(id)           -- the names of the pages it is linked with, either way
        // src and dst are the names at a link's ends. source and target are d3's: names at first, and the
        // pages themselves once they are laid out. Until 2026-12-27 a #!Graph looked for names in them, and
        // the first move of its Min degree slider took every link off it.
        createPages: function() {
            var byId = new Map();
            var keys = new Set();
            var neighbors = new Map();
            function keyOf(src, dst) { return src + '->' + dst; }
            function tie(id, other) {
                if(!neighbors.has(id)) neighbors.set(id, new Set());
                neighbors.get(id).add(other);
            }
            var pages = {
                nodes: [],
                links: [],
                get: function(id) { return byId.get(id); },
                put: function(id) {
                    if(!byId.has(id)) {
                        var node = { id: id };
                        byId.set(id, node);
                        pages.nodes.push(node);
                    }
                    return byId.get(id);
                },
                linked: function(src, dst) { return keys.has(keyOf(src, dst)); },
                link: function(src, dst) {
                    if(pages.linked(src, dst)) return false;
                    keys.add(keyOf(src, dst));
                    tie(src, dst);
                    tie(dst, src);
                    pages.links.push({ src: src, dst: dst, source: src, target: dst });
                    return true;
                },
                neighborsOf: function(id) { return neighbors.get(id) || new Set(); }
            };
            return pages;
        },
        // Calls back once d3 is there. It is a third of the script every page carried until
        // 2026-12-18, and only a graph uses it.
        withD3: function(then) {
            if(window.d3) then();
            else window.AhaWiki.loadScript(d3Url).then(then).catch(function(error) { console.error(error); });
        },
        // Tells a graph that the wiki's theme has changed, or that a web font has come, for as long as
        // its canvas is in the page.
        //   told.theme(), told.fonts() -- either may be left out
        // The editor's preview draws a page's graphs anew after each pause in the typing. Until
        // 2026-12-26 each graph listened to the document for itself, and one that had been replaced
        // was kept by that, and drawn at every change of theme; a [[PageMap]], at every font as well.
        whileInPage: function(canvas, told) {
            forgetRemoved();
            graphs.push({ canvas: canvas, told: told });
        },
        // Draws a graph when it is first in sight, stops its layout while nobody can see it, and takes
        // the layout up again from where it was. In sight is within 300px of it, so that it moves by
        // the time it is seen.
        //   graph.draw()              -- draws it, with d3 there
        //   graph.runningSimulation() -- its layout, or null while it is stopped or not yet drawn
        //   graph.onSight(inSight)    -- told first, at once and then at each change
        drawInSight: function(element, graph) {
            var controls = this;
            var asked = false;
            var seen = false;
            function rest() {
                var simulation = graph.runningSimulation();
                if(!simulation) return;
                if(seen) simulation.restart();
                else simulation.stop();
            }
            function tell(inSight) {
                seen = inSight;
                graph.onSight(inSight);
                if(inSight && !asked) {
                    asked = true;
                    controls.withD3(function() {
                        graph.draw();
                        rest();
                    });
                }
                else rest();
            }
            if(typeof IntersectionObserver !== 'function') {
                tell(true);
                return;
            }
            new IntersectionObserver(function(entries) {
                tell(entries[entries.length - 1].isIntersecting);
            }, { rootMargin: '300px' }).observe(element);
        },
        // Which part of a graph its canvas shows, and what changes that the same way in every graph:
        // Ctrl + scroll, two fingers, and the two zoom buttons. The mouse, which drags pages as well,
        // is bindMouse's, below; it moves the graph with moveBy().
        //   options.minScale, options.maxScale
        //   options.zoomIn, options.zoomOut -- the selectors of the two buttons
        //   options.onChange()              -- told after each change, to draw it
        // A point (x, y) of the layout is drawn at (x * scale + panX, y * scale + panY).
        createView: function(canvas, options) {
            var buttonStep = 1.25;
            var wheelStep = 1.1;
            // A phone has up to four dots to the px. Past two the eye gains little, and the canvas
            // has twice the dots to fill.
            var maxDotsPerPx = 2;
            var view = {
                width: 0,
                height: 0,
                panX: 0,
                panY: 0,
                scale: 1,
                // Gives the canvas the size it is shown at, and has to be called before each drawing.
                // The size is in the screen's own dots -- until 2026-12-18 in px, and a phone, which has
                // two or three dots to the px, showed every graph blurred. What is drawn is measured in
                // px all the same: the canvas is told how many dots that is. What was in the middle of
                // the graph stays there when the size changes.
                fit: function() {
                    var width = $(canvas).width() || 800;
                    var height = $(canvas).height() || 450;
                    var dots = Math.min(window.devicePixelRatio || 1, maxDotsPerPx);
                    // Whole, as the canvas will have it: one compared with 340.4 is never right, and is
                    // made anew for each drawing.
                    var across = Math.round(width * dots);
                    var down = Math.round(height * dots);
                    if(canvas.width !== across || canvas.height !== down) {
                        canvas.width = across;
                        canvas.height = down;
                    }
                    canvas.getContext('2d').setTransform(across / width, 0, 0, down / height, 0, 0);
                    if(view.width) {
                        view.panX += (width - view.width) / 2;
                        view.panY += (height - view.height) / 2;
                    }
                    view.width = width;
                    view.height = height;
                },
                toScreen: function(x, y) {
                    return { x: x * view.scale + view.panX, y: y * view.scale + view.panY };
                },
                toWorld: function(x, y) {
                    return { x: (x - view.panX) / view.scale, y: (y - view.panY) / view.scale };
                },
                // A line between two pages, in the stroke the canvas has been given.
                drawLine: function(from, to) {
                    var ctx = canvas.getContext('2d');
                    var a = view.toScreen(from.x || 0, from.y || 0);
                    var b = view.toScreen(to.x || 0, to.y || 0);
                    ctx.beginPath();
                    ctx.moveTo(a.x, a.y);
                    ctx.lineTo(b.x, b.y);
                    ctx.stroke();
                },
                // Where on the canvas a mouse event or a finger is.
                at: function(pointer) {
                    var rect = canvas.getBoundingClientRect();
                    return { x: pointer.clientX - rect.left, y: pointer.clientY - rect.top };
                },
                moveBy: function(dx, dy) {
                    view.panX += dx;
                    view.panY += dy;
                    options.onChange();
                },
                // Larger or smaller around a point of the canvas, which goes on showing what it shows.
                zoomAt: function(x, y, factor) {
                    var under = view.toWorld(x, y);
                    view.scale = Math.max(options.minScale, Math.min(options.maxScale, view.scale * factor));
                    view.panX = x - under.x * view.scale;
                    view.panY = y - under.y * view.scale;
                    options.onChange();
                }
            };

            function zoomAtMiddle(factor) {
                view.zoomAt(view.width / 2, view.height / 2, factor);
            }
            this.bindActionControl(options.zoomIn, function() { zoomAtMiddle(buttonStep); });
            this.bindActionControl(options.zoomOut, function() { zoomAtMiddle(1 / buttonStep); });

            canvas.addEventListener('wheel', function(e) {
                if(!e.ctrlKey && !e.metaKey) return;
                e.preventDefault();
                var at = view.at(e);
                view.zoomAt(at.x, at.y, Math.pow(wheelStep, -Math.sign(e.deltaY)));
            }, { passive: false });

            // One finger scrolls the page, as it does on everything else: a graph is as wide as a phone,
            // and one that took the finger would not let its reader past. Two move and zoom the graph.
            // In fullscreen there is no page to scroll, and one finger moves the graph. adjacent.less
            // tells the browser the same (touch-action), and the two have to agree.
            var held = null;        // the fingers as last seen: their middle, and how far they are from it
            var taken = false;      // two fingers have had the graph, and one or both are still down
            function look(touches) {
                var fingers = Array.prototype.map.call(touches, view.at);
                if(!fingers.length) return null;
                var mean = function(of) { return fingers.reduce(function(sum, finger) { return sum + of(finger); }, 0) / fingers.length; };
                var x = mean(function(finger) { return finger.x; });
                var y = mean(function(finger) { return finger.y; });
                return { x: x, y: y, spread: mean(function(finger) { return Math.hypot(finger.x - x, finger.y - y); }) };
            }
            // A finger more or less moves the middle of them, and that is not the hand moving.
            function fingersChanged(e) {
                held = look(e.targetTouches);
                if(!held) taken = false;
            }
            canvas.addEventListener('touchstart', fingersChanged, { passive: true });
            canvas.addEventListener('touchend', fingersChanged);
            canvas.addEventListener('touchcancel', fingersChanged);
            canvas.addEventListener('touchmove', function(e) {
                var before = held;
                held = look(e.targetTouches);
                // Not cancelable: the page is scrolling already, and goes on.
                if(!e.cancelable || !before) return;
                if(e.targetTouches.length > 1) taken = true;
                // Fullscreen, or the window filled where there is none (.windowFilled, AhaWiki.AdjacentPagesGraph.js).
                var fillsScreen = (document.fullscreenElement && document.fullscreenElement.contains(canvas)) || !!canvas.closest('.windowFilled');
                if(!taken && !fillsScreen) return;
                // Every move the graph follows. After one that is left to the browser, Chrome sends
                // only some of the rest, and those not cancelable.
                e.preventDefault();
                view.panX += held.x - before.x;
                view.panY += held.y - before.y;
                view.zoomAt(held.x, held.y, before.spread && held.spread ? held.spread / before.spread : 1);
            }, { passive: false });

            // A phone turned on its side, a window made wider. A graph at rest is drawn by its glow, and
            // one too small for a glow by nothing.
            if(typeof ResizeObserver === 'function') new ResizeObserver(function() { options.onChange(); }).observe(canvas);

            return view;
        },
        // A graph's pages and the ground between them under the mouse, the same in every graph, and
        // the left button only. A page pressed is dragged, and stays where it is let go; the ground
        // pressed moves the graph. A page pressed and let go within 300ms is a click, which goes to
        // that page in a graph that links to pages; let go over a page otherwise, the graph is told
        // (onDrop). Once pressed, the mouse is followed over the whole page, so a drag that leaves
        // the graph goes on until the button is let go.
        //
        // Each graph had this in its own script until 2026-12-19, and the two had come apart: a drag
        // in a #!Graph or a [[PageMap]] stopped at the graph's edge, and the adjacent-pages graph kept
        // two listeners on the document for as long as the page was open.
        //   options.nodeAt(x, y)  -- the page drawn at a point of the canvas, or null
        //   options.simulation()  -- the graph's layout, which a dragged page warms; null until drawn
        //   options.onHover(node) -- the page under the mouse, or null: at each move, and when let go
        //   options.draw()
        //   options.linkToPages   -- whether a click goes to the page
        //   options.onLeave()     -- told before going there
        //   options.onDrop(node)  -- optional
        //   options.nodesStay     -- optional: a page has its place ([[PageMap]]). Pressed and moved more
        //                            than a hand shakes, it is the ground that was pressed.
        bindMouse: function(canvas, view, options) {
            var clickMs = 300;
            var shakePx = 3;
            var pressed = null;     // while the button is down: the page pressed or null, where the mouse last was, and when
            function warm(alphaTarget) {
                var simulation = options.simulation();
                if(simulation) simulation.alphaTarget(alphaTarget).restart();
            }
            function pin(node, at) {
                var world = view.toWorld(at.x, at.y);
                node.fx = world.x;
                node.fy = world.y;
            }
            function hover(node) {
                options.onHover(node);
                options.draw();
            }
            function follow(e) {
                // Let go where the page did not hear it -- over a menu, or in another window -- the
                // press ends where the mouse was last seen with the button down.
                if(!(e.buttons & 1)) return letGo(pressed.at);
                var at = view.at(e);
                if(pressed.node && options.nodesStay) {
                    if(Math.hypot(at.x - pressed.at.x, at.y - pressed.at.y) <= shakePx) return;
                    pressed.node = null;
                }
                if(pressed.node) {
                    pin(pressed.node, at);
                    warm(0.3);
                    options.draw();
                } else {
                    view.moveBy(at.x - pressed.at.x, at.y - pressed.at.y);
                }
                pressed.at = at;
            }
            function up(e) {
                letGo(view.at(e));
            }
            function letGo(at) {
                document.removeEventListener('mousemove', follow);
                document.removeEventListener('mouseup', up);
                var press = pressed;
                pressed = null;
                // A page dragged is under the mouse wherever it is let go, though the layout may not
                // have drawn it there yet; until 2026-12-19 it was looked for there, and a page let go
                // within a frame of its last move was not found. The ground may be let go over a page.
                var node = press.node || options.nodeAt(at.x, at.y);
                if(press.node && !options.nodesStay) pin(press.node, at);
                var simulation = options.simulation();
                if(simulation) simulation.alphaTarget(0);
                var inside = at.x >= 0 && at.y >= 0 && at.x <= view.width && at.y <= view.height;
                hover(inside ? node : null);
                if(press.node && Date.now() - press.when < clickMs) {
                    if(options.linkToPages) {
                        options.onLeave();
                        location.href = '/w/' + window.AhaWiki.PageNameUrl.encode(press.node.id);
                    }
                }
                else if(node && options.onDrop) options.onDrop(node);
            }
            canvas.addEventListener('mousedown', function(e) {
                if(e.button !== 0) return;
                if(pressed) letGo(pressed.at);
                var at = view.at(e);
                var node = options.nodeAt(at.x, at.y);
                pressed = { node: node, at: at, when: Date.now() };
                if(node && !options.nodesStay) {
                    pin(node, at);
                    warm(0.3);
                }
                document.addEventListener('mousemove', follow);
                document.addEventListener('mouseup', up);
            });
            canvas.addEventListener('mousemove', function(e) {
                if(pressed) return;
                var at = view.at(e);
                hover(options.nodeAt(at.x, at.y));
            });
            canvas.addEventListener('mouseleave', function() {
                if(!pressed) hover(null);
            });
        }
    };

    // A graph's Control and Metrics panels open and close from their button. Delegated, so it is
    // bound once for every graph on the page, whichever script draws it.
    // In a narrow graph only one of the two is shown at a time. That is adjacent.less's doing, which
    // takes the other's button away while one is open; until 2026-11-26 this handler closed the other
    // itself, below a width it had to know as well as the stylesheet did.
    $(document).on('click', '.adjacentPagesHud .hudToggle', function() {
        var body = document.getElementById(this.getAttribute('aria-controls'));
        if(!body) return;
        var open = this.getAttribute('aria-expanded') !== 'true';
        body.hidden = !open;
        this.setAttribute('aria-expanded', String(open));
    });
})(window, jQuery);
