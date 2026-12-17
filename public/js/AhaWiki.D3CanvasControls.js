(function(window, $) {
    if(window.AhaWikiD3CanvasControls) return;

    // Only the template can give a file its digest, so the address comes on this script's tag.
    var d3Url = document.currentScript && document.currentScript.getAttribute('data-library');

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
        // Calls back once d3 is there. It is a third of the script every page carried until
        // 2026-12-18, and only a graph uses it.
        withD3: function(then) {
            if(window.d3) then();
            else window.AhaWiki.loadScript(d3Url).then(then).catch(function(error) { console.error(error); });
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
