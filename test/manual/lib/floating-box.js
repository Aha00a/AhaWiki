// Whether a thing on the page can be pressed: is it the thing on top where it is drawn? Something
// may lie over it and take the click meant for it -- with nothing to see, which is why the page is
// asked and not looked at.
//
// Shared by the harnesses that put a page's blocks beside a box floating at the right
// (table-sticky, contents-float) and by scripts/click-sweep.mjs, which asks it of a site's pages.
// One file, so that a harness and the sweep cannot come to mean different things by "on top".
(function () {
    'use strict';

    // What is over `element`, when nowhere on it is the element itself on top: the thing that
    // takes a click meant for it. null when some part of it can be pressed, or it is not drawn.
    //
    // Asked at three points along each line it is drawn on, not at its middle alone. The middle of
    // a link that wraps onto a second line is not on the link; and a link whose end lies under a
    // block's Edit button, or under the corner a code block keeps clear for its buttons, can still
    // be pressed on the rest of it. That it is partly hidden is for the eye to mind.
    window.whatIsOver = function (element) {
        // In view first: nothing is at a point outside the window. In the middle of what it is
        // in, sideways too: a wide table scrolls sideways under a first column that stays, and a
        // cell brought only to the nearest edge lies under that column, where nobody scrolling the
        // table would leave it (aha00a.com's PlayFramework, 2026-12-19).
        element.scrollIntoView({ block: 'center', inline: 'center' });
        var lines = Array.prototype.filter.call(element.getClientRects(), function (r) { return r.width >= 2 && r.height >= 2; });
        var over = null;
        for (var i = 0; i < lines.length && i < 4; i++) {
            for (var k = 0; k < 3; k++) {
                var x = lines[i].left + lines[i].width * [0.5, 0.15, 0.85][k];
                var hit = document.elementFromPoint(x, lines[i].top + lines[i].height / 2);
                if (hit === element || (hit && element.contains(hit))) return null;
                if (!over) over = hit || document.documentElement;
            }
        }
        return over;
    };

    // How a harness or the sweep names an element in a line of its report.
    window.namedForAReport = function (element) {
        if (!element || element === document.documentElement) return 'nothing';
        var classes = typeof element.className === 'string' ? element.className.trim() : '';
        return element.tagName.toLowerCase() + (element.id ? '#' + element.id : '') + (classes ? '.' + classes.split(/\s+/).join('.') : '');
    };

    // The links of `box` that cannot be pressed, each as a line saying what lies over it.
    window.linksUnderSomething = function (box) {
        var under = [];
        Array.prototype.forEach.call(box.querySelectorAll('a'), function (link) {
            var over = window.whatIsOver(link);
            if (over) under.push(link.textContent + ' is under ' + window.namedForAReport(over));
        });
        return under;
    };
})();
