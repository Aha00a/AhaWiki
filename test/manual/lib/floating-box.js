// Whether a thing on the page can be pressed: is it the thing on top where it is drawn? Something
// may lie over it and take the click meant for it -- with nothing to see, which is why the page is
// asked and not looked at.
//
// Shared by the harnesses that put a page's blocks beside a box floating at the right
// (table-sticky, contents-float), by phone-layout, which asks how high a small button takes a
// press, and by scripts/click-sweep.mjs, which asks both of a site's pages. One file, so that a
// harness and the sweep cannot come to mean different things by "on top", or by "takes a press".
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
        var count = Math.min(linesOf(element).length, 4);
        var over = null;
        for (var i = 0; i < count; i++) {
            var line = inSight(element, i);
            if (!line) continue;
            for (var k = 0; k < 3; k++) {
                var x = line.left + line.width * [0.5, 0.15, 0.85][k];
                var hit = document.elementFromPoint(x, line.top + line.height / 2);
                if (hit === element || (hit && element.contains(hit))) return null;
                if (!over) over = hit || document.documentElement;
            }
        }
        return over;
    };

    // The boxes an element is drawn in, one to a line it is on.
    function linesOf(element) {
        return Array.prototype.filter.call(element.getClientRects(), function (r) { return r.width >= 2 && r.height >= 2; });
    }

    // Line i of the element, brought into sight within the nearest box that scrolls sideways. A
    // link on two lines of a wide cell has its end on one and its start on the next, and its whole
    // box can be wider than the box it scrolls in: brought to the middle as a whole, neither piece
    // is in sight (ahawiki.net's MacroInclude, on a phone, 2026-12-19). A person scrolls the table
    // to one piece or the other, and so does this.
    function inSight(element, i) {
        var line = linesOf(element)[i];
        if (!line) return null;
        for (var box = element.parentElement; box && box !== document.body; box = box.parentElement) {
            var style = getComputedStyle(box);
            if (!/auto|scroll/.test(style.overflowX) || box.scrollWidth <= box.clientWidth) continue;
            var seen = box.getBoundingClientRect();
            var middle = line.left + line.width / 2;
            if (middle < seen.left || middle > seen.right) {
                box.scrollLeft += middle - (seen.left + seen.width / 2);
                line = linesOf(element)[i];
            }
            break;
        }
        return line;
    }

    // Whether a press `dy` px above or below the element's middle, on its own line, lands on it: on
    // the element, on something in it, or on one of its labels, which pass a press on to it. A small
    // button that takes a press 24px high has an invisible ::after doing it, which belongs to the
    // element, and its box does not show. The phone-layout harness and click-sweep.mjs --measure
    // ask by this.
    window.pressedAt = function (element, dy) {
        var hit = window.pressAt(element, dy);
        if (!hit) return false;
        if (hit === element || element.contains(hit)) return true;
        return Array.prototype.some.call(element.labels || [], function (label) { return label === hit || label.contains(hit); });
    };

    // What a press `dy` px above or below the element's middle lands on: the topmost element there.
    window.pressAt = function (element, dy) {
        var r = element.getBoundingClientRect();
        return document.elementFromPoint(r.left + r.width / 2, r.top + r.height / 2 + dy);
    };

    // Whether an element is drawn at all: a thing not drawn, or hidden on purpose, is not there to
    // be pressed, or read.
    window.isDrawn = function (element) {
        var style = getComputedStyle(element);
        return style.visibility !== 'hidden' && style.display !== 'none' && element.getClientRects().length > 0;
    };

    // The words a report names an element by: what it says, or else what it is called.
    window.wordsOf = function (element) {
        var words = element.textContent || element.getAttribute('aria-label') || element.getAttribute('title')
            || element.getAttribute('placeholder') || element.getAttribute('name') || '';
        return words.trim().replace(/\s+/g, ' ').slice(0, 40);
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
