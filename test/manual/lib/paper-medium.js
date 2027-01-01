// A document drawn as a sheet of paper has it, for a harness: the stylesheets' `print` rules
// applied and their `screen` ones not. A page cannot ask the browser for the print medium -- that
// takes DevTools (Emulation.setEmulatedMedia) -- but it can rewrite the conditions of the rules it
// has loaded, and the drawing that follows is the one paper gets, as far as the rules go.
//
// What it is not: a sheet. Nothing is cut into pages, so `break-after` and the like are read off
// the rules (getComputedStyle), not seen. And a width of a `@media` is the frame's, which stands in
// for the sheet's: 794px is A4 at the 96 to an inch a browser counts.
(function () {
    'use strict';

    /**
     * A condition of `@media` as it is on paper: `print` is every medium, and one that names
     * `screen` is none, whatever it asks of the width besides. One that names neither -- a width
     * alone, `(pointer: coarse)` -- is what it was.
     */
    const onPaper = (query) => {
        if (/\bprint\b/.test(query)) return query.replace(/\b(only\s+)?print\b/g, 'all');
        return /\bscreen\b/.test(query) ? 'not all' : query;
    };
    window.onPaperCondition = (condition) => condition.split(',').map((query) => onPaper(query.trim())).join(', ');

    const rewrite = (rules) => {
        let changed = 0;
        for (const rule of rules) {
            if (rule.media && rule.media.mediaText) {
                const now = window.onPaperCondition(rule.media.mediaText);
                if (now !== rule.media.mediaText) { rule.media.mediaText = now; changed++; }
            }
            if (rule.cssRules) changed += rewrite(rule.cssRules);
        }
        return changed;
    };

    /** Rewrites every stylesheet of `doc`, and answers how many conditions it changed. */
    window.asOnPaper = function (doc) {
        let changed = 0;
        for (const sheet of doc.styleSheets) {
            if (sheet.media && sheet.media.mediaText) {
                const now = window.onPaperCondition(sheet.media.mediaText);
                if (now !== sheet.media.mediaText) { sheet.media.mediaText = now; changed++; }
            }
            changed += rewrite(sheet.cssRules);
        }
        return changed;
    };
})();
