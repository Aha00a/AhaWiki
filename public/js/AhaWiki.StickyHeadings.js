// A sorted table's headings that stay in view while the page scrolls past a long table: the rules
// are .stickyHeaderRows() and .stickyHeaderColumn() in _mixins.less, and this writes the two
// things only the browser knows. AhaWiki.PageView.js calls it for the tables it sets up; it was
// inline there until 2026-12-17, when test/manual/table-sticky/ needed the same code without the
// rest of the page.
//
// 1. Each header row's offset: the height of the rows above it -- the headings, then the filter
//    row tablesorter adds -- written on the row as --sticky-top.
//
// 2. Whether the table fits its box. A box that scrolls sideways scrolls up and down too as far as
//    CSS is concerned, so a heading's `top` holds it to that box, not to the page. From
//    2026-11-18 the box of a long table was held to 80% of the screen so it scrolled, and the
//    headings stuck to its top -- a scroll inside the scrolling page, which the owner did not
//    want. Now the box drops its sideways scroll (`fitsPage`) when the table is no wider than it,
//    and the headings stick to the page, under the navigation bar, whose height is written on the
//    document as --navbar-height. A table wider than its box keeps the sideways scroll, and its
//    headings do not stay at the top; its first header column still stays at the left.
(function () {
    if (typeof window.AhaWiki === 'undefined') window.AhaWiki = {};

    // The boxes the sticky tables sit in: #!Table's, and the one the server writes around the
    // engine's other tables (#!Query, [[PageList]], a map's; logics.wikis.TableScrollBox).
    var boxSelector = '.InterpreterRenderMetaWrapper.Table, .wikiTableSimpleScroll';

    function observe(element, then) {
        if (window.ResizeObserver) new ResizeObserver(then).observe(element);
        else window.addEventListener('resize', then);
    }

    var navbarWatched = false;
    function watchNavbar() {
        if (navbarWatched) return;
        navbarWatched = true;
        var navbar = document.querySelector('nav.topNavbar');
        // Only a bar that stays at the top covers what passes under it.
        var write = function () {
            var stays = navbar && /^(sticky|fixed)$/.test(getComputedStyle(navbar).position);
            var height = stays ? navbar.getBoundingClientRect().height : 0;
            document.documentElement.style.setProperty('--navbar-height', height + 'px');
        };
        write();
        if (navbar) observe(navbar, write);
    }

    function placeRows(table) {
        var thead = table.tHead;
        if (!thead || thead.rows.length < 2) return;
        var place = function () {
            var top = 0;
            Array.prototype.forEach.call(thead.rows, function (tr) {
                tr.style.setProperty('--sticky-top', top + 'px');
                top += tr.getBoundingClientRect().height;
            });
        };
        place();
        observe(thead, place);
    }

    function fitBox(table) {
        var box = table.closest(boxSelector);
        if (!box) return;
        // scrollWidth counts what runs past the box whether it scrolls or not, so measuring
        // after the class has gone on gives the same answer and the two cannot chase each other.
        var fit = function () {
            // Out of sight, as a map's table is behind the map, it has no size and stays as it was:
            // it was said to fit, and shown so until the browser had told its new size.
            if (box.clientWidth) box.classList.toggle('fitsPage', box.scrollWidth <= box.clientWidth);
        };
        fit();
        observe(box, fit);
        observe(table, fit);
    }

    window.AhaWiki.StickyHeadings = {
        place: function (table) {
            watchNavbar();
            placeRows(table);
            fitBox(table);
        },
    };
})();
