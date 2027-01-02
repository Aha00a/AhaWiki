// A sorted table's headings that stay in view while the page scrolls past a long table: the rules
// are .stickyHeaderRows() and .stickyHeaderColumn() in _mixins.less, and this writes the three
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
//
// 3. Whether that first header column leaves the rest of the table room: one wider than half the
//    box is marked on the table (`wideHeaderColumn`) and goes with it. Until 2027-01-02 a column
//    of sentences stayed over most of a phone's width, and the cells under it could not be read
//    or pressed.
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

    // How wide the first header column is: the first body row's first cell, when it is a heading.
    // The first row that is drawn -- a row the filter has taken out has no width. A heading across
    // the whole row, as a #!Query's group has, is not a column.
    function headerColumnWidth(table) {
        var rows = table.tBodies[0] ? table.tBodies[0].rows : [];
        for (var i = 0; i < rows.length; i++) {
            var cell = rows[i].cells[0];
            if (!cell || cell.tagName !== 'TH' || cell.colSpan > 1) return 0;
            var width = cell.getBoundingClientRect().width;
            if (width) return width;
        }
        return 0;
    }

    function fitBox(table) {
        var box = table.closest(boxSelector);
        if (!box) return;
        // scrollWidth counts what runs past the box whether it scrolls or not, so measuring
        // after the class has gone on gives the same answer and the two cannot chase each other.
        var fit = function () {
            // Out of sight, as a map's table is behind the map, it has no size and stays as it was:
            // it was said to fit, and shown so until the browser had told its new size.
            if (!box.clientWidth) return;
            box.classList.toggle('fitsPage', box.scrollWidth <= box.clientWidth);
            // A cell is as wide whether it stays or goes, so this cannot chase itself either.
            table.classList.toggle('wideHeaderColumn', headerColumnWidth(table) > box.clientWidth / 2);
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
