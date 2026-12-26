// The drop-down lists in a table's filter row: what tablesorter's filter widget draws for a column
// whose header has the class `filter-select` -- a #!Map table's Tag and Category, and any column a
// map's header row names so, since its words become the header's classes.
//
// The widget writes each choice as HTML made of the cells' text, escaping only `"` (2.31.3,
// buildSelect), and puts it in with jQuery's .html(), which runs a script it is handed. So a cell
// that read `<script>...</script>` -- text on the page, escaped by the server -- became a script
// that ran for whoever opened the page. Until 2026-12-01.
//
// Here every choice is handed to the widget escaped (AhaWiki.DomUtil.escapeHtml). The option then shows the cell's text, and
// its value, which the browser decodes out of the attribute, is the cell's text again -- what the
// filter compares the cells with.
//
// It is set on the filter widget's own defaults, before any table is set up, so the pages' tables
// (AhaWiki.PageView.js) and a map's (AhaWiki.Map.js) both take it. Not on
// $.tablesorter.defaults.widgetOptions: setting up a table copies each widget's own defaults over
// that, and every table after the first went back to `null` -- table-data-bars' harness found it.
//
// A column whose table gives it choices of its own (filter_functions: a map's `>=9` ratings and
// `<=100` distances, a #!Query map's values one by one) keeps them. The widget asks this source
// for every drop-down once it is set, and takes its answer over those choices: from 2026-12-01 to
// 2026-12-22 a map's rating filter listed the ratings, its distance filter nothing, and a cell of
// two values was one choice.
(function () {
    $.tablesorter.getWidgetById('filter').options.filter_selectSource = function (table, column, onlyAvail) {
        var own = $.tablesorter.getColumnData(table, table.config.widgetOptions.filter_functions, column);
        var options = own && typeof own === 'object' ? Object.keys(own) : $.tablesorter.filter.getOptions(table, column, onlyAvail);
        return $.map(options, function (option) {
            return window.AhaWiki.DomUtil.escapeHtml(option);
        });
    };

    window.AhaWiki = window.AhaWiki || {};
    window.AhaWiki.Tablesorter = {
        // Sets sortable tables up with the filter row. The server draws a row in its place
        // (logics.wikis.TablesorterMarkup), which goes here, in the same task as the widget adds
        // its own -- it does so inside the .tablesorter() call -- so nothing is drawn between and
        // nothing under the table moves. Until 2026-12-21 the row came in after the page had been
        // drawn, and moved what was under the table down by its height. `options` are a table's
        // own, over the filter widget: a map's table (AhaWiki.Map.js) has filters of its own.
        setUp: function ($tables, options) {
            $tables.children('thead').children('tr.filterRowPlaceholder').remove();
            return $tables.tablesorter($.extend(true, { widgets: ['filter'] }, options));
        },
        // A #!Query table comes sorted by the server, which says by which column in
        // data-sorted-column and data-sorted-order (InterpreterQuery.renderTable). tablesorter
        // knows only the sorts it did itself, so it is told this one without sorting again: the
        // column is marked, and its first click turns the order round. Call it once the table is
        // set up. Until 2026-12-20 no column of a query's table was marked.
        //
        // Told by updateHeaderSortCount, which is how tablesorter tells itself, and not by setting
        // its sortList: a click takes the order after the one it counts for the column, and only
        // that sets the count. Until 2026-12-26 the list alone was set, so a column that came sorted
        // upwards -- a table without a `sort` line comes so by name -- was sorted upwards once more
        // by its first click, and nothing was seen to happen.
        markServerSort: function (table) {
            var config = table.config;
            if (!config || !table.hasAttribute('data-sorted-column')) return;
            $.tablesorter.updateHeaderSortCount(config, [[+table.getAttribute('data-sorted-column'), +table.getAttribute('data-sorted-order')]]);
            $.tablesorter.setHeadersCss(config);
        }
    };
})();
