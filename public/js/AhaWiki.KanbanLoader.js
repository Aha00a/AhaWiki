// Fetches AhaWiki.Kanban.js for a page that has a #!Kanban. It is 238 KB and few pages have a
// board, and until 2026-11-08 every page carried it, a scraper's requests included. Sortable, which
// only a board uses, followed on 2026-12-18. The addresses come from this script's data-library and
// data-sortable attributes, because only the template can give them their digests.
//
// Until the board script arrives, AhaWiki.Kanban is this loader, so the editor's preview can call
// initAll the same way either way. The board script replaces it with the real one and draws the
// boards already on the page itself.
(() => {
    if(typeof window.AhaWiki === "undefined") {
        window.AhaWiki = {};
    }

    const { library: libraryUrl, sortable: sortableUrl } = document.currentScript.dataset;
    const selector = ".InterpreterKanban";

    const loader = {
        initAll: container => {
            const scope = container || document;
            if (!scope.querySelector(selector)) return Promise.resolve();
            // The board script draws the boards as soon as it runs, so Sortable is there before it.
            return window.AhaWiki.loadScript(sortableUrl).then(() => window.AhaWiki.loadScript(libraryUrl)).then(() => {
                if (window.AhaWiki.Kanban !== loader) window.AhaWiki.Kanban.initAll(scope);
            });
        },
    };
    window.AhaWiki.Kanban = loader;

    // While boards are to come the stylesheet shows a board's place and not its source text
    // (kanban.less, boardsToCome). From here on each board hides its own; and when the board script
    // does not come, the text is all there is to read. If this file does not come either, the page
    // takes the word away itself once it has loaded (_base.scala.html).
    const settled = () => document.documentElement.classList.remove("boardsToCome");
    document.addEventListener("DOMContentLoaded", () => loader.initAll(document).then(settled, settled));
})();
