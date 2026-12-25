(() => {
    if(typeof window.AhaWiki === "undefined") {
        window.AhaWiki = {};
    }

    // A page's name as it stands in the page's address, after /w/. A page has one address, and every
    // script that writes one calls this; the server writes the same with
    // logics.wikis.PageNameUrl.encode, which has why the spelling is what it is. It is
    // encodeURIComponent's with the colon and the comma as written: /w/schema:Movie. One list,
    // test/page-name-url.fixture.json, holds this and the server's to the same addresses, and
    // test/page-name-url.test.mjs fails when a script puts encodeURIComponent after /w/ by itself.
    // A request to the API -- /api/links/..., /api/pagePreview/... -- is not a page's address, and
    // goes on escaping its name with encodeURIComponent: the server reads either.
    // Its callers look it up when they run, so the order the scripts stand in does not matter. An
    // inline script runs before any of these, and uses it only from inside $(...).
    window.AhaWiki.PageNameUrl = {
        encode: name => encodeURIComponent(name).replace(/%3A/g, ':').replace(/%2C/g, ','),
    };
})();
