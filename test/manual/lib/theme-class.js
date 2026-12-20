// The script app/views/_themeClass.scala.html writes inline into the <head> of every page, read
// from the template itself: it is what decides which theme a page shows, and what the theme
// toggles call (window.AhaWikiTheme).
//
// Shared by the admin-vendor harness, which runs it where the admin skeleton would, and by
// test/theme.class.test.mjs, which runs it against a made-up window. In a browser it loads the
// template and runs the script when this file is loaded; elsewhere it only gives scriptOf.
(function (global) {
    'use strict';

    // The template's one <script> element, without Twirl's comments.
    function scriptOf(template) {
        var body = template.replace(/@\*[\s\S]*?\*@/g, '').match(/<script>([\s\S]*?)<\/script>/);
        if (!body) throw new Error('_themeClass.scala.html no longer writes a <script> element');
        return body[1];
    }

    global.AhaWikiThemeClass = { scriptOf: scriptOf };

    if (global.document && global.XMLHttpRequest) {
        // Synchronous, so that it runs where the page's inline copy would: before the stylesheets
        // after it are applied, and before the scripts that read window.AhaWikiTheme.
        var request = new global.XMLHttpRequest();
        request.open('GET', '/app/views/_themeClass.scala.html', false);
        request.send();
        if (request.status !== 200) throw new Error('_themeClass.scala.html: HTTP ' + request.status);
        (0, eval)(scriptOf(request.responseText));
    }
})(this);
