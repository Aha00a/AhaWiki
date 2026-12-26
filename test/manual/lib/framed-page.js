// A wiki page in a frame, for a harness that needs one in a window of another width than its own: a
// frame is a window to the stylesheet and to the scripts. Shared by phone-layout, page-picture and
// rating-edit.
//
// `body` is what is in the page and `scripts` what is in its head after the stylesheets a wiki page
// links and jQuery. `file` says where a file of the repository is taken from, for a harness that can
// be given another copy of some (page-picture's ?from=).
(function () {
    'use strict';

    const inRepository = (path) => '../../../' + path;

    /** The tag of a script under public/, `data` its attributes. */
    window.scriptTag = (src, data = {}, file = inRepository) => '<script src="' + file('public/' + src) + '"'
        + Object.entries(data).map(([name, value]) => ' ' + name + '="' + value + '"').join('') + '></' + 'script>';

    window.framedPage = function (width, body, scripts, { theme = 'light', file = inRepository } = {}) {
        const frame = document.body.appendChild(document.createElement('iframe'));
        frame.width = width; frame.height = 700;
        const doc = frame.contentDocument;
        doc.open();
        doc.write('<!DOCTYPE html><html lang="ko" class="theme-ahawiki-' + theme + '"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1">'
            + ['public/vendor/font-awesome/css/all.min.css', 'public/vendor/fonts/fonts.css', 'app/assets/less.css', 'app/assets/wiki.css', 'app/assets/interpreter.css'].map((css) => '<link rel="stylesheet" href="' + file(css) + '">').join('')
            + window.scriptTag('vendor/jquery/jquery.min.js', {}, file) + scripts + '</head><body class="AhaWiki no-mathjax">' + body + '</body></html>');
        doc.close();
        return { frame, doc, win: frame.contentWindow };
    };
})();
