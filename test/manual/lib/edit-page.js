// The real editor, for a harness that drives it without a server: Wiki/edit.page.js and the scripts
// it runs on, straight off disk. Load this file where the scripts should go; it writes them into the
// page there, so they run in this order before whatever comes after it, as the edit screen's do.
// Serve the repository root (npm run harnesses does).
//
// editor-keys, editor-grid and heading-fold each had this list until 2026-12-20, when heading-fold
// was the third; one list keeps the three on the same editor. What each harness lays out for the
// scripts to find, and the AhaWikiEditConfig they read, is the harness's own.
[
    '/public/vendor/jquery/jquery.min.js',
    '/public/vendor/jquery-validation/jquery.validate.min.js',
    '/public/vendor/jquery-form/jquery.form.min.js',
    '/public/vendor/codemirror/codemirror.min.js',
    '/public/js/jquery.hotkeys.js',
    '/public/js/jquery.paste_image_reader.js',
    '/public/js/AhaWiki.Editor.js',
    '/public/js/AhaWiki.CodeMirror.AhaMark.js',
    '/public/js/AhaWiki.WikipediaToSchema.js',
    '/public/js/Wiki/edit.tableOptions.js',
    '/public/js/Wiki/edit.draft.js',
    '/public/js/AhaWiki.DomUtil.js',
    '/public/js/AhaWiki.SenderId.js',
    '/public/js/Wiki/edit.page.js'
].forEach(function (src) {
    document.write('<script src="' + src + '"><\/script>');
});
