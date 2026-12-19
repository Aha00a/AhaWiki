// What Twirl writes for app/views/Wiki/_graphD3CanvasLayout.scala.html -- a graph's canvas and
// the buttons and panels around it -- read from the template itself, so that a harness draws what
// a page does and follows the template when it changes.
//
// Shared by graph-hud, which measures the buttons, and graph-block, which runs a #!Graph's
// script over them. It was graph-hud's own until 2026-12-19, when graph-block needed the same.
(function () {
    'use strict';

    // The layout's parameters, from its signature: @(name: Type, ...).
    function parametersOf(layout) {
        var signature = layout.match(/^@\(([^)]*)\)/);
        if (!signature) throw new Error('the layout no longer starts with its parameters, @(…)');
        return Array.from(signature[1].matchAll(/(\w+)\s*:/g), function (m) { return m[1]; });
    }

    // What a template that calls the layout passes for its parameters -- `name = "text"` or
    // `name = true` -- and the class of the wrapper it puts the layout in. The id is the caller's own.
    function callerOf(layout, text) {
        var call = text.slice(text.indexOf('_graphD3CanvasLayout('));
        var passed = {};
        parametersOf(layout).forEach(function (name) {
            var m = call.match(new RegExp('\\b' + name + '\\s*=\\s*(?:"([^"]*)"|(true|false)\\b)'));
            if (m) passed[name] = m[1] !== undefined ? m[1] : m[2] === 'true';
        });
        var wrapper = text.match(/<div class="(aspectRatioWrapper[^"@]*)@id">/);
        if (!wrapper) throw new Error('a template that calls the layout no longer writes <div class="aspectRatioWrapper … @id">');
        return { passed: passed, wrapperClass: wrapper[1] };
    }

    // The layout with `passed` filled in: the signature and the @* comments *@ dropped, an
    // @if(flag){…} kept or dropped, @name and @(name) filled in. That is all the template uses.
    // When it uses more, an @ is left over, which the harnesses look for.
    function expand(layout, passed) {
        return layout
            .replace(/^@\([^)]*\)/, '')
            .replace(/@\*[\s\S]*?\*@/g, '')
            .replace(/@if\((\w+)\)\s*\{([^{}]*)\}/g, function (all, flag, body) { return flag in passed ? (passed[flag] ? body : '') : all; })
            .replace(/@\((\w+)\)|@(\w+)/g, function (all, a, b) { return (a || b) in passed ? passed[a || b] : all; });
    }

    window.graphLayout = { parametersOf: parametersOf, callerOf: callerOf, expand: expand };
})();
