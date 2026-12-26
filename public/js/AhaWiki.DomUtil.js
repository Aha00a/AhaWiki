(() => {
    if(typeof window.AhaWiki === "undefined") {
        window.AhaWiki = {};
    }

    window.AhaWiki.DomUtil = {
        // Text as it may stand in markup: between tags, in a quoted attribute, in SVG. Every script
        // that writes markup out of text uses this one. Until 2026-12-01 four had their own, and they
        // escaped different characters -- the editor's grid left quotes alone until 2026-11-21, and a
        // cell lost what followed its first quote (wiki page Dev Editor). Its callers look it up when
        // they run, so a script loaded before this one (AhaWiki.Tablesorter.js) can use it too.
        escapeHtml: value => String(value == null ? '' : value)
            .replace(/&/g, '&amp;')
            .replace(/</g, '&lt;')
            .replace(/>/g, '&gt;')
            .replace(/"/g, '&quot;')
            .replace(/'/g, '&#39;'),
        // The pages of a #!Paper in `root` whose text comes down to their footer or past it: each says so
        // in red on the screen (.pageOverflow in _paper.less). Asked once the fonts are there, since what
        // fits is theirs to say. The page asks it (AhaWiki.PageView.js), and so does the editor's preview.
        markOverflowingPages: root => {
            const mark = () => root.querySelectorAll('.paperContent .page').forEach(page => {
                const content = page.querySelector('.pageContent > div'), footer = page.querySelector('.pageFooter');
                if (!content || !footer) return;
                const bottom = content.getBoundingClientRect().bottom + parseFloat(getComputedStyle(content).marginBottom);
                if (bottom > footer.getBoundingClientRect().top) page.classList.add('pageOverflow');
            });
            if (document.fonts && document.fonts.ready) document.fonts.ready.then(mark);
            else mark();
        },
        input: {
            resizeInputToContent: input => {
                const mirror = document.createElement('span');
                document.body.appendChild(mirror);

                const style = getComputedStyle(input);
                mirror.style.position = 'absolute';
                mirror.style.visibility = 'hidden';
                mirror.style.whiteSpace = 'pre';
                mirror.style.fontSize = style.fontSize;
                mirror.style.fontFamily = style.fontFamily;
                mirror.style.fontWeight = style.fontWeight;
                mirror.style.letterSpacing = style.letterSpacing;
                mirror.style.padding = style.padding;
                mirror.style.border = style.border;

                mirror.textContent = input.value || input.placeholder || " ";

                let width = mirror.offsetWidth;

                if (style.boxSizing === 'border-box') {
                    width += parseFloat(style.paddingLeft) + parseFloat(style.paddingRight)
                        + parseFloat(style.borderLeftWidth) + parseFloat(style.borderRightWidth);
                }

                input.style.width = (width + 1) + 'px';

                document.body.removeChild(mirror);
            },
        },
    };

    document.addEventListener('DOMContentLoaded', function () {
        document.querySelectorAll('input.resizeInputToContent').forEach(input => {
            window.AhaWiki.DomUtil.input.resizeInputToContent(input);
        });
        document.querySelectorAll('input.auto.resizeInputToContent').forEach(input => {
            input.addEventListener('input', function () {
                window.AhaWiki.DomUtil.input.resizeInputToContent(input);
            });
        });
    });
})();
