// https://stackoverflow.com/a/28132596/3751968
location.params = function(params) {
    var obj = {}, i, parts, len, key, value;

    if (typeof params === 'string') {
        value = location.search.match(new RegExp('[?&]' + params + '=?([^&]*)[&#$]?'));
        return value ? value[1] : undefined;
    }

    var _params = location.search.substr(1).split('&');

    for (i = 0, len = _params.length; i < len; i++) {
        parts = _params[i].split('=');
        if (! parts[0]) {continue;}
        obj[parts[0]] = parts.splice(1).join('=') || true;
    }

    if (typeof params !== 'object') {return obj;}

    for (key in params) {
        value = params[key];
        if (typeof value === 'undefined') {
            delete obj[key];
        } else {
            obj[key] = value;
        }
    }

    parts = [];
    for (key in obj) {
        parts.push(key + (obj[key] === true ? '' : '=' + obj[key]));
    }

    location.search = parts.join('&');
};

document.addEventListener('DOMContentLoaded', function () {
    var hasMixed = document.querySelector('.paperContent .page.landscape, .paperContent .page.portrait');
    var isLandscapeDoc = document.querySelector('.paperContent.landscape');
    if (hasMixed) {
        var style = document.createElement('style');
        if (isLandscapeDoc) {
            // 기본=가로, 세로 페이지만 named page 할당 → 가로 페이지는 default @page 사용
            style.textContent = [
                '@page { size: A4 landscape; }',
                '@page portrait-page { size: A4 portrait; }',
                '.paperContent.landscape .page.portrait { page: portrait-page; }',
            ].join('\n');
        } else {
            // 기본=세로, 가로 페이지만 named page 할당 → 세로 페이지는 default @page 사용
            style.textContent = [
                '@page { size: A4 portrait; }',
                '@page landscape-page { size: A4 landscape; }',
                '.paperContent .page.landscape { page: landscape-page; }',
            ].join('\n');
        }
        document.head.appendChild(style);
    } else if (isLandscapeDoc) {
        var landscapeStyle = document.createElement('style');
        landscapeStyle.textContent = '@page { size: A4 landscape; }';
        document.head.appendChild(landscapeStyle);
    }
});

// The box a wide table scrolls sideways in, for a table the server wrote without one: a page that is
// a #!Table itself, with no block around it, and a table in someone's own #!Html. The engine's other
// tables have it from the server (logics.wikis.TableScrollBox) since 2026-12-27: put in here, after
// the page had been drawn, it moved a table drawn under the contents up beside them.
document.addEventListener('DOMContentLoaded', function () {
    var wrappedTableAncestorSelector = [
        '.wikiTableSimpleScroll',
        '.macro-recent-changes-table-wrap',
        '.MacroThemesTableWrapper',
        '.InterpreterRenderMetaWrapper.Table'
    ].join(',');

    document.querySelectorAll('table.wikiTableSimple').forEach(function (table) {
        if (table.classList.contains('MacroCalendar') || table.closest(wrappedTableAncestorSelector) || !table.parentElement) {
            return;
        }

        var wrapper = document.createElement('div');
        wrapper.className = 'wikiTableSimpleScroll';
        table.parentElement.insertBefore(wrapper, table);
        wrapper.appendChild(table);
    });
});

// The words on the buttons below, in the reader's language: _base.scala.html writes the `js.`
// keys of logics.FrameText as window.AhaWikiFrameText. A key it lacks shows as itself, and
// test/ahawiki.screen-text.test.mjs fails on it first.
function frameText(key) {
    var texts = window.AhaWikiFrameText;
    return texts && texts[key] != null ? texts[key] : key;
}

document.addEventListener('DOMContentLoaded', function () {
    var wrappers = document.querySelectorAll('.InterpreterRenderMetaWrapper');
    // What places each block's buttons. All of them are placed again together, in the next frame,
    // when any block changes its size or what it holds: the element a block's buttons go by can be
    // moved by another block. A #!Schema box floats, so its own block has no height and does not
    // change when the box above it grows, and until 2026-12-27 the Edit button of a film's Rating
    // box stayed where the box had been before the poster above it came, some 350px higher, until
    // the page was scrolled.
    var placements = [];
    var placementsAreDue = false;
    var placeButtons = function () {
        if (placementsAreDue) {
            return;
        }
        placementsAreDue = true;
        window.requestAnimationFrame(function () {
            placementsAreDue = false;
            placements.forEach(function (place) {
                place();
            });
        });
    };
    var resizeObserver = window.ResizeObserver ? new ResizeObserver(placeButtons) : null;
    var mutationObserver = window.MutationObserver ? new MutationObserver(placeButtons) : null;
    // Everything floating in the page body: the table of contents, a #!Schema box, a date box.
    // Read from the computed style rather than from a list of selectors, which wiki.less already
    // holds and a second copy here would drift from -- the first version listed only the TOC and
    // laid a code block's button over the Schema box on aha00a.com's Scala (2026-11-16). Found on
    // first use, after the stylesheet has applied.
    var floatingBoxes = null;
    var getFloatingBoxes = function () {
        if (!floatingBoxes) {
            floatingBoxes = Array.prototype.filter.call(document.querySelectorAll('.wikiContent div'), function (element) {
                return window.getComputedStyle(element).float !== 'none';
            });
        }
        return floatingBoxes;
    };

    wrappers.forEach(function (wrapper) {
        var content = wrapper.querySelector('.InterpreterRenderContent');
        if (!content) {
            return;
        }
        // Drawn as an example, not part of the page (the editor's formatting help): its
        // line numbers name lines of a snippet, so an edit button or a fold on it would act on
        // the wrong lines of this page.
        if (wrapper.closest('[data-render-inert]')) {
            return;
        }

        // A block's wrapper is as wide as the page, and from 2026-11 until 2026-12-19 this set
        // `pointer-events: none` on it and on its content and gave them back to the elements
        // inside, so that its empty part would not take the clicks meant for what floats beside it
        // (the contents, a #!Schema box). It is gone: the boxes that float are drawn over the
        // blocks (wiki.less, `.wikiContent`), whatever lies under them. And it went wrong three
        // ways in its last month -- a scrolling wrapper had to be left out, since Safari does not
        // scroll one with pointer-events: none by touch; only the first element was given them
        // back, so no link in a block's second paragraph could be pressed; and only the elements
        // there at load, so nothing in an embedded post the post's script redrew. Wiki page
        // Dev Page, «블록과 떠 있는 상자 — 누가 클릭을 받나».

        // What the block draws first, as it is now: its buttons go by that element's top right
        // corner. Asked each time they are placed, because what was first when the page loaded
        // may be neither drawn nor there. A `#!Slide keynote` block begins with the <link> to its
        // font, which is drawn nowhere. The script of an embedded post takes the post's
        // <blockquote> out and puts a <div> in its place. Either measures as an empty box at the
        // window's corner, and until 2026-12-19 the Edit button of both was put at the top left of
        // the window, under the bar (scripts/click-sweep.mjs found them the first time it ran). So
        // the buttons are placed again whenever the block's elements change (the observer below).
        var firstDrawn = function () {
            for (var i = 0; i < content.children.length; i++) {
                if (content.children[i].getClientRects().length) {
                    return content.children[i];
                }
            }
            return content;
        };

        var href = wrapper.getAttribute('data-edit-link');
        var title = wrapper.getAttribute('data-edit-title');
        // The heading a section's Edit button goes into, when the block is a heading: the button
        // follows its title on a phone instead of lying over the title's end (wiki.less). Only
        // a heading that is the block itself -- a #!Schema box's class title is a heading inside
        // a block, and the button belongs to the box. The stylesheet asks the same (wiki.less,
        // @toGetEdit), to keep the button's room in the heading until the button is there.
        var ownHeading = content.querySelector(':scope > h1, :scope > h2, :scope > h3, :scope > h4, :scope > h5, :scope > h6');
        // The block's own code: in it, but not in a block of its own inside it, which has its own
        // Copy button. A block whose HTML leaves a <table> open has the blocks after it put inside
        // it by the browser, and until 2026-12-19 gave their code a second Copy button, which lay
        // on that code's Edit (aha00a.com's AhaTracTable).
        var interpreterCodeBlock = Array.prototype.filter.call(content.querySelectorAll('.Interpreter.Text, .Interpreter.Vim'), function (code) {
            return code.closest('.InterpreterRenderMetaWrapper') === wrapper;
        })[0] || null;
        // Inside a slide deck these absolutely-positioned top-right overlays (Edit, Copy) sit on
        // top of the slide content -- and cover it entirely in the small overview thumbnails -- so
        // a presentation skips them. The page is still edited from the normal view. A heading's
        // fold button is left out of a deck too (AhaWiki.Fold.js).
        var insideSlideDeck = wrapper.closest && wrapper.closest('.slideDeck');
        var editLink = null;
        var copyButton = null;
        if (href && !insideSlideDeck) {
            editLink = wrapper.querySelector('.InterpreterRenderEditLink');
            if (!editLink) {
                editLink = document.createElement('a');
                editLink.className = 'InterpreterRenderEditLink';
                editLink.rel = 'nofollow';
                // How it looks is the stylesheet's (wiki.less, with the Copy and fold buttons):
                // until 2026-11-23 each of the three set the same dozen styles here, and a phone
                // could not have them otherwise. Here only the left and top it is moved to below.
                // The word is in a span of its own, which a phone hides; aria-label names the
                // button there too.
                editLink.innerHTML = '<i class="fas fa-edit"></i><span class="InterpreterRenderEditLinkText">&nbsp;</span>';
                editLink.lastChild.appendChild(document.createTextNode(frameText('js.edit')));
                editLink.setAttribute('aria-label', frameText('js.edit'));
                (ownHeading || wrapper).appendChild(editLink);
            }

            editLink.href = href;
            if (title) {
                editLink.title = title;
            }
        }

        if (interpreterCodeBlock && !insideSlideDeck) {
            copyButton = wrapper.querySelector('.InterpreterRenderCopyButton');
            if (!copyButton) {
                copyButton = document.createElement('button');
                copyButton.type = 'button';
                copyButton.className = 'InterpreterRenderCopyButton';
                // The word in a span a phone hides, as on the Edit button.
                copyButton.innerHTML = '<i class="fas fa-copy"></i><span class="InterpreterRenderCopyButtonText">&nbsp;</span>';
                copyButton.lastChild.appendChild(document.createTextNode(frameText('js.copy')));
                copyButton.setAttribute('aria-label', frameText('js.copy'));
                // Its look is the stylesheet's, as the Edit button's above is.
                copyButton.addEventListener('click', function () {
                    var text = interpreterCodeBlock.innerText || '';
                    if (navigator.clipboard && navigator.clipboard.writeText) {
                        navigator.clipboard.writeText(text);
                    } else {
                        var fallback = document.createElement('textarea');
                        fallback.value = text;
                        fallback.style.position = 'fixed';
                        fallback.style.opacity = '0';
                        document.body.appendChild(fallback);
                        fallback.focus();
                        fallback.select();
                        document.execCommand('copy');
                        document.body.removeChild(fallback);
                    }
                });
                wrapper.appendChild(copyButton);
            }
        }

        // The last heading of a table's first line, when it is what the block has in its top right
        // corner: the table is what the block draws first, or is in it, and ends where it ends.
        var lastHeadingAt = function (blockRect) {
            var headings = content.querySelectorAll('table > thead > tr:first-child > th:last-child');
            for (var i = 0; i < headings.length; i++) {
                var r = headings[i].getBoundingClientRect();
                if (r.width > 0 && Math.abs(r.right - blockRect.right) <= 2 && r.top - blockRect.top >= -1 && r.top - blockRect.top <= 8) {
                    return headings[i];
                }
            }
            return null;
        };

        // The observer is told of the element the buttons go by when that element changes. The one
        // before it stays observed: it may be another block's wrapper, when one is inside the other.
        var observedAnchor = null;
        var positionEditLink = function () {
            if (!editLink) {
                return;
            }
            var contentAnchorTarget = firstDrawn();
            if (resizeObserver && contentAnchorTarget !== observedAnchor) {
                resizeObserver.observe(contentAnchorTarget);
                observedAnchor = contentAnchorTarget;
            }
            var targetRect = contentAnchorTarget.getBoundingClientRect();
            // A block that draws nothing has no button to show. A page brought over from Trac
            // writes a «Wiki Text | Result» table's HTML across #!html blocks, and the block that
            // only closes one cell and opens the next is left holding nothing: until 2026-12-19
            // its Edit button lay on the next block's (aha00a.com's AhaTracTable). Its lines are
            // still edited with the section's or the page's.
            editLink.style.display = contentAnchorTarget === content && targetRect.height < 1 ? 'none' : '';
            // Whole, while its place is worked out: it is its icon alone only in a table's heading (below).
            editLink.classList.remove('inTableHeading');
            var wrapperRect = wrapper.getBoundingClientRect();
            var top = targetRect.top - wrapperRect.top + 4;
            var rightOffset = 8;
            var left = targetRect.right - wrapperRect.left - editLink.offsetWidth - rightOffset;
            // Inside the top right corner of what it edits, the button covers whatever is there:
            // a table's last header cell, a short formula (2026-11-15, 예시 연구 노트). Beside the
            // block it covers nothing, so it goes there when the wrapper has the room. A heading
            // and a block as wide as the page -- code, a quote -- have none and keep the corner.
            var besideBlock = targetRect.right - wrapperRect.left + 6;
            // h1 counts as a heading here though not for folding: the page title is one, and
            // beside it is the created/modified line, which the button lay across on 예시 모음.
            // The wrapper is a block box, so it runs on under a floating box -- the table of
            // contents, a #!Schema box -- while what it holds stops short of it; "room in the
            // wrapper" can be room under the float. A block in a list beside the TOC had its button
            // laid over the TOC, and a code block beside a Schema box over that (2026-11-16).
            var besideTop = targetRect.top + 4;
            var besideLeft = targetRect.right + 6;
            var besideOverFloat = getFloatingBoxes().some(function (box) {
                if (box.contains(wrapper)) {
                    return false;
                }
                var r = box.getBoundingClientRect();
                return r.width > 0 && r.left < besideLeft + editLink.offsetWidth && r.right > besideLeft &&
                    r.top < besideTop + editLink.offsetHeight && r.bottom > besideTop;
            });
            if (!content.querySelector('h1, h2, h3, h4, h5, h6') && besideBlock + editLink.offsetWidth <= wrapper.clientWidth && !besideOverFloat) {
                left = besideBlock;
            } else {
                // No room beside it, and what is in that corner is a table's last heading: a table as
                // wide as the page, or wider and scrolled to its end. The whole button lay on the
                // heading's name -- «나무위키», the twelfth product of ahawiki.net's comparison of
                // wiki software, in a window of 1,400px (2027-01-02). A heading of a sorted table
                // keeps 30px at its right for the sort arrows (_wiki_table.less), so the button goes
                // there as its icon alone (wiki.less), in the middle of that room, and is on no word.
                // It is on that column's arrows, which show through it until it is pointed at.
                // Nothing else was to be had without moving the page: room kept for it in the
                // heading widens every table, and one that just fitted the page scrolls; over the
                // table there is 11px, and the block is the box the table scrolls in, which cuts
                // what stands out of it.
                var heading = lastHeadingAt(targetRect);
                if (heading) {
                    editLink.classList.add('inTableHeading');
                    var headingRect = heading.getBoundingClientRect();
                    var room = parseFloat(window.getComputedStyle(heading).paddingRight) || 0;
                    var inset = Math.max(2, (room - editLink.offsetWidth) / 2);
                    left = headingRect.right - wrapperRect.left - editLink.offsetWidth - inset;
                    top = headingRect.top - wrapperRect.top + (headingRect.height - editLink.offsetHeight) / 2;
                }
            }
            editLink.style.top = top + 'px';
            editLink.style.left = (left < 0 ? 0 : left) + 'px';
            editLink.style.right = 'auto';
            if (copyButton && interpreterCodeBlock !== contentAnchorTarget) {
                // A code block inside the block rather than the block itself -- the «Raw» cell of
                // a help page's Raw | Preview table: the button goes on the code it copies. Beside
                // Edit, at the table's corner, it lay over the «Preview» header on a phone
                // (2026-11-23).
                var codeRect = interpreterCodeBlock.getBoundingClientRect();
                copyButton.style.top = (codeRect.top - wrapperRect.top + 4) + 'px';
                copyButton.style.left = (codeRect.right - wrapperRect.left - copyButton.offsetWidth - 4) + 'px';
                copyButton.style.right = 'auto';
            } else if (copyButton) {
                rightOffset += editLink.offsetWidth + 4;
                copyButton.style.top = top + 'px';
                copyButton.style.left = (targetRect.right - wrapperRect.left - copyButton.offsetWidth - rightOffset) + 'px';
                copyButton.style.right = 'auto';
            }
        };

        placements.push(positionEditLink);
        if (resizeObserver) {
            resizeObserver.observe(wrapper);
        }
        if (mutationObserver) {
            // The block's own elements, when a script adds, removes or replaces one.
            mutationObserver.observe(content, { childList: true });
        }
    });

    window.addEventListener('resize', placeButtons);
    window.addEventListener('scroll', placeButtons, { passive: true });
    if (mutationObserver) {
        document.querySelectorAll('.wikiContent .toc').forEach(function (toc) {
            mutationObserver.observe(toc, { attributes: true, attributeFilter: ['class', 'style'] });
        });
    }
    setTimeout(placeButtons, 100);

    var getHashTarget = function () {
        var rawHash = (window.location.hash || '').replace(/^#/, '');
        var decodedHash;
        if (!rawHash) {
            return null;
        }

        var target = document.getElementById(rawHash);
        if (target) {
            return target;
        }

        try {
            decodedHash = decodeURIComponent(rawHash);
        } catch (e) {
            decodedHash = rawHash;
        }

        if (decodedHash && decodedHash !== rawHash) {
            target = document.getElementById(decodedHash);
        }

        return target || null;
    };

    // Every heading that folds, `==>` written folded: AhaWiki.Fold.js, which the editor's preview
    // is set up with too.
    var folds = window.AhaWiki.Fold.init(document, { onToggle: placeButtons });

    // A section the address names is opened, with those around it, however it was written.
    var expandFoldedHashTarget = function () {
        var target = getHashTarget();
        if (!target || !folds.reveal(target)) {
            return;
        }
        if (window.requestAnimationFrame) {
            window.requestAnimationFrame(function () {
                target.scrollIntoView();
            });
        } else {
            target.scrollIntoView();
        }
    };

    expandFoldedHashTarget();
    window.addEventListener('hashchange', expandFoldedHashTarget);
});
