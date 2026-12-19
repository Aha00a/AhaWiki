// https://stackoverflow.com/a/28132596/3751968
location.params = function(params, preventReload) {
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

    var search = parts.join('&');
    if(!preventReload) {
        location.search = search;
    } else {
        history.replaceState({}, document.title, '?' + search);
    }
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
    var foldControllers = [];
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

        // The wrapper and its content are as wide as the page, and their empty part would take
        // the clicks meant for what floats beside it (the contents, a #!Schema box): so they pass
        // pointer events through, and only the drawn block takes them. Not a wrapper that scrolls
        // -- a wide #!Table's (interpreter.less): Safari does not scroll a box with
        // pointer-events: none by touch, and on a phone the table could not be moved sideways
        // (2026-11-18). A scrolling box sits beside the floats rather than under them, so it has
        // nothing to pass through. That has to stay so when the box stops scrolling because its
        // table fits (`fitsPage`, _mixins.less): for a day it did not, and the box took the clicks
        // of the contents it then lay over.
        if (window.getComputedStyle(wrapper).overflowX === 'visible') {
            wrapper.style.pointerEvents = 'none';
        }

        // Every element of the block takes them back, not the first alone. Until 2026-12-19 it was
        // the first: in a block of several -- the paragraphs of a #!Markdown block, which is what
        // schema.org's description of a term is on that term's page -- no link after the first
        // paragraph could be pressed and none of its words selected. It showed the day the terms a
        // description names became links, and most of them were in a second paragraph.
        // A block that holds words and no element takes them itself.
        var takePointerEvents = function () {
            content.style.pointerEvents = content.children.length ? 'none' : 'auto';
            Array.prototype.forEach.call(content.children, function (child) {
                child.style.pointerEvents = 'auto';
            });
        };
        takePointerEvents();

        // What the block draws first, as it is now: its buttons go by that element's top right
        // corner. Asked each time they are placed, because what was first when the page loaded
        // may be neither drawn nor there. A `#!Slide keynote` block begins with the <link> to its
        // font, which is drawn nowhere. The script of an embedded post takes the post's
        // <blockquote> out and puts a <div> in its place. Either measures as an empty box at the
        // window's corner, and until 2026-12-19 the Edit button of both was put at the top left of
        // the window, under the bar (scripts/click-sweep.mjs found them the first time it ran) --
        // and nothing in the embedded post could be pressed: the element that had been given
        // pointer events was gone, and the one in its place had none. So the block's elements are
        // gone through again whenever they change (the observer below).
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
        var heading = content.querySelector('h2, h3, h4, h5, h6');
        // The heading a section's Edit button goes into, when the block is a heading: the button
        // follows its title on a phone instead of lying over the title's end (wiki.less). Only
        // a heading that is the block itself -- a #!Schema box's class title is a heading inside
        // a block, and the button belongs to the box.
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
        // a presentation skips them. The page is still edited from the normal view. So does the
        // fold toggle below (2026-11-18): it put a faint button before every `==` title on a slide,
        // and folding a slide's only section would leave it empty. For that one it is the heading
        // that must not be in a deck, not only the wrapper: the wrapper of a [[[#!Slide]]] block
        // holds the deck, and its heading lookup reached the deck's first `==` title.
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

        var foldToggle = null;
        if (heading && !wrapper.closest('.paperContent') && !heading.closest('.slideDeck')) {
            foldToggle = wrapper.querySelector('.InterpreterRenderFoldToggle');
            if (!foldToggle) {
                foldToggle = document.createElement('button');
                foldToggle.type = 'button';
                foldToggle.className = 'InterpreterRenderFoldToggle';
                foldToggle.setAttribute('aria-label', frameText('js.fold'));
                // Its look is the stylesheet's, as the Edit button's above is.
                heading.insertBefore(foldToggle, heading.firstChild);
            }

            var schemaContainer = heading.closest('.InterpreterSchema');
            var isSchemaHeading = !!(schemaContainer && heading.classList.contains('schemaClassTitle'));
            var schemaHeadingRoot = null;
            var schemaFoldTargets = [];
            if (isSchemaHeading) {
                schemaHeadingRoot = heading;
                while (schemaHeadingRoot.parentElement && schemaHeadingRoot.parentElement !== schemaContainer) {
                    schemaHeadingRoot = schemaHeadingRoot.parentElement;
                }

                var schemaNode = heading.nextElementSibling;
                while (schemaNode) {
                    schemaFoldTargets.push(schemaNode);
                    schemaNode = schemaNode.nextElementSibling;
                }

                Array.prototype.forEach.call(schemaContainer.children, function (child) {
                    if (child !== schemaHeadingRoot) {
                        schemaFoldTargets.push(child);
                    }
                });
            }
            var section = wrapper.parentElement;
            var headingLevel = parseInt(heading.tagName.replace('H', ''), 10);
            var getSectionHeadingLevel = function (sectionElement) {
                var sectionHeading = sectionElement.querySelector(':scope > .InterpreterRenderMetaWrapper .InterpreterRenderContent h2, :scope > .InterpreterRenderMetaWrapper .InterpreterRenderContent h3, :scope > .InterpreterRenderMetaWrapper .InterpreterRenderContent h4, :scope > .InterpreterRenderMetaWrapper .InterpreterRenderContent h5, :scope > .InterpreterRenderMetaWrapper .InterpreterRenderContent h6');
                if (!sectionHeading) {
                    return null;
                }
                return parseInt(sectionHeading.tagName.replace('H', ''), 10);
            };
            var getChildSections = function () {
                var childSections = [];
                var sibling = section.nextElementSibling;
                while (sibling) {
                    var siblingHeadingLevel = getSectionHeadingLevel(sibling);
                    if (siblingHeadingLevel !== null && siblingHeadingLevel <= headingLevel) {
                        break;
                    }
                    childSections.push(sibling);
                    sibling = sibling.nextElementSibling;
                }
                return childSections;
            };
            var updateFoldState = function (isCollapsed) {
                if (isSchemaHeading) {
                    schemaContainer.classList.toggle('sectionCollapsed', isCollapsed);
                    schemaFoldTargets.forEach(function (target) {
                        target.style.display = isCollapsed ? 'none' : '';
                    });
                } else {
                    section.classList.toggle('sectionCollapsed', isCollapsed);
                    Array.prototype.forEach.call(section.children, function (child) {
                        if (child !== wrapper) {
                            child.style.display = isCollapsed ? 'none' : '';
                        }
                    });
                    var childSections = getChildSections();
                    if (isCollapsed) {
                        childSections.forEach(function (childSection) {
                            childSection.style.display = 'none';
                        });
                    } else if (section.style.display !== 'none') {
                        var blockedLevel = null;
                        childSections.forEach(function (childSection) {
                            var childHeadingLevel = getSectionHeadingLevel(childSection);
                            if (childHeadingLevel !== null && blockedLevel !== null && childHeadingLevel <= blockedLevel) {
                                blockedLevel = null;
                            }

                            if (blockedLevel !== null) {
                                childSection.style.display = 'none';
                                return;
                            }

                            childSection.style.display = '';
                            if (childHeadingLevel !== null && childSection.classList.contains('sectionCollapsed')) {
                                blockedLevel = childHeadingLevel;
                            }
                        });
                    }
                }
                heading.style.opacity = isCollapsed ? '0.5' : '';
                foldToggle.innerHTML = isCollapsed ? '<i class="fas fa-chevron-right fa-fw"></i>' : '<i class="fas fa-chevron-down fa-fw"></i>';
                foldToggle.setAttribute('aria-label', frameText(isCollapsed ? 'js.unfold' : 'js.fold'));
                foldToggle.setAttribute('aria-expanded', (!isCollapsed).toString());
            };
            var isInitiallyCollapsed = isSchemaHeading
                ? schemaContainer.classList.contains('sectionCollapsed')
                : section.classList.contains('sectionCollapsed');
            updateFoldState(isInitiallyCollapsed);

            heading.style.cursor = 'pointer';
            heading.setAttribute('role', 'button');
            heading.setAttribute('tabindex', '0');
            heading.setAttribute('aria-expanded', (!isInitiallyCollapsed).toString());

            var setSectionFold = function (isCollapsed) {
                updateFoldState(isCollapsed);
                heading.setAttribute('aria-expanded', (!isCollapsed).toString());
                schedulePositionEditLink();
            };

            var toggleSectionFold = function () {
                var nextCollapsed = isSchemaHeading
                    ? !schemaContainer.classList.contains('sectionCollapsed')
                    : !section.classList.contains('sectionCollapsed');
                setSectionFold(nextCollapsed);
            };

            heading.addEventListener('click', function (event) {
                if (event.target.closest('a, button')) {
                    return;
                }
                toggleSectionFold();
            });

            heading.addEventListener('keydown', function (event) {
                // Not a key pressed on a link or button in the heading -- its title's links, its
                // number, the Edit button: Enter there follows the link. Until 2026-11-23 it
                // folded the section instead, as the click handler above already knew not to.
                if (event.target.closest('a, button')) {
                    return;
                }
                if (event.key === 'Enter' || event.key === ' ') {
                    event.preventDefault();
                    toggleSectionFold();
                }
            });

            foldToggle.onclick = function (event) {
                event.stopPropagation();
                toggleSectionFold();
            };
        }

        // The observer is told of the element the buttons go by when that element changes.
        var resizeObserver = null;
        var observedAnchor = null;
        var positionEditLink = function () {
            if (!editLink) {
                return;
            }
            var contentAnchorTarget = firstDrawn();
            if (resizeObserver && contentAnchorTarget !== observedAnchor) {
                if (observedAnchor) {
                    resizeObserver.unobserve(observedAnchor);
                }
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

        var schedulePositionEditLink = function () {
            if (window.requestAnimationFrame) {
                window.requestAnimationFrame(positionEditLink);
            } else {
                positionEditLink();
            }
        };

        window.addEventListener('resize', schedulePositionEditLink);
        window.addEventListener('scroll', schedulePositionEditLink, { passive: true });

        if (window.ResizeObserver) {
            resizeObserver = new ResizeObserver(schedulePositionEditLink);
            resizeObserver.observe(wrapper);
        }

        if (window.MutationObserver) {
            // The block's own elements, when a script adds, removes or replaces one.
            new MutationObserver(function () {
                takePointerEvents();
                schedulePositionEditLink();
            }).observe(content, { childList: true });
            document.querySelectorAll('.wikiContent .toc').forEach(function (toc) {
                var mutationObserver = new MutationObserver(schedulePositionEditLink);
                mutationObserver.observe(toc, {
                    attributes: true,
                    attributeFilter: ['class', 'style']
                });
            });
        }

        setTimeout(schedulePositionEditLink, 100);

        if (heading && foldToggle) {
            foldControllers.push({
                heading: heading,
                section: section,
                level: headingLevel,
                isSchemaHeading: isSchemaHeading,
                foldRoot: isSchemaHeading ? schemaContainer : section,
                setCollapsed: setSectionFold
            });
        }
    });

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

    var getControllerForElement = function (element) {
        var match = null;
        foldControllers.forEach(function (controller) {
            if (!controller.isSchemaHeading && controller.section === element) {
                match = controller;
                return;
            }

            if (controller.heading === element || (controller.foldRoot && controller.foldRoot.contains(element))) {
                match = controller;
            }
        });
        return match;
    };

    var getClosestHeadingSection = function (element) {
        var node = element;
        while (node && node !== document.body) {
            if (node.classList && Array.prototype.some.call(node.classList, function (className) {
                return className.indexOf('HeadingWrapper') === 0;
            })) {
                return node;
            }
            node = node.parentElement;
        }
        return null;
    };

    var getControllerForHashTarget = function (target) {
        var directController = getControllerForElement(target);
        if (directController) {
            return directController;
        }

        var section = getClosestHeadingSection(target);
        return section ? getControllerForElement(section) : null;
    };

    var expandFoldedHashTarget = function () {
        var target = getHashTarget();
        if (!target) {
            return;
        }

        var targetController = getControllerForHashTarget(target);
        var controllersToExpand = [];
        var ancestorControllers = {};
        var ancestorLevels = [];

        foldControllers.forEach(function (controller) {
            if (controller === targetController) {
                ancestorLevels.sort(function (a, b) {
                    return a - b;
                });
                ancestorLevels.forEach(function (level) {
                    controllersToExpand.push(ancestorControllers[level]);
                });
                controllersToExpand.push(controller);
                return;
            }

            if (!targetController || controller.isSchemaHeading || targetController.isSchemaHeading) {
                if (controller.foldRoot && controller.foldRoot.contains(target)) {
                    controllersToExpand.push(controller);
                }
                return;
            }

            // Heading sections are siblings, so keep the current document-outline
            // ancestors while walking toward the hash target section.
            if (controller.level >= targetController.level) {
                return;
            }

            Object.keys(ancestorControllers).forEach(function (level) {
                if (parseInt(level, 10) >= controller.level) {
                    delete ancestorControllers[level];
                    ancestorLevels = ancestorLevels.filter(function (storedLevel) {
                        return storedLevel !== parseInt(level, 10);
                    });
                }
            });

            ancestorControllers[controller.level] = controller;
            if (ancestorLevels.indexOf(controller.level) === -1) {
                ancestorLevels.push(controller.level);
            }
        });

        controllersToExpand.forEach(function (controller) {
            controller.setCollapsed(false);
        });

        if (controllersToExpand.length) {
            if (window.requestAnimationFrame) {
                window.requestAnimationFrame(function () {
                    target.scrollIntoView();
                });
            } else {
                target.scrollIntoView();
            }
        }
    };

    expandFoldedHashTarget();
    window.addEventListener('hashchange', expandFoldedHashTarget);
});
