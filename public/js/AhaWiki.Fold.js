// A heading's fold: the button before a section's title that hides the section, and `==>`, which
// writes a section folded. js.js sets up a page's sections when the page loads. The editor's
// preview is drawn again on every edit, long after that, and Wiki/edit.page.js sets up each drawing
// with the same function: until 2026-12-20 nothing did, and the preview showed every section open,
// `==>` too, with no button on any heading. Both ask this file, so the preview folds as the page
// does. test/manual/heading-fold/ checks the two.
//
// The server writes a section as a div of its own with the heading's block first, and one written
// `==>` with the class sectionCollapsed (InterpreterWiki.heading). The sections are siblings: what
// is under a section is the sections after it, up to one whose heading is as high. A #!Schema
// box's class title folds the box the same way.
//
// A page is drawn before this file has come. Until it has, the stylesheet folds what the server
// wrote folded (wiki.less, foldsToCome); from init on, what is hidden is said here, element by element.
(function () {
    if (typeof window.AhaWiki === 'undefined') window.AhaWiki = {};

    var sectionHeadingSelector = ['h2', 'h3', 'h4', 'h5', 'h6'].map(function (tag) {
        return ':scope > .InterpreterRenderMetaWrapper .InterpreterRenderContent ' + tag;
    }).join(', ');

    function levelOf(heading) {
        return parseInt(heading.tagName.replace('H', ''), 10);
    }

    // The level of the heading a section starts with; null for what is not a section.
    function sectionHeadingLevel(element) {
        var heading = element.querySelector(sectionHeadingSelector);
        return heading ? levelOf(heading) : null;
    }

    // What one block's heading folds, or null for a block that folds nothing.
    //   keyOf             names the heading in options.memory
    //   options.memory    what has become of each fold, by heading, kept across drawings (see init)
    //   options.onToggle  told of the block each time its section is folded or opened
    function foldOf(wrapper, keyOf, options) {
        var content = wrapper.querySelector('.InterpreterRenderContent');
        // Drawn as an example, not part of the page (the editor's formatting help).
        if (!content || wrapper.closest('[data-render-inert]')) {
            return null;
        }
        var heading = content.querySelector('h2, h3, h4, h5, h6');
        // Not in a Paper, nor in a slide deck (2026-11-18): it put a faint button before every
        // `==` title on a slide, and folding a slide's only section would leave it empty. It is the
        // heading that must not be in a deck, not only the block: the block of a [[[#!Slide]]]
        // holds the deck, and the heading lookup above reaches the deck's first `==` title.
        // The stylesheet asks the same (wiki.less, @toGetFold), to keep the button's room in a
        // heading until the button is there: change both.
        if (!heading || wrapper.closest('.paperContent') || heading.closest('.slideDeck')) {
            return null;
        }
        var key = keyOf(heading);

        var foldToggle = wrapper.querySelector('.InterpreterRenderFoldToggle');
        if (!foldToggle) {
            foldToggle = document.createElement('button');
            foldToggle.type = 'button';
            foldToggle.className = 'InterpreterRenderFoldToggle';
            // Its words are js.js's frameText, loaded after this file and asked once both are.
            foldToggle.setAttribute('aria-label', frameText('js.fold'));
            // Its look is the stylesheet's (wiki.less, with the Edit and Copy buttons).
            heading.insertBefore(foldToggle, heading.firstChild);
        }

        var schemaContainer = heading.closest('.InterpreterSchema');
        var isSchemaHeading = !!(schemaContainer && heading.classList.contains('schemaClassTitle'));
        var schemaFoldTargets = [];
        if (isSchemaHeading) {
            var schemaHeadingRoot = heading;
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
        var foldRoot = isSchemaHeading ? schemaContainer : section;
        var headingLevel = levelOf(heading);
        var getChildSections = function () {
            var childSections = [];
            var sibling = section.nextElementSibling;
            while (sibling) {
                var siblingHeadingLevel = sectionHeadingLevel(sibling);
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
                        var childHeadingLevel = sectionHeadingLevel(childSection);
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
            foldToggle.innerHTML = isCollapsed ? '<i class="fas fa-chevron-right fa-fw"></i>' : '<i class="fas fa-chevron-down fa-fw"></i>';
            foldToggle.setAttribute('aria-label', frameText(isCollapsed ? 'js.unfold' : 'js.fold'));
            foldToggle.setAttribute('aria-expanded', (!isCollapsed).toString());
            heading.setAttribute('aria-expanded', (!isCollapsed).toString());
        };
        var isCollapsedNow = function () {
            return foldRoot.classList.contains('sectionCollapsed');
        };

        // Three things say whether it is folded: how the server wrote it; how the reader left it,
        // null until they fold or open it; and whether it is held open for the editor's cursor
        // (follow). A fold the reader made in the preview stands while the heading is written as it
        // was then; write `==>` where it was `==`, or back, and the heading is drawn as now
        // written, and the reader's fold is forgotten -- else `==` and then `==>` again would
        // bring back a section the reader had opened before.
        var asWritten = isCollapsedNow();
        var kept = options.memory && options.memory[key];
        if (!kept || kept.asWritten !== asWritten) {
            kept = { asWritten: asWritten, byReader: null, isHeldOpen: false };
            if (options.memory) {
                options.memory[key] = kept;
            }
        }
        var isToBeCollapsed = function () {
            return !kept.isHeldOpen && (kept.byReader === null ? asWritten : kept.byReader);
        };
        updateFoldState(isToBeCollapsed());

        heading.style.cursor = 'pointer';
        heading.setAttribute('role', 'button');
        heading.setAttribute('tabindex', '0');

        var updateIfChanged = function () {
            if (isToBeCollapsed() === isCollapsedNow()) {
                return;
            }
            updateFoldState(isToBeCollapsed());
            if (options.onToggle) {
                options.onToggle(wrapper);
            }
        };

        var setSectionFold = function (isCollapsed) {
            kept.byReader = isCollapsed;
            kept.isHeldOpen = false;
            updateIfChanged();
        };

        var setHeldOpen = function (isHeldOpen) {
            kept.isHeldOpen = isHeldOpen;
            updateIfChanged();
        };

        var toggleSectionFold = function () {
            setSectionFold(!isCollapsedNow());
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

        return {
            wrapper: wrapper,
            heading: heading,
            section: section,
            level: headingLevel,
            isSchemaHeading: isSchemaHeading,
            foldRoot: foldRoot,
            isCollapsed: isCollapsedNow,
            setCollapsed: setSectionFold,
            setHeldOpen: setHeldOpen
        };
    }

    // The fold an element is in, or that it is the heading of.
    function controllerForElement(controllers, element) {
        var match = null;
        controllers.forEach(function (controller) {
            if (!controller.isSchemaHeading && controller.section === element) {
                match = controller;
                return;
            }

            if (controller.heading === element || (controller.foldRoot && controller.foldRoot.contains(element))) {
                match = controller;
            }
        });
        return match;
    }

    function closestHeadingSection(element) {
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
    }

    function controllerForTarget(controllers, target) {
        var direct = controllerForElement(controllers, target);
        if (direct) {
            return direct;
        }
        var section = closestHeadingSection(target);
        return section ? controllerForElement(controllers, section) : null;
    }

    // The folds that lie over the target, open or not, the outermost first: those of the sections
    // around it, and that of its own unless withoutOwn.
    function foldsOver(controllers, target, withoutOwn) {
        var targetController = controllerForTarget(controllers, target);
        var over = [];
        var ancestorControllers = {};
        var ancestorLevels = [];

        controllers.forEach(function (controller) {
            if (controller === targetController) {
                ancestorLevels.sort(function (a, b) {
                    return a - b;
                });
                ancestorLevels.forEach(function (level) {
                    over.push(ancestorControllers[level]);
                });
                if (!withoutOwn) {
                    over.push(controller);
                }
                return;
            }

            if (!targetController || controller.isSchemaHeading || targetController.isSchemaHeading) {
                if (controller.foldRoot && controller.foldRoot.contains(target)) {
                    over.push(controller);
                }
                return;
            }

            // Heading sections are siblings, so keep the current document-outline
            // ancestors while walking toward the target's section.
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

        return over;
    }

    // Opens what hides the target, for good. Answers how many folds lie over the target, open or
    // not; js.js scrolls to it when there were any.
    function reveal(controllers, target) {
        var over = foldsOver(controllers, target, false);
        // Outermost first: opening a section shows the sections under it that are not folded.
        over.forEach(function (controller) {
            if (controller.isCollapsed()) {
                controller.setCollapsed(false);
            }
        });
        return over.length;
    }

    // The editor's, asked each time its cursor moves: what is being written is shown, and only
    // while it is being written. The folds over the target are held open and every other is let go,
    // back to how the reader left it or, untouched, how it is written; a null target lets go of all.
    // With keepOwnFold the target's own is let go too -- the cursor on a heading's line, so that
    // `==>` is seen folded while it is written.
    //
    // Until 2026-12-27 the editor asked reveal, and what the cursor had opened was kept as if the
    // reader had opened it: of a page's `==>` sections, each one the cursor had passed stayed open.
    function follow(controllers, target, keepOwnFold) {
        var over = target ? foldsOver(controllers, target, keepOwnFold) : [];
        controllers.forEach(function (controller) {
            controller.setHeldOpen(over.indexOf(controller) !== -1);
        });
    }

    window.AhaWiki.Fold = {
        // Sets up every heading under root that folds, in the order of the document. A block
        // already set up keeps its button. options.memory is an object the caller keeps across
        // drawings of the same text: the editor's preview, where a fold the reader made would
        // otherwise be undone by the next keystroke, and the section the cursor is in would be
        // folded while what is in it is set up. A heading is known in it by its id, which is its
        // title, and by which of the headings of that title it is.
        init: function (root, options) {
            options = options || {};
            document.documentElement.classList.remove('foldsToCome');
            var seen = {};
            var keyOf = function (heading) {
                var name = heading.id || heading.textContent.trim();
                seen[name] = (seen[name] || 0) + 1;
                return name + '\n' + seen[name];
            };
            var controllers = [];
            Array.prototype.forEach.call(root.querySelectorAll('.InterpreterRenderMetaWrapper'), function (wrapper) {
                var controller = foldOf(wrapper, keyOf, options);
                if (controller) {
                    controllers.push(controller);
                }
            });
            return {
                reveal: function (target) {
                    return reveal(controllers, target);
                },
                follow: function (target, followOptions) {
                    follow(controllers, target, !!(followOptions && followOptions.keepOwnFold));
                }
            };
        }
    };
})();
