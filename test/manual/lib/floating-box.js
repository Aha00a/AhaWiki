// What the harnesses that put a page's blocks beside a box floating at the right share
// (table-sticky, contents-float): which of the box's links are not the thing on top where they
// are drawn. Something lies over such a link and takes the click meant for it -- with nothing to
// see, which is why the page is asked and not looked at.
window.linksUnderSomething = function (box) {
    'use strict';

    const under = [];
    for (const link of box.querySelectorAll('a')) {
        // In view first: nothing is at a point below the window. And the first line's box: the
        // middle of a link that wraps onto a second line is not on the link.
        link.scrollIntoView({ block: 'center' });
        const at = link.getClientRects()[0];
        const hit = document.elementFromPoint(at.left + at.width / 2, at.top + at.height / 2);
        if (hit !== link && !link.contains(hit)) {
            under.push(`${link.textContent} is under ${hit ? hit.tagName.toLowerCase() + '#' + hit.id + '.' + hit.className : 'nothing'}`);
        }
    }
    return under;
};
