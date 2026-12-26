// What the graph harnesses read off a canvas, and the mouse they move over it (graph-touch,
// graph-block). Load it before the graph's script: it has to be in place when the first page is drawn.
window.graphPages = (function () {
    'use strict';

    // Where each page is drawn, for each canvas: its circle, and then its name beside it. Both graph
    // scripts draw a page so. Read off the canvas, so nothing is asked of the script.
    const drawn = new Map();
    let circle = null;
    const { arc, fillText } = CanvasRenderingContext2D.prototype;
    CanvasRenderingContext2D.prototype.arc = function (x, y, r) {
        circle = { x, y, r };
        return arc.apply(this, arguments);
    };
    CanvasRenderingContext2D.prototype.fillText = function (name, x) {
        if (!drawn.has(this.canvas)) drawn.set(this.canvas, {});
        drawn.get(this.canvas)[name] = { ...circle, nameAt: x };
        return fillText.apply(this, arguments);
    };
    // The pages of a canvas as last drawn, in its px: name → { x, y, r, nameAt }, the last being where its
    // name begins.
    const picture = (canvas) => ({ ...drawn.get(canvas) });

    // Whether a graph writes its names in the typeface of the text around it, when that is a web font
    // that comes after the page has been drawn -- as a slice of the wiki's does, asked for by a name that
    // stands nowhere in the text. The text is put in one for it: Ubuntu Mono, in which an i is as wide as
    // an m, and before it is there Georgia, in which it is not. Answers the font the names are in, and
    // whether that is it; the text is as it was then.
    async function writesInLateFont(canvas) {
        const text = canvas.parentElement, own = text.style.fontFamily, ctx = canvas.getContext('2d');
        const rule = document.head.appendChild(document.createElement('style'));
        rule.textContent = '@font-face { font-family: Late; font-display: optional; src: url("' + new URL('/public/vendor/fonts/files/ubuntu-mono-latin-400-normal.woff2', location.href) + '") format("woff2"); }';
        text.style.fontFamily = 'Late, Georgia';
        // The graph is drawn again when a font has come: said here for the first time, and then by the
        // browser, of the one the names asked for.
        document.fonts.dispatchEvent(new Event('loadingdone'));
        const isIt = () => ctx.measureText('iiiiiiiiii').width === ctx.measureText('mmmmmmmmmm').width;
        for (let i = 0; i < 40 && !isIt(); i++) await sleep(50);
        const answer = { font: ctx.font, isIt: isIt() };
        text.style.fontFamily = own;
        document.fonts.dispatchEvent(new Event('loadingdone'));
        rule.remove();
        return answer;
    }

    // How every page moved between two pictures: by how much the first did, and how far the one that
    // moved least like it is from that.
    function shift(from, to) {
        const names = Object.keys(from);
        const dx = to[names[0]].x - from[names[0]].x, dy = to[names[0]].y - from[names[0]].y;
        const off = Math.max(...names.map((name) => Math.hypot(to[name].x - from[name].x - dx, to[name].y - from[name].y - dy)));
        return { dx, dy, off };
    }
    const near = (p, q, by) => !!p && !!q && Math.hypot(p.x - q.x, p.y - q.y) <= (by || 1);

    // Whether the mouse at (x, y) of the canvas is over the canvas, and not over a button laid on it.
    function reaches(canvas, x, y) {
        const at = canvas.getBoundingClientRect();
        return document.elementFromPoint(at.left + x, at.top + y) === canvas;
    }
    // A page of the picture the mouse can reach, other than those named.
    function pageToPress(canvas, but) {
        const pages = picture(canvas);
        return Object.keys(pages).find((name) => !(but || []).includes(name) && reaches(canvas, pages[name].x, pages[name].y));
    }
    // A point of the canvas the mouse can reach that is 40px or more from every page.
    function ground(canvas) {
        const pages = Object.values(picture(canvas));
        const box = canvas.getBoundingClientRect();
        for (let y = 20; y < box.height - 20; y += 10)
            for (let x = 20; x < box.width - 20; x += 10)
                if (reaches(canvas, x, y) && pages.every((p) => Math.hypot(p.x - x, p.y - y) >= 40)) return { x, y };
        return null;
    }

    // A mouse, as the browser sends one: to whatever is at the point, so a button laid on the graph
    // takes what is meant for it; with the left button held from press to let go; and, when it goes
    // from one element to another, with the mouseout, mouseleave, mouseover and mouseenter the browser
    // sends -- jQuery hears a mouseleave as a mouseout, and a script that binds it so hears nothing
    // else. Points are the canvas's, and may be off it. Answers whether the script kept the event from
    // the browser.
    let over = null;
    let held = false;
    function moveOver(target, clientX, clientY) {
        if (target === over) return;
        const from = over;
        const sent = (relatedTarget, bubbles) => ({ clientX, clientY, relatedTarget, bubbles, view: window });
        if (from) {
            from.dispatchEvent(new MouseEvent('mouseout', sent(target, true)));
            for (let el = from; el && !el.contains(target); el = el.parentElement) el.dispatchEvent(new MouseEvent('mouseleave', sent(target, false)));
        }
        target.dispatchEvent(new MouseEvent('mouseover', sent(from, true)));
        for (let el = target; el && !(from && el.contains(from)); el = el.parentElement) el.dispatchEvent(new MouseEvent('mouseenter', sent(from, false)));
        over = target;
    }
    function mouse(canvas, type, x, y) {
        const at = canvas.getBoundingClientRect();
        const clientX = at.left + x, clientY = at.top + y;
        const target = document.elementFromPoint(clientX, clientY) || document.documentElement;
        moveOver(target, clientX, clientY);
        if (type === 'mousedown') held = true;
        if (type === 'mouseup') held = false;
        return !target.dispatchEvent(new MouseEvent(type, { bubbles: true, cancelable: true, view: window, clientX, clientY, button: 0, buttons: held ? 1 : 0 }));
    }
    const sleep = (ms) => new Promise((resolve) => setTimeout(resolve, ms));
    // Moves the mouse from `from` to `to` in ten steps, with the button as it is.
    function glide(canvas, from, to) {
        for (let i = 1; i <= 10; i++) mouse(canvas, 'mousemove', from.x + (to.x - from.x) * i / 10, from.y + (to.y - from.y) * i / 10);
    }
    // Presses at `from`, holds the button for `holdMs` -- past 300ms a press is no longer a click --
    // moves through `through`, and lets go at the last point.
    async function drag(canvas, from, through, holdMs) {
        mouse(canvas, 'mousemove', from.x, from.y);
        mouse(canvas, 'mousedown', from.x, from.y);
        if (holdMs) await sleep(holdMs);
        let last = from;
        for (const to of through) {
            glide(canvas, last, to);
            last = to;
        }
        mouse(canvas, 'mouseup', last.x, last.y);
    }
    const click = (canvas, at) => drag(canvas, at, [], 0);
    // The button let go where the page does not hear it, over a menu or in another window: no mouseup,
    // and the moves after it have no button down.
    function letGoUnheard() {
        held = false;
    }

    // Where the page asked to go, kept from going: a click on a page of a graph that links to pages
    // goes to it, and the harness would be gone. Null where the browser cannot say (no Navigation API).
    let went = null;
    function keepFromLeaving() {
        if (!window.navigation) return null;
        if (!went) {
            went = [];
            navigation.addEventListener('navigate', (e) => {
                went.push(decodeURIComponent(new URL(e.destination.url).pathname));
                e.preventDefault();
            });
        }
        return went;
    }

    return { picture, writesInLateFont, shift, near, reaches, pageToPress, ground, mouse, glide, drag, click, letGoUnheard, keepFromLeaving, sleep };
})();
