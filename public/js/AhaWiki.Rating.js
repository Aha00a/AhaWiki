// A page's rating, set from where it is shown.
//
// The server draws a rating as <button class="ratingEdit" data-page data-rating> for a reader who
// may edit the page it belongs to (PageRating.control): in a #!Query list that shows `ratingValue`,
// one per row, and in a page's own Rating block. Pressing one puts a field in its place.
//
//   Enter        saves
//   leaving it   saves
//   Escape       leaves it as it was
//   empty        takes the rating out
//   − and +      at its sides, change what the field holds by a tenth of a point; it is saved as above
//
// What is typed is not judged here. POST /actions/rating (Wiki.rating) says whether it is a rating
// and how it is written -- `9` comes back as `9.0` -- and its words are shown when it is not one.
// The save is an ordinary revision of that page, so it is undone from the page's history.
//
// The server answers 409 when the page was saved between its reading the text and its writing it.
// It reads the page again on each request, so the answer to that is to ask again.
(function () {
    if (typeof window.AhaWiki === 'undefined') {
        window.AhaWiki = {};
    }

    var Selector = 'button.ratingEdit';
    var Attempts = 3;

    // What − and + do. A tenth of a point, the least a rating is written in, since 2026-12-22 (the
    // owner's word); aha00a.com's restaurants are rated so, 6.2 and 5.4. Until then half a point,
    // the least by which the films' ratings differ, and 6.2 could be left and not come back to.
    // From nothing the first press gives Start, which is where most ratings are near. The ends are
    // a rating's own (0, and PageRating's defaultBestRating); a page whose block says another best
    // is told so by the server, as for a number typed.
    var Start = 7;
    var Lowest = 0;
    var Highest = 10;
    // The next tenth that way: from 7.3 it is 7.4 or 7.2, and from 7.35, which is on none, 7.4 or
    // 7.3. Counted in tenths, as a rating is written: a tenth is not exact in binary, and 7.3 / 0.1
    // is 72.99999…, which floored stays on 7.3.
    var stepped = function (text, direction) {
        var held = parseFloat(text);
        if (isNaN(held)) { return Start.toFixed(1); }
        var tenths = held * 10;
        var next = direction > 0 ? Math.floor(tenths + 1e-6) + 1 : Math.ceil(tenths - 1e-6) - 1;
        return (Math.min(Highest * 10, Math.max(Lowest * 10, next)) / 10).toFixed(1);
    };

    // Fetched here in its own few lines, as the account page does: one write at a time, on a key.
    // AhaWiki.Kanban.js says why its own is shared between its calls and with nobody else.
    var csrfToken = function () {
        return fetch('/api/csrf', { credentials: 'same-origin' })
            .then(function (response) { return response.json().catch(function () { return {}; }); })
            .then(function (token) { return token && token.value ? token.value : ''; });
    };

    var refusal = function (status, text) {
        if (status === 400 && text) { return text; }
        if (status === 403) { return 'Not saved: you may not edit this page, or you are no longer logged in.'; }
        if (status === 409) { return 'Not saved: the page was being changed. Try again.'; }
        return 'Not saved. (status=' + status + ')';
    };

    // Resolves to the rating the page now holds, '' for none.
    var save = function (page, value, attempt) {
        return Promise.all([csrfToken(), window.AhaWiki.ReCaptcha.token('save')]).then(function (tokens) {
            var params = new URLSearchParams();
            params.set('name', page);
            params.set('ratingValue', value);
            params.set('recaptcha', tokens[1] || '');
            params.set('saveSenderId', window.AhaWiki.SenderId.get());
            return fetch('/actions/rating', {
                method: 'POST',
                credentials: 'same-origin',
                headers: { 'Csrf-Token': tokens[0], 'X-CSRF-Token': tokens[0], 'Content-Type': 'application/x-www-form-urlencoded; charset=UTF-8' },
                body: params.toString()
            });
        }).then(function (response) {
            if (response.status === 409 && attempt + 1 < Attempts) {
                return save(page, value, attempt + 1);
            }
            if (!response.ok) {
                return response.text().then(function (text) { throw new Error(refusal(response.status, text)); });
            }
            return response.json().then(function (answer) { return answer && answer.ratingValue ? String(answer.ratingValue) : ''; });
        });
    };

    // The page being read, as AhaWiki.PageView.js is told it. '' where no page is.
    var thisPage = function () {
        var script = document.querySelector('script[data-page-name]');
        return script ? (script.getAttribute('data-page-name') || '') : '';
    };

    var show = function (button, rating) {
        button.setAttribute('data-rating', rating);
        button.textContent = rating;
        // A sorted table keeps what its cells said when it was set up. Told of the one cell, it sorts
        // and filters by the new rating from the next click on, and leaves the rows where they are:
        // a row that jumped away as its rating was set would be lost to whoever set it.
        var cell = button.closest('td');
        var table = button.closest('table');
        if (cell && table && table.config && window.jQuery) {
            window.jQuery(table).trigger('updateCell', [cell, false]);
        }
        // A map shows a page's rating in its list, on its dot and in the window over it as well (AhaWiki.Map.js).
        document.dispatchEvent(new CustomEvent('ahawiki:ratingSaved', { detail: { page: button.getAttribute('data-page') || '', rating: rating } }));
    };

    var open = function (button) {
        if (button.hidden) { return; }
        var page = button.getAttribute('data-page') || '';
        var before = button.getAttribute('data-rating') || '';

        var input = document.createElement('input');
        input.type = 'text';
        input.className = 'ratingInput';
        input.inputMode = 'decimal';
        input.autocomplete = 'off';
        input.maxLength = 5;
        input.value = before;
        input.setAttribute('aria-label', 'Rating of ' + page);

        var message = null;
        var done = false;
        var saving = false;

        // The field between its − and its +, which stand in the rating's place together.
        var field = document.createElement('span');
        field.className = 'ratingField';

        var say = function (text) {
            if (message) { message.remove(); message = null; }
            input.removeAttribute('aria-invalid');
            if (text) {
                message = document.createElement('span');
                message.className = 'ratingError';
                message.setAttribute('role', 'alert');
                message.textContent = text;
                field.after(message);
                input.setAttribute('aria-invalid', 'true');
            }
        };

        var close = function () {
            done = true;
            say('');
            field.remove();
            button.hidden = false;
        };

        // For a finger, and a mouse: a phone's keys are a long way from the list, and a rating is
        // mostly a step from the one it had or the one above it. A press changes what the field
        // holds and nothing else -- it is saved when the field is, on Enter or on leaving.
        var stepper = function (direction, sign, label) {
            var step = document.createElement('button');
            step.type = 'button';
            step.className = 'ratingStep';
            step.textContent = sign;
            step.setAttribute('aria-label', label + ' the rating of ' + page);
            // Tab goes on from the field as it did, and a press does not take the cursor out of it:
            // leaving the field saves and closes it.
            step.tabIndex = -1;
            step.addEventListener('mousedown', function (event) { event.preventDefault(); });
            step.addEventListener('click', function (event) {
                event.preventDefault();
                if (done || saving) { return; }
                input.value = stepped(input.value, direction);
                say('');
                input.focus();
            });
            return step;
        };
        field.append(stepper(-1, '\u2212', 'Lower'), input, stepper(1, '+', 'Raise'));

        // `then` is told whether the field closed. It did not if the server refused: the field stays
        // with what was typed and the server's words under it.
        var commit = function (then) {
            if (done || saving) { return; }
            var value = input.value.trim();
            if (value === before) {
                close();
                then(true);
                return;
            }
            saving = true;
            input.readOnly = true;
            input.setAttribute('aria-busy', 'true');
            say('');
            save(page, value, 0).then(function (rating) {
                close();
                show(button, rating);
                if (page === thisPage()) {
                    // The page's own text has changed under its section links, which name the
                    // revision and the lines they were drawn from.
                    window.AhaWiki.Rating.reload();
                    return;
                }
                then(true);
            }, function (error) {
                saving = false;
                input.readOnly = false;
                input.removeAttribute('aria-busy');
                say(error && error.message ? error.message : 'Not saved: the server could not be reached.');
                then(false);
            });
        };

        input.addEventListener('keydown', function (event) {
            if (event.isComposing) { return; }
            if (event.key === 'Enter') {
                event.preventDefault();
                // The cursor goes back to the rating, and no further. For its first day Enter also
                // opened the next row's field (and Shift+Enter the one before), to fill a column of
                // unrated pages by a number and Enter, again and again. The owner had no use for
                // it, and a rating set alone left a field open on a row nobody had asked about.
                commit(function (closed) {
                    if (closed) { button.focus(); } else { input.focus(); }
                });
            } else if (event.key === 'Escape') {
                event.preventDefault();
                if (saving) { return; }
                close();
                button.focus();
            }
        });
        input.addEventListener('input', function () { say(''); });
        input.addEventListener('blur', function () { commit(function () {}); });

        button.hidden = true;
        button.after(field);
        input.focus();
        input.select();
        // The − and the + with it. Focus brings the input into view and no more, and in a table
        // that scrolls sideways on a phone the + was left past the box's edge: the field is wider
        // than the number it stands for, and the name beside it has a width it may not go under
        // (wiki.less). `nearest` moves nothing that is in view already.
        field.scrollIntoView({ block: 'nearest', inline: 'nearest' });
    };

    document.addEventListener('click', function (event) {
        var button = event.target && event.target.closest ? event.target.closest(Selector) : null;
        if (button) {
            event.preventDefault();
            open(button);
        }
    });

    window.AhaWiki.Rating = {
        // For a rating whose clicks do not come as far as the document: one in the window a map opens
        // over a place (AhaWiki.Map.js).
        open: open,
        // Its own name so that a harness, which has no page to load again, can stand in for it.
        reload: function () { window.location.reload(); }
    };
})();
