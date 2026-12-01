// The id a save is sent with: `browser:tab`. The browser's half is a cookie kept for a year, the
// tab's is in sessionStorage. A page view sends it in its `cursor.hello`, the editor in its form, a
// Kanban board with each save, and the server leaves the connection whose id a save came with out
// of the `page.updated` it sends for that save (wiki page Dev WebSocket) -- that is how a tab is not
// told about its own save. So the three have to make the same value. Until 2026-12-01 each made it
// with a copy of this code of its own, and one copy's cookie-name escaping had already drifted.
(() => {
    if (typeof window.AhaWiki === "undefined") {
        window.AhaWiki = {};
    }

    const cookieName = 'ahaWikiEditorSenderId';
    const tabStorageKey = 'ahaWikiEditorTabSenderId';
    const cookieMaxAgeSeconds = 365 * 24 * 60 * 60;

    const create = () => (window.crypto && window.crypto.randomUUID)
        ? window.crypto.randomUUID()
        : 'sender-' + Date.now() + '-' + Math.random().toString(36).slice(2);

    const readCookie = name => {
        const escaped = name.replace(/[-/\\^$*+?.()|[\]{}]/g, '\\$&');
        const match = document.cookie.match(new RegExp('(?:^|; )' + escaped + '=([^;]*)'));
        return match ? decodeURIComponent(match[1]) : '';
    };

    const writeCookie = (name, value) => {
        document.cookie = name + '=' + encodeURIComponent(value) + '; Path=/; Max-Age=' + cookieMaxAgeSeconds + '; SameSite=Lax';
    };

    // Kept another year each time it is read. Where cookies cannot be used, a new one each time.
    const browser = () => {
        try {
            const id = readCookie(cookieName) || create();
            writeCookie(cookieName, id);
            return id;
        } catch (e) {
            return create();
        }
    };

    // For as long as the tab is open, reloads included. Where sessionStorage cannot be used, a new
    // one each time -- the browser's half is kept even then.
    const tab = () => {
        try {
            let id = window.sessionStorage.getItem(tabStorageKey);
            if (!id) {
                id = create();
                window.sessionStorage.setItem(tabStorageKey, id);
            }
            return id;
        } catch (e) {
            return create();
        }
    };

    window.AhaWiki.SenderId = {
        get: () => browser() + ':' + tab(),
    };
})();
