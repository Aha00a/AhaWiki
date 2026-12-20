// The admin UI's colour scheme is the wiki's theme: one choice, kept by the script both page
// skeletons run before the first paint (_themeClass.scala.html, which leaves it in
// window.AhaWikiTheme). This only translates between that and Mantine, so switching here or in the
// wiki's navigation bar is the same switch and the next page agrees either way. Mantine's default
// manager would keep a second value under a key of its own, and the two would drift.
//
// A page that follows the system is Mantine's "auto": Mantine then follows the system's scheme by
// itself, as the script does for the class on <html>.

/** A MantineColorSchemeManager over the wiki's theme. The parameter is for the test. */
export function createWikiThemeManager({theme = window.AhaWikiTheme} = {}) {
    const schemeOf = name => (name === theme.dark ? "dark" : "light");
    const scheme = () => {
        const stored = theme.stored();
        return stored ? schemeOf(stored) : "auto";
    };
    let off = null;
    return {
        get() {
            return scheme();
        },
        set(value) {
            theme.choose(value === "dark" ? theme.dark : value === "light" ? theme.light : null);
        },
        // A change that did not come through Mantine: the system's scheme, or another tab. Mantine
        // is told what the page now follows, so that a choice it holds does not outlast the one
        // the script dropped -- a choice of what the system shows is not kept.
        subscribe(onUpdate) {
            off = theme.onChange((current, cause) => {
                if (cause !== "choice") onUpdate(scheme());
            });
        },
        unsubscribe() {
            if (off) off();
            off = null;
        },
        clear() {
            theme.choose(null);
        },
    };
}
