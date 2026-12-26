// The admin's screens, by the name each has in the navigation. The same name is written over the screen.
// The two were kept apart until 2026-12-27, and two screens that came later had another's name over them:
// Nickname Requests had «Dashboard», and Site Requests «Sites».
//
// `also` is an older address of the screen, which admin.jsx answers too. One that is the screen's own made
// longer, as /Admin/RecentChanges is, needs no naming here.

/** Those of the whole server, for its admins. */
export const serverScreens = [
    {href: "/Admin", label: "Dashboard", iconClassName: "fas fa-chart-line"},
    {href: "/Admin/User", also: "/Admin/AllUsers", label: "User", iconClassName: "fas fa-users"},
    {href: "/Admin/RecentChange", label: "RecentChanges", iconClassName: "fas fa-history"},
    {href: "/Admin/AccessLog", label: "AccessLog", iconClassName: "fas fa-network-wired"},
    {href: "/Admin/CrawlerCache", label: "Crawler Cache", iconClassName: "fas fa-spider"},
    {href: "/Admin/S3", label: "S3 Browser", iconClassName: "fas fa-folder-open"},
    {href: "/Admin/ApiKeys", label: "API Keys", iconClassName: "fas fa-key"},
    {href: "/Admin/NicknameRequests", label: "Nickname Requests", iconClassName: "fas fa-id-card"},
    {href: "/Admin/SiteRequests", label: "Site Requests", iconClassName: "fas fa-plus-square"},
];

/** Those of one wiki. The ones `forServerAdmin` are not shown to the wiki's own admins. */
export const siteScreens = (siteSeq) => [
    {href: `/Admin/Site/${siteSeq}/Config`, label: "Config", iconClassName: "fas fa-sliders-h"},
    {href: `/Admin/Site/${siteSeq}/Page`, also: `/Admin/Site/${siteSeq}/Detail`, label: "Page", iconClassName: "fas fa-list"},
    {href: `/Admin/Site/${siteSeq}/Cache`, label: "Cache", iconClassName: "fas fa-database"},
    {href: `/Admin/Site/${siteSeq}/Permission`, label: "Permission", iconClassName: "fas fa-key"},
    {href: `/Admin/Site/${siteSeq}/DeletedPages`, label: "Deleted Pages", iconClassName: "fas fa-trash-restore"},
    {href: `/Admin/${siteSeq}/AccessLog`, label: "AccessLog", iconClassName: "fas fa-network-wired", forServerAdmin: true},
    {href: `/Admin/Site/${siteSeq}/Admins`, label: "SiteAdmins", iconClassName: "fas fa-user-shield", forServerAdmin: true},
];

/** The number of the wiki whose screen is at `pathname`, as text; "" at one of the server's. */
export const siteSeqAt = (pathname) => /^\/Admin\/(?:Site\/)?([1-9]\d*)(?:\/|$)/.exec(pathname)?.[1] ?? "";

/** The screen at `pathname`: the one with the longest address that `pathname` begins with. */
export function screenAt(pathname) {
    const siteSeq = siteSeqAt(pathname);
    const screens = siteSeq
        ? [{href: `/Admin/Site/${siteSeq}`, label: "Dashboard"}, ...siteScreens(siteSeq)]
        : [...serverScreens, {href: "/Admin/Site", label: "Sites"}];
    const shared = ({href, also = ""}) => Math.max(...[href, also].map((address) => pathname.startsWith(address) ? address.length : 0));
    return screens.reduce((nearest, screen) => shared(screen) > shared(nearest) ? screen : nearest);
}
