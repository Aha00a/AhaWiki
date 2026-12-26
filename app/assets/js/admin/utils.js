import dayjs from "dayjs";
// How a page's address is spelt, from the script every wiki page loads (window.AhaWiki.PageNameUrl).
// The admin screens load none of the pages' scripts, so the bundle carries this one.
import "../../../../public/js/AhaWiki.PageNameUrl.js";

export function toPascalCase(value) {
    if (!value) return "";
    return String(value).replace(/(^|[-_\s]+)([a-z0-9])/g, (_match, _separator, character) => character.toUpperCase());
}

/**
 * Select options for the permission `action` field, from the list the server sent.
 *
 * The option value is the action's name, which is what the save and diagnose endpoints
 * parse; the number is shown only so the label matches the row list, which prints the same
 * "32 - Delete" shape.
 */
export function toPermissionActionOptions(actions) {
    return (actions ?? []).map(({name, action}) => ({
        value: name,
        label: `${action} - ${toPascalCase(name)}`,
    }));
}

/** Both halves come from the row itself; nothing here has an opinion about the numbering. */
export function formatPermissionAction(actionName, action) {
    const label = toPascalCase(actionName || String(action ?? ""));
    return action === undefined || action === null || action === "" ? label : `${action} - ${label}`;
}

export function compareValuesForSort(leftValue, rightValue, direction) {
    const directionMultiplier = direction === "desc" ? -1 : 1;
    const normalizedLeft = leftValue ?? "";
    const normalizedRight = rightValue ?? "";
    if (typeof normalizedLeft === "number" && typeof normalizedRight === "number") {
        return (normalizedLeft - normalizedRight) * directionMultiplier;
    }
    return String(normalizedLeft).localeCompare(String(normalizedRight), undefined, {numeric: true, sensitivity: "base"}) * directionMultiplier;
}

export function formatDateTimeInClientTimezone(value) {
    if (!value) return "-";
    const parsed = dayjs(value);
    if (!parsed.isValid()) return value;
    return parsed.format("YYYY-MM-DDTHH:mm:ssZ");
}

export function formatCrawlerStatus(value) {
    if (!value) return "-";
    if (typeof value === "string") return value;
    if (typeof value === "object") {
        const keys = Object.keys(value);
        if (keys.length > 0) return keys.join(", ");
    }
    return String(value);
}

/** The address of each site by its number, the first of those it has: what resolveSiteUrl looks in. */
export function toSiteDomainBySeq(sites) {
    return new Map(sites.map((site) => [site.seq, (site.domains ?? []).find((domain) => !!domain) ?? ""]));
}

export function resolveSiteUrl(row, siteDomainBySeq) {
    const domainFromRow = typeof row.siteDomain === "string" ? row.siteDomain.trim() : "";
    const domainFromSites = (siteDomainBySeq?.get(row.siteSeq) ?? "").trim();
    const domain = domainFromRow || domainFromSites;
    return domain ? `https://${domain}` : "";
}

/** A page's address on its site, for a link out of an admin table; nothing when the site has no address to go to. */
export function resolvePageUrl(siteUrl, pageName) {
    return siteUrl ? `${siteUrl}/w/${window.AhaWiki.PageNameUrl.encode(pageName)}` : "";
}

/**
 * Where a reader landed, as an address to go to. Referral keeps the path decoded, so that the admin
 * reads page names (`/w/예`): after /w/ it is a page's name, and no address until it is spelt. Until
 * 2026-12-25 it was a link as it was, the one table here whose links went round the spelling; a
 * name with a `?` or a `%` in it went elsewhere or nowhere.
 */
export function resolveLandingUrl(siteUrl, landing) {
    if (!siteUrl) return "";
    return landing.startsWith("/w/") ? resolvePageUrl(siteUrl, landing.slice(3)) : `${siteUrl}${landing}`;
}

/**
 * Where a reader came from, as an address to go to. Referral keeps the host and the path, decoded
 * like the landing, and the path is another host's: what the reader's browser sent escaped is no
 * longer known. Each part between slashes is escaped as a page's name is, so a page of a wiki of
 * this server -- most of what is listed -- has the address every other link to it has, and any
 * other host gets an address its path can be read back from. A slash that had been escaped cannot
 * be told from one that parts the path, and stays a slash. Until 2026-12-25 the decoded text was
 * the link.
 */
export function resolveSourceUrl(source) {
    const slash = source.indexOf("/");
    if (slash < 0) return `https://${source}`;
    return `https://${source.slice(0, slash)}${source.slice(slash).split("/").map((part) => window.AhaWiki.PageNameUrl.encode(part)).join("/")}`;
}

/**
 * One revision of a page. The page reads `revision`; until 2026-12-25 the two tables that link to a
 * revision sent `rev`, which nothing reads, and every such link showed the latest.
 */
export function resolveRevisionUrl(pageUrl, revision) {
    return pageUrl ? `${pageUrl}?revision=${encodeURIComponent(revision)}` : "";
}
