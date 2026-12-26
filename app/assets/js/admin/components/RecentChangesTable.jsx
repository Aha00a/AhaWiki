import React from "react";
import {Anchor} from "@mantine/core";
import {linkOrText, makeFlagCell, makeFlagHeader, makeFlagLegend, makeTable} from "../../component/commonWidgets.jsx";
import {resolvePageUrl, resolveRevisionUrl, resolveSiteUrl} from "../utils.js";

const minorEdit = {label: "Minor edit", symbol: "✏️"};
const viaApi = {label: "Via API", symbol: "🔌"};

/** What was changed last on any site: on the dashboard, and on a screen of its own with the address each change came from. */
export default function RecentChangesTable({changes, siteDomainBySeq, withRemoteAddress = false}) {
    return (
        <>
            {makeFlagLegend([minorEdit, viaApi])}
            {makeTable(
                ["When", "Site", "Page", "Revision", "Editor", makeFlagHeader(minorEdit.label, minorEdit.symbol), makeFlagHeader(viaApi.label, viaApi.symbol), "Comment", ...(withRemoteAddress ? ["IP"] : [])],
                changes.map((row) => {
                    const siteUrl = resolveSiteUrl(row, siteDomainBySeq);
                    const pageUrl = resolvePageUrl(siteUrl, row.name);
                    return [
                        row.dateTime,
                        linkOrText(siteUrl, `${row.siteName} (#${row.siteSeq})`),
                        linkOrText(pageUrl, row.name),
                        linkOrText(resolveRevisionUrl(pageUrl, row.revision), row.revision),
                        row.nickname ? <Anchor href={`/Admin/User?query=${encodeURIComponent(row.nickname)}`}>{row.nickname}</Anchor> : "-",
                        makeFlagCell(row.isMinorEdit, minorEdit.label, minorEdit.symbol),
                        makeFlagCell(row.viaApi, viaApi.label, viaApi.symbol, row.userApiKeyName),
                        row.comment || "-",
                        ...(withRemoteAddress ? [row.remoteAddress] : []),
                    ];
                }),
            )}
        </>
    );
}
