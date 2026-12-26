import React from "react";
import {Anchor, Table, Tooltip} from "@mantine/core";

function IconChevronUp({size = 14}) {
    return (
        <svg width={size} height={size} viewBox="0 0 24 24" fill="none" stroke="currentColor" strokeWidth="2" strokeLinecap="round" strokeLinejoin="round" aria-hidden="true">
            <path d="M18 15l-6-6-6 6"/>
        </svg>
    );
}

function IconSelector({size = 14}) {
    return (
        <svg width={size} height={size} viewBox="0 0 24 24" fill="none" stroke="currentColor" strokeWidth="2" strokeLinecap="round" strokeLinejoin="round" aria-hidden="true">
            <path d="M8 9l4-4 4 4"/>
            <path d="M16 15l-4 4-4-4"/>
        </svg>
    );
}

/** The marks of a DataTable's headings: the column its rows are ordered by, and one they could be. */
export const sortIcons = {sorted: <IconChevronUp size={14}/>, unsorted: <IconSelector size={14}/>};

const flagIconStyle = {
    display: "flex",
    alignItems: "center",
    justifyContent: "center",
    width: "100%",
    minWidth: 18,
};

export function makeFlagHeader(label, symbol) {
    return (
        <Tooltip label={label} withArrow>
            <span style={flagIconStyle} title={label} aria-label={label}>
                <span aria-hidden="true">{symbol}</span>
            </span>
        </Tooltip>
    );
}

export function makeFlagCell(active, label, symbol, detail = null) {
    if (!active) return "";
    const tooltipLabel = detail ? `${label}: ${detail}` : label;
    return (
        <Tooltip label={tooltipLabel} withArrow>
            <span style={detail ? {...flagIconStyle, gap: 4} : flagIconStyle} title={tooltipLabel} aria-label={tooltipLabel}>
                <span aria-hidden="true">{symbol}</span>
                {detail ? <span style={{fontSize: 12}}>{detail}</span> : null}
            </span>
        </Tooltip>
    );
}

export function makeFlagLegend(items) {
    return (
        <div style={{display: "flex", gap: 12, flexWrap: "wrap", fontSize: 12, color: "var(--mantine-color-dimmed)", marginBottom: 8}}>
            {items.map((item) => (
                <span key={item.label} style={{display: "inline-flex", alignItems: "center", gap: 4}}>
                    <span aria-hidden="true">{item.symbol}</span>
                    {item.label}
                </span>
            ))}
        </div>
    );
}

/** Something of a wiki in a table here: a link that opens beside this screen, or the text alone when there is no address to go to. */
export function linkOrText(url, text) {
    return url ? <Anchor href={url} target="_blank">{text}</Anchor> : text;
}

export function makeTable(headers, rows) {
    return (
        <Table striped highlightOnHover withTableBorder withColumnBorders stickyHeader stickyHeaderOffset={0}>
            <Table.Thead>
                <Table.Tr>
                    {headers.map((header, headerIndex) => (
                        <Table.Th key={`header-${headerIndex}`}>{header}</Table.Th>
                    ))}
                </Table.Tr>
            </Table.Thead>
            <Table.Tbody>
                {rows.map((columns, rowIndex) => (
                    <Table.Tr key={`row-${rowIndex}`}>
                        {columns.map((column, colIndex) => (
                            <Table.Td key={`col-${rowIndex}-${colIndex}`}>{column ?? ""}</Table.Td>
                        ))}
                    </Table.Tr>
                ))}
            </Table.Tbody>
        </Table>
    );
}
