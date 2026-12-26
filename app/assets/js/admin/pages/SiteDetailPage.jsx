import React, {useState} from "react";
import {useOutletContext} from "react-router-dom";
import {Anchor, Badge, Button, Group, Image, Text} from "@mantine/core";
import {DataTable} from "mantine-datatable";
import {usePagedList} from "../hooks/usePagedList.js";
import {formatDateTimeInClientTimezone} from "../utils.js";
import {logError, sendForm} from "../api.js";

export default function SiteDetailPage() {
    const {siteSeq} = useOutletContext();
    const list = usePagedList(`/api/Admin/Site/${encodeURIComponent(siteSeq)}/PageMetaList`, "dateUpdated");
    const [calculating, setCalculating] = useState(false);
    const [calculateMessage, setCalculateMessage] = useState("");

    const runCalculate = async (pageName) => {
        if (!siteSeq) return;
        setCalculating(true);
        try {
            const suffix = pageName?.trim() ? `?pageName=${encodeURIComponent(pageName.trim())}` : "";
            return await sendForm(`/api/Admin/Site/${encodeURIComponent(siteSeq)}/Calculate${suffix}`, "POST", {});
        } catch (err) { logError("site:calculate:error", err); return null; }
        finally { setCalculating(false); }
    };

    return (
        <>
            <Group mb="md" align="flex-end">
                <input type="text" value={list.searchInput} onChange={(e) => list.setSearchInput(e.target.value)} placeholder="page name, image" style={{border: "1px solid var(--mantine-color-default-border)", borderRadius: 6, padding: "6px 10px"}}/>
                <Button variant="filled" onClick={list.lookFor}>검색</Button>
                <Badge color="indigo" variant="light">{list.count} rows</Badge>
            </Group>
            <DataTable
                {...list.table}
                {...list.paging}
                withTableBorder borderRadius="md" striped highlightOnHover
                idAccessor="name"
                columns={[
                    {accessor: "name", title: "Page", sortable: true},
                    {accessor: "revision", title: "Revision", sortable: true},
                    {accessor: "image", title: "Image", sortable: true, render: (row) => row.image ? (<Anchor href={row.image} target="_blank" rel="noopener"><Image src={row.image} alt={`${row.name} image`} h={44} w={72} fit="cover" radius="sm" fallbackSrc="data:image/gif;base64,R0lGODlhAQABAIAAAAAAAP///ywAAAAAAQABAAACAUwAOw=="/></Anchor>) : "-"},
                    {accessor: "dateUpdated", title: "Date Updated", sortable: true, render: (row) => formatDateTimeInClientTimezone(row.dateUpdated)},
                    {accessor: "size", title: "Size", sortable: true},
                    {accessor: "actions", title: "Actions", render: (row) => (
                        <Button size="xs" variant="light" color="teal" disabled={!siteSeq} loading={calculating} onClick={async () => {
                            const res = await runCalculate(row.name);
                            if (res) setCalculateMessage(`선택 페이지: ${res?.pageName ?? row.name} (queued)`);
                        }}>재계산</Button>
                    )},
                ]}
                minHeight={320}
            />
            {calculateMessage ? <Text size="sm" c="teal" mt="xs">{calculateMessage}</Text> : null}
            <Text size="xs" c="dimmed" mt="xs">Page {list.page} / {list.totalPages}</Text>
        </>
    );
}
