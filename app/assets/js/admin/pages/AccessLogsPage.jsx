import React from "react";
import {useParams} from "react-router-dom";
import {Anchor, Badge, Button, Group, Pagination, Text, TextInput} from "@mantine/core";
import {DataTable} from "mantine-datatable";
import {usePagedList} from "../hooks/usePagedList.js";

/** Every site's requests, or one site's (/Admin/:siteSeq/AccessLog). */
export default function AccessLogsPage() {
    const {siteSeq} = useParams();
    const list = usePagedList(`/api/Admin/AccessLogs${siteSeq ? `?siteSeq=${encodeURIComponent(siteSeq)}` : ""}`, "seq");

    return (
        <>
            <Group justify="flex-end" mb="md">
                <Badge color="cyan" variant="light">{list.rows.length} / {list.count} rows</Badge>
            </Group>
            <Text size="sm" c="dimmed" mb="md">검색과 헤더 정렬, 페이지 이동으로 요청 로그를 조회할 수 있습니다.</Text>
            <Group align="flex-end" mb="md">
                <TextInput label="search" value={list.searchInput} onChange={(e) => list.setSearchInput(e.currentTarget.value)} placeholder="site/method/uri/ip/user-agent"/>
                <Button variant="filled" onClick={list.lookFor}>조회</Button>
            </Group>
            <DataTable
                {...list.table}
                withTableBorder borderRadius="sm" striped highlightOnHover minHeight={420}
                idAccessor="seq"
                columns={[
                    {accessor: "seq", title: "seq", sortable: true},
                    {accessor: "dateInserted", title: "DateInserted", sortable: true},
                    {accessor: "siteName", title: "Site", render: (row) => `${row.siteName} (#${row.siteSeq})`},
                    {accessor: "ipDenySeq", title: "IpDeny", render: (row) => row.ipDenySeq ?? "-"},
                    {accessor: "userSeq", title: "User", render: (row) => row.userSeq ?? "-"},
                    {accessor: "method", title: "Method", sortable: true},
                    {accessor: "uri", title: "Request URL", sortable: true, render: (row) => { const href = `${row.scheme}://${row.host}${row.uri}`; return <Anchor href={href} target="_blank" rel="noopener noreferrer">{href}</Anchor>; }},
                    {accessor: "status", title: "Status", sortable: true},
                    {accessor: "remoteAddress", title: "IP"},
                    {accessor: "durationMilli", title: "Duration(ms)", sortable: true},
                    {accessor: "userAgent", title: "User-Agent"},
                ]}
            />
            <Group mt="md" justify="space-between">
                <Text size="sm" c="dimmed">Page {list.page} / {list.totalPages}</Text>
                <Pagination value={list.page} onChange={list.turnTo} total={list.totalPages} siblings={1} boundaries={1} size="sm"/>
            </Group>
        </>
    );
}
