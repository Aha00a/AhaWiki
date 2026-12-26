import React from "react";
import {Anchor, Badge, Button, Card, Group, Image, Text, TextInput, Title} from "@mantine/core";
import {DataTable} from "mantine-datatable";
import {useCrawlerCacheData} from "../hooks/useCrawlerCacheData.js";
import {formatDateTimeInClientTimezone, formatCrawlerStatus} from "../utils.js";

export default function CrawlerCachePage() {
    const {list, refreshingUrl, deletingUrl, refreshCrawlerCache, deleteCrawlerCache} = useCrawlerCacheData();

    return (
        <Card withBorder radius="md" padding="lg">
            <Group justify="space-between" mb="md">
                <Title order={3}>Crawler Cache</Title>
                <Badge color="lime" variant="light">{list.count} rows</Badge>
            </Group>
            <Text size="sm" c="dimmed" mb="md">URL별 크롤링 캐시 조회/삭제/강제갱신을 수행합니다.</Text>
            <Group align="flex-end" mb="md">
                <Button variant="filled" onClick={list.reload}>조회</Button>
            </Group>
            <Group mb="sm" align="end">
                <TextInput label="search" value={list.searchInput} onChange={(e) => list.setSearchInput(e.currentTarget.value)} placeholder="url, title, image, description"/>
                <Button variant="light" onClick={list.lookFor}>검색</Button>
            </Group>
            <DataTable
                {...list.table}
                {...list.paging}
                withTableBorder striped highlightOnHover
                columns={[
                    {accessor: "id", title: "ID", sortable: true},
                    {accessor: "url", title: "URL", sortable: true, render: (row) => <Text size="sm" style={{wordBreak: "break-all"}}>{row.url}</Text>},
                    {accessor: "status", title: "Status", sortable: true, render: (row) => formatCrawlerStatus(row.status)},
                    {accessor: "title", title: "Title", sortable: true, render: (row) => row.title || "-"},
                    {accessor: "image", title: "Image", sortable: true, render: (row) => {
                        if (!row.image) return "-";
                        return <Anchor href={row.image} target="_blank" rel="noreferrer"><Image src={row.image} alt={row.title || row.url || "crawler image"} h={44} w={72} fit="cover" radius="sm" fallbackSrc="data:image/gif;base64,R0lGODlhAQABAIAAAAAAAP///ywAAAAAAQABAAACAUwAOw=="/></Anchor>;
                    }},
                    {accessor: "description", title: "Description", sortable: true, render: (row) => row.description || "-"},
                    {accessor: "dateUpdated", title: "Updated", sortable: true, render: (row) => formatDateTimeInClientTimezone(row.dateUpdated)},
                    {accessor: "action", title: "Action", render: (row) => (
                        <Group gap={6}>
                            <Button size="xs" variant="light" loading={refreshingUrl === row.url} onClick={() => refreshCrawlerCache(row.url)}>갱신</Button>
                            <Button size="xs" color="red" variant="light" loading={deletingUrl === row.url} onClick={() => deleteCrawlerCache(row.url)}>삭제</Button>
                        </Group>
                    )},
                ]}
                minHeight={380}
            />
        </Card>
    );
}
