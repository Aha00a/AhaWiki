import React from "react";
import {useNavigate, useSearchParams} from "react-router-dom";
import {Badge, Button, Card, Divider, Group, Text, TextInput, Title} from "@mantine/core";
import {DataTable} from "mantine-datatable";
import {usePagedList} from "../hooks/usePagedList.js";
import UserProfileCell from "../components/UserProfileCell.jsx";

/**
 * The users of every site. `?query=` is looked for from the start: it is what an editor's name among
 * the recent changes links here with, and until 2026-12-27 nothing read it.
 */
export default function AllUsersPage() {
    const navigate = useNavigate();
    const [searchParams] = useSearchParams();
    const list = usePagedList("/api/Admin/Users", "seq", searchParams.get("query") ?? "");

    return (
        <Card withBorder radius="md" padding="lg">
            <Group justify="space-between" mb="md">
                <Title order={3}>All Users</Title>
                <Badge color="blue" variant="light">{list.count} users</Badge>
            </Group>
            <Text size="sm" c="dimmed" mb="md">전체 사이트 기준 사용자 목록이며, 새로 가입한 순서로 시작합니다.</Text>
            <Divider mb="md"/>
            <Group mb="sm" align="end">
                <TextInput label="search" value={list.searchInput} onChange={(e) => list.setSearchInput(e.currentTarget.value)} placeholder="email, nickname, seq"/>
                <Button variant="light" onClick={list.lookFor}>검색</Button>
            </Group>
            <DataTable
                {...list.table}
                {...list.paging}
                withTableBorder striped highlightOnHover
                idAccessor="seq"
                columns={[
                    {accessor: "seq", title: "Seq", sortable: true},
                    {accessor: "profile", title: "Profile", render: (row) => <UserProfileCell user={row}/>},
                    {accessor: "email", title: "Email", sortable: true},
                    {accessor: "nickname", title: "Nickname", sortable: true},
                    {accessor: "created", title: "Created", sortable: true},
                    {accessor: "updated", title: "Updated", sortable: true},
                    {accessor: "visitCount", title: "Visits", sortable: true},
                    {accessor: "lastViewed", title: "Last Viewed", sortable: true, render: (row) => row.lastViewed ?? "-"},
                    {accessor: "action", title: "Action", render: (row) => <Button size="xs" variant="light" onClick={() => navigate(`/Admin/User/UserViewHistory?seq=${encodeURIComponent(row.seq)}`)}>열람 이력</Button>},
                ]}
                minHeight={380}
            />
            <Text size="xs" c="dimmed" mt="xs">Page {list.page} / {list.totalPages}</Text>
        </Card>
    );
}
