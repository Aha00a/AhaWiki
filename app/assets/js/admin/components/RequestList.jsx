import React, {useCallback, useEffect, useState} from "react";
import {Badge, Button, Card, Group, SegmentedControl, Text, Title} from "@mantine/core";
import {DataTable} from "mantine-datatable";
import {fetchJson, sendJson} from "../api.js";
import {formatDateTimeInClientTimezone} from "../utils.js";

const STATUS_FILTERS = ["Pending", "Approved", "Rejected", "Canceled", "All"];
const statusColors = {Pending: "yellow", Approved: "green", Rejected: "red", Canceled: "gray"};

/**
 * Who asks, by the name the database has now, which is what the response carries -- not whatever
 * their session still says.
 */
export const requesterName = (row) => row.userNickname ?? `#${row.user}`;

/**
 * Requests a person answers, and the answering of them. There are two such screens, for a new
 * nickname (NicknameRequestsPage) and for a wiki of one's own (SiteRequestsPage), and what is
 * different about them is what they give this:
 *
 *   url           the requests; `<url>/<seq>/approve` and `/reject` answer one
 *   questions     what is asked before an answer is sent: `approve` to be confirmed, `reject` for the
 *                 reason, each made of the request
 *   columns       what a request asks for, between who asks and how it stands
 *   moreColumns   what follows the time it was asked at
 *   whenAnswered  what a request already answered has where the others have the buttons
 */
export default function RequestList({title, url, questions, columns, moreColumns = [], whenAnswered = () => "-"}) {
    const [status, setStatus] = useState("Pending");
    const [rows, setRows] = useState([]);
    const [loading, setLoading] = useState(false);
    const [busySeq, setBusySeq] = useState(null);
    const [error, setError] = useState("");

    const load = useCallback(async () => {
        setLoading(true);
        setError("");
        try {
            const data = await fetchJson(`${url}?status=${encodeURIComponent(status)}`);
            setRows(Array.isArray(data) ? data : []);
        } catch (err) {
            setError(err.message || String(err));
            setRows([]);
        } finally {
            setLoading(false);
        }
    }, [url, status]);

    useEffect(() => { load(); }, [load]);

    const review = async (row, decision) => {
        // The reason is the whole point of a rejection, so a rejection without one is not
        // sent. Approval asks for confirmation because it does what was asked for: it renames
        // somebody, or makes a wiki.
        let body;
        if (decision === "reject") {
            const reason = window.prompt(questions.reject(row), "");
            if (reason === null || reason.trim() === "") return;
            body = {rejectReason: reason.trim()};
        } else if (!window.confirm(questions.approve(row))) {
            return;
        }

        setBusySeq(row.seq);
        setError("");
        try {
            await sendJson(`${url}/${encodeURIComponent(row.seq)}/${decision}`, "POST", body);
            await load();
        } catch (err) {
            setError(err.message || String(err));
        } finally {
            setBusySeq(null);
        }
    };

    // The e-mail address, which only a request for a wiki comes with, is the Google account that
    // becomes the wiki's administrator, so it is worth seeing before approving, and it is where the
    // answer goes afterwards.
    const requester = (row) => (
        <>
            {row.userNickname ? `${row.userNickname} (#${row.user})` : `#${row.user}`}
            {row.email ? <Text size="xs" c="dimmed">{row.email}</Text> : null}
        </>
    );

    const action = (row) => row.status !== "Pending" ? whenAnswered(row) : (
        <Group gap={6}>
            <Button size="xs" variant="light" color="green" loading={busySeq === row.seq} onClick={() => review(row, "approve")}>Approve</Button>
            <Button size="xs" variant="light" color="red" loading={busySeq === row.seq} onClick={() => review(row, "reject")}>Reject</Button>
        </Group>
    );

    return (
        <Card withBorder radius="md" padding="lg">
            <Group justify="space-between" mb="md">
                <Title order={3}>{title}</Title>
                <Badge color="grape" variant="light">{rows.length} rows</Badge>
            </Group>
            {error ? <Text c="red" size="sm" mb="md">{error}</Text> : null}
            <Group align="flex-end" mb="md">
                <SegmentedControl value={status} onChange={setStatus} data={STATUS_FILTERS}/>
                <Button variant="filled" loading={loading} onClick={load} leftSection={<i className="fas fa-sync-alt" aria-hidden="true"/>}>Refresh</Button>
            </Group>
            <DataTable
                withTableBorder
                striped
                highlightOnHover
                fetching={loading}
                records={rows}
                minHeight={360}
                idAccessor="seq"
                columns={[
                    {accessor: "seq", title: "ID", width: 80},
                    {accessor: "userNickname", title: "User", render: requester},
                    ...columns,
                    {accessor: "status", title: "Status", render: (row) => <Badge color={statusColors[row.status] ?? "gray"} variant="light">{row.status}</Badge>},
                    {accessor: "rejectReason", title: "Reason", render: (row) => row.rejectReason || "-"},
                    {accessor: "dateInserted", title: "Asked", render: (row) => formatDateTimeInClientTimezone(row.dateInserted)},
                    ...moreColumns,
                    {accessor: "action", title: "Action", render: action},
                ]}
            />
        </Card>
    );
}
