import React, {useEffect, useState} from "react";
import {useOutletContext} from "react-router-dom";
import {Anchor, Badge, Button, Code, Group, Modal, ScrollArea, Text, Title} from "@mantine/core";
import {DataTable} from "mantine-datatable";
import {fetchJson, logError, sendJson} from "../api.js";
import {formatDateTimeInClientTimezone} from "../utils.js";

// Deleted pages are kept until a site admin restores them or deletes them for good
// (PageTrashLogic). Nothing removes them on a schedule. An attachment deleted by itself is kept
// the same way, in the list under the pages' (AttachmentLogic.trashAlone).
export default function SiteDeletedPagesPage() {
    const {siteSeq} = useOutletContext();
    const [rows, setRows] = useState([]);
    const [files, setFiles] = useState([]);
    const [loading, setLoading] = useState(false);
    const [busySeq, setBusySeq] = useState(null);
    const [error, setError] = useState("");
    const [message, setMessage] = useState("");
    const [preview, setPreview] = useState(null);

    const base = `/api/Admin/Site/${siteSeq}/DeletedPages`;
    const filesBase = `/api/Admin/Site/${siteSeq}/DeletedAttachments`;
    // A page's row and a file's may have the same number: the button that is busy is told by both.
    const fileKey = (file) => `file ${file.seq}`;

    const load = async () => {
        setLoading(true);
        setError("");
        try {
            const [data, fileData] = await Promise.all([fetchJson(base), fetchJson(filesBase)]);
            setRows(Array.isArray(data) ? data : []);
            setFiles(Array.isArray(fileData) ? fileData : []);
        } catch (err) {
            logError("deletedPages:load", err);
            setError(String(err?.message ?? err));
        } finally {
            setLoading(false);
        }
    };

    useEffect(() => { if (siteSeq) load(); }, [siteSeq]);

    const act = async (busy, name, label, run) => {
        setBusySeq(busy);
        setError("");
        setMessage("");
        try {
            await run();
            setMessage(`${name}: ${label}`);
            await load();
        } catch (err) {
            logError("deletedPages:act", err);
            setError(`${name}: ${String(err?.message ?? err)}`);
        } finally {
            setBusySeq(null);
        }
    };

    const restore = (row) => act(row.seq, row.name, "되살렸습니다", () => sendJson(`${base}/${row.seq}/restore`, "POST"));

    const purge = (row) => {
        if (!window.confirm(`Delete "${row.name}" for good? Its ${row.revisionCount} revision(s) and ${row.attachmentCount} attachment(s) cannot be brought back.`)) return;
        return act(row.seq, row.name, "영구 삭제했습니다", () => sendJson(`${base}/${row.seq}`, "DELETE"));
    };

    const fileName = (file) => `${file.pageName} / ${file.originalFilename}`;

    const restoreFile = (file) => act(fileKey(file), fileName(file), "되살렸습니다", () => sendJson(`${filesBase}/${file.seq}/restore`, "POST"));

    const purgeFile = (file) => {
        if (!window.confirm(`Delete "${file.originalFilename}" of "${file.pageName}" for good? It cannot be brought back.`)) return;
        return act(fileKey(file), fileName(file), "영구 삭제했습니다", () => sendJson(`${filesBase}/${file.seq}`, "DELETE"));
    };

    const showContent = async (row) => {
        try {
            setPreview(await fetchJson(`${base}/${row.seq}`));
        } catch (err) {
            logError("deletedPages:preview", err);
            setError(String(err?.message ?? err));
        }
    };

    return (
        <>
            <Group justify="flex-end" mb="md">
                <Badge color="gray" variant="light">{rows.length} deleted</Badge>
            </Group>
            <Text size="sm" c="dimmed" mb="md">
                지운 페이지는 리비전과 첨부까지 여기 보관됩니다. 되살리면 같은 이름으로 모든 리비전과 첨부가 돌아오고, 같은 이름의 페이지가 이미 있으면 되살리지 않습니다. 영구 삭제는 되돌릴 수 없습니다.
            </Text>
            {error ? <Text c="red" size="sm" mb="sm">{error}</Text> : null}
            {message ? <Text c="teal" size="sm" mb="sm">{message}</Text> : null}
            <DataTable
                withTableBorder borderRadius="md" striped highlightOnHover
                fetching={loading}
                records={rows}
                idAccessor="seq"
                columns={[
                    {accessor: "name", title: "Page", render: (row) => <Button variant="subtle" size="compact-sm" onClick={() => showContent(row)}>{row.name}</Button>},
                    {accessor: "dateDeleted", title: "Deleted", render: (row) => formatDateTimeInClientTimezone(row.dateDeleted)},
                    {accessor: "deletedByNickname", title: "By", render: (row) => `${row.deletedByNickname ?? "-"}${row.viaApi ? " (API)" : ""}`},
                    {accessor: "revisionCount", title: "Revisions"},
                    {accessor: "attachmentCount", title: "Attachments"},
                    {accessor: "actions", title: "Actions", render: (row) => (
                        <Group gap="xs" wrap="nowrap">
                            <Button size="xs" variant="light" loading={busySeq === row.seq} onClick={() => restore(row)}>되살리기</Button>
                            <Button size="xs" variant="light" color="red" disabled={busySeq === row.seq} onClick={() => purge(row)}>영구 삭제</Button>
                        </Group>
                    )},
                ]}
                minHeight={160}
                noRecordsText="지운 페이지가 없습니다"
            />
            <Group justify="space-between" mt="xl" mb="md">
                <Title order={4}>Deleted Attachments</Title>
                <Badge color="gray" variant="light">{files.length} deleted</Badge>
            </Group>
            <Text size="sm" c="dimmed" mb="md">
                첨부 하나만 지운 것은 여기 보관됩니다. 페이지와 함께 지운 첨부는 위의 페이지에 딸려 있습니다. 되살리면 그 페이지의 첨부로 돌아오고, 그 페이지가 없으면 되살리지 않습니다. 보관 중인 파일은 글이 적고 있어도 그려지지 않습니다. 영구 삭제는 되돌릴 수 없습니다.
            </Text>
            <DataTable
                withTableBorder borderRadius="md" striped highlightOnHover
                fetching={loading}
                records={files}
                idAccessor="seq"
                columns={[
                    {accessor: "pageName", title: "Page"},
                    {accessor: "originalFilename", title: "File", render: (file) => file.url
                        ? <Anchor href={file.url} target="_blank" rel="noopener" size="sm">{file.originalFilename}</Anchor>
                        : file.originalFilename},
                    {accessor: "fileSize", title: "Bytes", render: (file) => Number(file.fileSize ?? 0).toLocaleString()},
                    {accessor: "dateDeleted", title: "Deleted", render: (file) => formatDateTimeInClientTimezone(file.dateDeleted)},
                    {accessor: "deletedByNickname", title: "By", render: (file) => file.deletedByNickname ?? "-"},
                    {accessor: "actions", title: "Actions", render: (file) => (
                        <Group gap="xs" wrap="nowrap">
                            <Button size="xs" variant="light" loading={busySeq === fileKey(file)} onClick={() => restoreFile(file)}>되살리기</Button>
                            <Button size="xs" variant="light" color="red" disabled={busySeq === fileKey(file)} onClick={() => purgeFile(file)}>영구 삭제</Button>
                        </Group>
                    )},
                ]}
                minHeight={160}
                noRecordsText="지운 첨부가 없습니다"
            />
            <Modal opened={preview !== null} onClose={() => setPreview(null)} title={preview ? `${preview.name} (r${preview.lastRevision})` : ""} size="xl">
                <ScrollArea h={480}>
                    <Code block>{preview?.content ?? ""}</Code>
                </ScrollArea>
            </Modal>
        </>
    );
}
