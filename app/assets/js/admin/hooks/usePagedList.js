import {useCallback, useEffect, useRef, useState} from "react";
import {fetchJson, logError, pagedParams, unwrapPaged} from "../api.js";
import {PAGE_SIZE} from "../constants.js";
import {sortIcons} from "../../component/commonWidgets.jsx";

/**
 * A long list the server sends a page at a time, and what is asked of it: which page, the words
 * looked for, the order. `url` is the list, with what holds for all of it (`?siteSeq=1`). Another
 * `url` is another list, and is asked for from its first page, the greatest `sortBy` first, with
 * `search` looked for.
 *
 * Users, AccessLog, Crawler Cache and a site's Page are such lists. Until 2026-12-27 each kept all
 * of this for itself, and they had come apart. On Users and AccessLog the words typed went along
 * when a page was turned, before anybody had asked to look for them. And a site's AccessLog, opened
 * from the one of all sites, came with none of what the other had been asked, under a field and a
 * heading that still said it had.
 */
export function usePagedList(url, sortBy, search = "") {
    const first = {url, page: 1, search, sortBy, sortOrder: "desc"};
    const [asked, setAsked] = useState(first);
    const [searchInput, setSearchInput] = useState(search);
    const [{rows, count}, setAnswer] = useState({rows: [], count: 0});
    const last = useRef(first);

    // `change`: what is asked otherwise than before; nothing, to ask for the same again.
    const ask = useCallback(async (change) => {
        const asking = {...last.current, ...change};
        last.current = asking;
        setAsked(asking);
        try {
            const {url: list, ...what} = asking;
            const answer = unwrapPaged(await fetchJson(`${list}${list.includes("?") ? "&" : "?"}${pagedParams({pageSize: PAGE_SIZE, ...what})}`));
            // A slow answer may come after the next question, and is not the answer to that.
            if (last.current === asking) setAnswer(answer);
        } catch (err) {
            logError("list:load:error", asking.url, err);
        }
    }, []);

    useEffect(() => { setSearchInput(search); ask(first); }, [url, sortBy, search]);

    const totalPages = Math.max(1, Math.ceil(count / PAGE_SIZE));
    const page = Math.min(asked.page, totalPages);
    const turnTo = (nextPage) => ask({page: nextPage});

    return {
        rows, count, page, totalPages, turnTo,
        searchInput, setSearchInput,
        lookFor: () => ask({page: 1, search: searchInput}),
        reload: () => ask({}),
        // For the DataTable that shows it: the rows under headings that order them,
        table: {
            records: rows,
            sortIcons,
            sortStatus: {columnAccessor: asked.sortBy, direction: asked.sortOrder},
            onSortStatusChange: ({columnAccessor, direction}) => ask({page: 1, sortBy: columnAccessor, sortOrder: direction ?? "desc"}),
        },
        // and the pages, under it.
        paging: {
            totalRecords: count,
            recordsPerPage: PAGE_SIZE,
            page,
            onPageChange: turnTo,
            paginationText: ({from, to, totalRecords}) => `${from}-${to} / ${totalRecords}`,
        },
    };
}
