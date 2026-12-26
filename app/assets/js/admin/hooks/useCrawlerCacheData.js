import {useState} from "react";
import {sendForm, sendJson} from "../api.js";
import {usePagedList} from "./usePagedList.js";

export function useCrawlerCacheData() {
    const list = usePagedList("/api/Admin/CrawlerCache", "id");
    const [refreshingUrl, setRefreshingUrl] = useState("");
    const [deletingUrl, setDeletingUrl] = useState("");

    const refreshCrawlerCache = async (url) => {
        setRefreshingUrl(url);
        try {
            await sendForm("/api/Admin/CrawlerCache/Refresh", "POST", {url});
            await list.reload();
        } finally {
            setRefreshingUrl("");
        }
    };

    const deleteCrawlerCache = async (url) => {
        setDeletingUrl(url);
        try {
            await sendJson(`/api/Admin/CrawlerCache?url=${encodeURIComponent(url)}`, "DELETE");
            await list.reload();
        } finally {
            setDeletingUrl("");
        }
    };

    return {list, refreshingUrl, deletingUrl, refreshCrawlerCache, deleteCrawlerCache};
}
