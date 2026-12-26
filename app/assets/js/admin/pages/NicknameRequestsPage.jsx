import React from "react";
import RequestList, {requesterName} from "../components/RequestList.jsx";
import {formatDateTimeInClientTimezone} from "../utils.js";

export default function NicknameRequestsPage() {
    return (
        <RequestList
            title="Nickname Requests"
            url="/api/Admin/NicknameRequests"
            questions={{
                approve: (row) => `Rename ${requesterName(row)} to "${row.requestedNickname}"?`,
                reject: (row) => `Why is "${row.requestedNickname}" rejected?`,
            }}
            columns={[{accessor: "requestedNickname", title: "Requested"}]}
            moreColumns={[{accessor: "dateReviewed", title: "Answered", render: (row) => formatDateTimeInClientTimezone(row.dateReviewed)}]}
        />
    );
}
