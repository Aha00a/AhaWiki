import React from "react";
import {Button} from "@mantine/core";
import RequestList, {requesterName} from "../components/RequestList.jsx";
import {siteRequestMailto} from "../siteRequestMail.js";

// The app sends nothing to the requester. This opens the owner's own mail program with the letter
// written (siteRequestMail.js).
const letter = (row) => {
    const mailto = siteRequestMailto(row);
    return mailto
        ? <Button component="a" href={mailto} size="xs" variant="light" title={`Write to ${row.email}`} leftSection={<i className="fas fa-envelope" aria-hidden="true"/>}>Email</Button>
        : "-";
};

export default function SiteRequestsPage() {
    return (
        <RequestList
            title="Site Requests"
            url="/api/Admin/SiteRequests"
            questions={{
                approve: (row) => `Create ${row.domain} for ${requesterName(row)}?`,
                reject: (row) => `Why is ${row.domain} rejected?`,
            }}
            columns={[
                {accessor: "name", title: "Name"},
                {accessor: "domain", title: "Address"},
                {accessor: "isPublic", title: "Reading", render: (row) => row.isPublic ? "Public" : "Private"},
                {accessor: "purpose", title: "Purpose"},
            ]}
            whenAnswered={letter}
        />
    );
}
