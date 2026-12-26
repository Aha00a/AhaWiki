/** How many rows of a long list are shown at a time (hooks/usePagedList.js). */
export const PAGE_SIZE = 20;

// The permission targetType / actorType / action vocabularies used to be listed here. They
// are Permission's enumerations, and the copy drifted from them — Rename went missing and
// Upload and Delete were off by one step each. GET /api/Admin/Site/:seq/Permissions serves
// them alongside the rows now.
