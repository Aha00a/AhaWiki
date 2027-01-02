import { test } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';

// A page's name is its key, and every table that holds one has to be thought of when a page is
// renamed. Twice on 2027-01-02 one had not been: the rules of who may read a page stayed under
// its old name (Permission), and a page the owner alone could read was anyone's for 67 seconds;
// and its attachments stayed there too (Attachment), so a renamed page had lost its pictures.
// Each was found by reading schema/schema.sql for what else holds a name, after the fact.
//
// So every table is here, with what a rename does about it, and a table that is not fails this
// test: whoever adds one says whether it holds a page's name. What it cannot see is a column
// added to a table that is already here; the list is read then by whoever reads the evolution.

const root = join(dirname(fileURLToPath(import.meta.url)), '..');

/** What PageLogic.rename does about each table that holds a page's name. */
const holdsAPageName = {
    Page: 'every revision goes to the new name (Page.rename)',
    PageMeta: 'deleted, and written again when both names are calculated after the commit',
    CalculatedLink: 'deleted and calculated again, as PageMeta',
    CalculatedSchemaOrg: 'deleted and calculated again, as PageMeta',
    CalculatedTermFrequency: 'deleted and calculated again, as PageMeta',
    CalculatedTermFrequencyNorm: 'deleted with CalculatedTermFrequency, and calculated again',
    CalculatedCosineSimilarity: 'deleted and calculated again, as PageMeta',
    Permission: "the rules written for the page's own name are copied to the new one (PageLogic.rename)",
    Attachment: 'the rows go to the new name with their files (AttachmentLogic.moveWithPage)',
    PictureSize: "holds an attachment's key, which has the page's name in it: moved with the file (PictureSize.moved)",
    DeletedPage: 'a page that was deleted keeps the name it had: nothing to do',
    UserViewHistory: 'what a user read and when, under the name it had then: history, left as it is',
    AccessLog: 'the address that was asked for: history, left as it is',
    Referral: 'the address a visitor landed on: history, left as it is',
};

/** Why each other table holds none. */
const holdsNone = {
    CacheCrawler: "another site's page, by its address",
    CalculatedTerm: 'a word',
    Config: "a site's settings",
    DeletedPageRevision: "a deleted page's revisions, by the number of its DeletedPage row",
    GeocodeCache: 'a postal address',
    IpDeny: 'an address on the network',
    Site: 'a site',
    SiteAdmin: 'a site and a user',
    SiteDomain: 'a site and a host',
    SiteRequest: 'a site that was asked for',
    User: 'a user',
    UserApiKey: "a key and the name its user gave it",
    UserEmail: 'a user',
    UserNicknameChangeRequest: 'a user',
    UserNicknameHistory: 'a user',
    play_evolutions: "the database's own history",
};

test("every table says whether it holds a page's name, and what a rename does about it", () => {
    const schema = readFileSync(join(root, 'schema', 'schema.sql'), 'utf8');
    const tables = [...schema.matchAll(/^CREATE TABLE `(\w+)`/gm)].map(match => match[1]).sort();
    assert.ok(tables.length > 20, 'schema/schema.sql was not read as tables');

    const listed = [...Object.keys(holdsAPageName), ...Object.keys(holdsNone)].sort();
    assert.deepEqual(
        tables.filter(table => !listed.includes(table)), [],
        "a new table: add it to holdsAPageName with what PageLogic.rename does about it, or to holdsNone (wiki page Dev Page, «이름을 쥔 표»)",
    );
    assert.deepEqual(listed.filter(table => !tables.includes(table)), [], 'a table that is gone: take it off the list');
    assert.deepEqual(Object.keys(holdsAPageName).filter(table => table in holdsNone), [], 'a table is on both lists');
});
