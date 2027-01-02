# --- !Ups

# Who deleted an attachment that was deleted by itself and is kept (AttachmentLogic.trashAlone). A
# site admin who is about to restore one, or to delete it for good, sees it beside the file, as the
# list of deleted pages has had it from the start (DeletedPage.deletedBy). A page's delete does not
# fill it: those attachments are the page's, and the page's row says who.
#
# NULL for a file deleted before this column was, and for one deleted by a visitor who was not
# logged in on a site that lets one.
ALTER TABLE Attachment
    ADD COLUMN deletedBy INT DEFAULT NULL,
    ADD KEY Attachment_User_deletedBy_fk (deletedBy),
    ADD CONSTRAINT Attachment_User_deletedBy_fk FOREIGN KEY (deletedBy) REFERENCES `User` (seq);

# --- !Downs

ALTER TABLE Attachment
    DROP FOREIGN KEY Attachment_User_deletedBy_fk,
    DROP KEY Attachment_User_deletedBy_fk,
    DROP COLUMN deletedBy;
