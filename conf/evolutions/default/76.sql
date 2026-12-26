# --- !Ups

# How large each picture of a #!Schema block is, asked once of the address it is at. The picture is
# on somebody else's server and comes after the page has been drawn, so without this the page keeps
# no room for it, and what is under a film's poster went down some 360px when it came.
# (models.tables.PictureSize, ServicePictureSize, InterpreterSchema.)
#
# A row is also the question. Calculating a page puts its pictures here, and those with no dateAsked
# are asked within minutes. width and height stay NULL for a picture whose file does not say, or
# that is not there.
CREATE TABLE PictureSize
(
    url       VARCHAR(512) NOT NULL,
    width     INT          DEFAULT NULL,
    height    INT          DEFAULT NULL,
    dateAsked DATETIME     DEFAULT NULL,
    PRIMARY KEY (url)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_bin;

# The pictures of the pages there are. A page is calculated only when it is saved or read, so without
# this a page nobody has read since would move once more under the first reader.
INSERT INTO PictureSize (url)
SELECT DISTINCT m.image
  FROM PageMeta m
  JOIN CalculatedSchemaOrg c ON c.site = m.site AND c.page = m.name
 WHERE m.image LIKE 'https://%' OR m.image LIKE 'http://%';

# --- !Downs

DROP TABLE PictureSize;
