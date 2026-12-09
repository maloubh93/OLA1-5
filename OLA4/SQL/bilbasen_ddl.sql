-- DDL for databasen bilbasen (opgave 2.1)
-- Kør hele filen i DBeaver for at oprette databasen og de tre tabeller (uden data).

DROP DATABASE IF EXISTS bilbasen;
CREATE DATABASE bilbasen DEFAULT CHARACTER SET utf8mb4;
USE bilbasen;

-- Invariant data: forhandleren
CREATE TABLE forhandler (
  forhandler_id VARCHAR(36)  NOT NULL,
  navn          VARCHAR(100),
  adresse       VARCHAR(150),
  cvr           VARCHAR(12),
  annoncer      INT,
  PRIMARY KEY (forhandler_id)
);

-- Invariant data: bilen (sold = 1 hvis bilen er solgt, rækken slettes ikke)
CREATE TABLE bil (
  carid         VARCHAR(20) NOT NULL,
  forhandler_id VARCHAR(36),
  maerke        VARCHAR(20),
  bil_model     VARCHAR(100),
  rak_typ       VARCHAR(100),
  reg_aar       VARCHAR(10),
  km_koert      INT,
  detaljer      VARCHAR(100),
  beskrivelse   TEXT,
  lokation      VARCHAR(100),
  sold          TINYINT(1) DEFAULT 0,
  PRIMARY KEY (carid),
  FOREIGN KEY (forhandler_id) REFERENCES forhandler (forhandler_id)
);

-- Varierende data: prisen pr. dato (tidsserie). Én række pr. bil og scrapedate.
CREATE TABLE pris (
  pris_id    INT NOT NULL AUTO_INCREMENT,
  carid      VARCHAR(20) NOT NULL,
  pris       INT,
  scrapedate DATE,
  PRIMARY KEY (pris_id),
  FOREIGN KEY (carid) REFERENCES bil (carid)
);
