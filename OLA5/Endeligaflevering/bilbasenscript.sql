-- Udvider bilbasen-databasen fra OLA4, så den kan bruges til automatiske kørsler.
-- sudo mysql < bilbasenscript.sql
USE bilbasen;

-- Hvilken lukket søgning bilen kom fra. OLA4-bilerne får NULL og røres ikke af kørslerne.
ALTER TABLE biler ADD COLUMN soegning VARCHAR(50) NULL;

-- Præcist tidspunkt for hver pris, så man kan se forskel på to kørsler samme dag.
ALTER TABLE pris ADD COLUMN scrapetime DATETIME DEFAULT CURRENT_TIMESTAMP;

-- Én række pr. kørsel pr. søgning = logbog i databasen.
CREATE TABLE IF NOT EXISTS koersel (
  koersel_id   INT AUTO_INCREMENT PRIMARY KEY,
  starttid     DATETIME DEFAULT CURRENT_TIMESTAMP,
  soegning     VARCHAR(50),
  antal_biler  INT,       -- biler fundet i søgningen
  nye          INT,       -- biler der ikke fandtes før
  aendrede     INT,       -- biler med ny pris
  solgte       INT,       -- biler der er væk fra søgningen
  status       VARCHAR(255)
);