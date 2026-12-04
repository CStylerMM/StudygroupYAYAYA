#OLA5 opgave 2 - Bilbasen scraper der kører af sig selv via cron på serveren
#den henter to lukkede søgninger og gemmer dem i bilbasen databasen fra OLA4
#kør i hånden (Mac Terminal, SSH'et ind): cd ~/serversjov/bilbasen && scrape_cron.R


#### starter med to lukkede søgninger####

#de to lukkede søgninger. navnet til venstre ender i kolonnen soegning i databasen
søgninger <- c(
  soegning_1 = "https://www.bilbasen.dk/brugt/bil/mercedes/ms-a-klasse?pricetype=Retail&sellertypes=dealer",
  soegning_2 = "https://bilbasen.dk/brugt/bil/mercedes/ms-cla-klasse?pricetype=Retail&sellertypes=dealer"
)

#vores egen log. sætter tidspunkt foran hver besked, så cron kan gemme det i en logfil
log_msg <- function(...) {
  cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "|", ..., "\n")
}


# Scrape #

# rvest læser html, stringr renser tekst, dplyr samler 
library(rvest)
library(stringr)
library(dplyr)

#hent_bil tager én kasse og laver den om til én række
hent_bil <- function(kasse) {
  link <- kasse %>%
    html_element("a[data-e2e='search-result-link']") %>%
    html_attr("href")
  model <- kasse %>%
    html_element("h3[data-e2e='listing-make-model']") %>%
    html_attr("data-e2e-value")
  #år og km står i samme boks, år først og km bagefter
  egenskaber <- kasse %>%
    html_elements("[class^='Listing_properties'] div") %>%
    html_text2()
  
  data.frame(
    #carid er tallet i slutningen af linket
    carid = as.integer(str_extract(link, "\\d+$")),
    link = link,
    model = model,
    #variant er hele navnet minus modellen
    variant = kasse %>%
      html_element("[data-e2e='search-result-make-model']") %>%
      html_text2() %>%
      str_remove(fixed(model)) %>%
      str_trim(),
    #pris: smid alt væk der ikke er tal
    pris = kasse %>%
      html_element("[data-e2e='search-result-price']") %>%
      html_text2() %>%
      str_remove_all("[^0-9]") %>%
      as.numeric(),
    år = as.numeric(str_extract(egenskaber[1], "\\d{4}$")),
    km = as.numeric(str_remove_all(egenskaber[2], "[^0-9]")),
    beskrivelse = kasse %>%
      html_element("[class^='Listing_description']") %>%
      html_text2(),
    sted = kasse %>%
      html_element("[class^='Listing_location']") %>%
      html_text2(),
    forhandlerlogo = kasse %>%
      html_element("img[alt='Forhandlerlogo']") %>%
      html_attr("src")
  )
}

#hent_side åbner en url i Chrome og giver os html'en tilbage
hent_side <- function(url) {
  b$go_to(url)
  #venter 5-8 sek så JavaScript når at loade, og vi ikke spammer Bilbasen
  Sys.sleep(sample(5:8, 1))
  html <- b$Runtime$evaluate("document.documentElement.outerHTML")$result$value
  read_html(html)
}

#scrape_søgning går alle sider i én søgning igennem
scrape_søgning <- function(navn, url) {
  forside <- hent_side(url)
  
  #"Viser: 123 biler" fortæller hvor mange biler der er. 30 biler pr side
  antal_biler <- forside %>%
    html_text2() %>%
    str_extract("Viser:\\s*[0-9.]+") %>%
    str_remove_all("[^0-9]") %>%
    as.numeric()
  antal_sider <- ceiling(antal_biler / 30)
  log_msg(navn, ":", antal_biler, "biler på", antal_sider, "sider")
  
  #side 1 har vi allerede, resten henter vi i loopet
  sider <- list(lapply(html_elements(forside, "article"), hent_bil) %>%
                  bind_rows())
  if (antal_sider > 1) {
    for (i in 2:antal_sider) {
      side <- hent_side(paste0(url, "&page=", i))
      sider[[i]] <- lapply(html_elements(side, "article"), hent_bil) %>%
        bind_rows()
    }
  }
  
  #samler siderne og fjerner dubletter og annoncer uden carid
  df_søgning <- bind_rows(sider) %>%
    distinct(carid, .keep_all = TRUE) %>%
    filter(!is.na(carid))
  df_søgning$soegning <- navn
  #fik vi under 90 % af bilerne, er der gået noget galt
  df_søgning$komplet <- nrow(df_søgning) >= 0.9 * antal_biler
  df_søgning
}


#### 2. Gem i databasen ####

#gem_søgning skriver én søgning ind i databasen
gem_søgning <- function(con, df_søgning, navn) {
  
  #mail og telefon fra salgsteksten, samme regex som OLA4
  df_søgning <- df_søgning %>%
    mutate(
      email = str_extract(beskrivelse, "\\S+@\\S+"),
      telefon = str_extract(beskrivelse, "(\\+45 ?)?\\b[2-9]\\d ?\\d{2} ?\\d{2} ?\\d{2}\\b") %>%
        str_remove_all("\\+45|\\s")
    )
  
  #forhandlere: samme logo og sted = samme forhandler
  df_forhandlere <- dbGetQuery(con, "SELECT forhandler_id, logo, sted FROM forhandler")
  df_nye_forh <- df_søgning %>%
    distinct(logo = forhandlerlogo, sted) %>%
    anti_join(df_forhandlere, by = c("logo", "sted"))
  #nye forhandlere får næste ledige id
  if (nrow(df_nye_forh) > 0) {
    start <- max(c(0, df_forhandlere$forhandler_id))
    df_nye_forh$forhandler_id <- start + seq_len(nrow(df_nye_forh))
    dbAppendTable(con, "forhandler", df_nye_forh[, c("forhandler_id", "logo", "sted")])
    df_forhandlere <- bind_rows(df_forhandlere, df_nye_forh)
  }
  df_søgning <- df_søgning %>%
    left_join(df_forhandlere, by = c("forhandlerlogo" = "logo", "sted"))
  
  #nye biler = dem databasen ikke kender endnu
  kendte <- dbGetQuery(con, "SELECT carid FROM biler")$carid
  df_nye <- df_søgning %>%
    filter(!carid %in% kendte)
  if (nrow(df_nye) > 0) {
    dbAppendTable(con, "biler", df_nye %>%
                    transmute(carid, forhandler_id, link, model, variant, år, km,
                              beskrivelse, email, telefon, sold = FALSE, soegning))
  }
  
  #biler fra OLA4 der også dukker op her, får søgningen sat på
  dbExecute(con, paste0("UPDATE biler SET soegning = '", navn,
                        "' WHERE soegning IS NULL AND carid IN (",
                        paste(df_søgning$carid, collapse = ","), ")"))
  
  #bil der er markeret solgt men dukker op igen, var ikke solgt alligevel
  dbExecute(con, paste0("UPDATE biler SET sold = FALSE WHERE sold = TRUE AND carid IN (",
                        paste(df_søgning$carid, collapse = ","), ")"))
  
  #priser: ny bil eller ny pris = ny række i pris. sådan får vi prishistorikken
  df_seneste <- dbGetQuery(con,
                           "SELECT p.carid, p.pris AS gammel_pris FROM pris p
     JOIN (SELECT carid, MAX(prisid) AS prisid FROM pris GROUP BY carid) s
     ON p.prisid = s.prisid")
  df_priser <- df_søgning %>%
    left_join(df_seneste, by = "carid") %>%
    filter(is.na(gammel_pris) | gammel_pris != pris)
  if (nrow(df_priser) > 0) {
    dbAppendTable(con, "pris", df_priser %>%
                    transmute(carid, pris, scrapedate = Sys.Date()))
  }
  ændrede <- sum(!is.na(df_priser$gammel_pris))
  
  #solgte = biler fra søgningen der ikke er der mere
  ## kun hvis scrapet var komplet, ellers markerer vi biler som solgt ved en fejl
  solgte <- 0
  if (all(df_søgning$komplet)) {
    i_db <- dbGetQuery(con, paste0("SELECT carid FROM biler WHERE sold = FALSE AND soegning = '",
                                   navn, "'"))$carid
    væk <- setdiff(i_db, df_søgning$carid)
    if (length(væk) > 0) {
      dbExecute(con, paste0("UPDATE biler SET sold = TRUE WHERE carid IN (",
                            paste(væk, collapse = ","), ")"))
    }
    solgte <- length(væk)
    status <- "ok"
  } else {
    status <- "ufuldstændig scrape, solgte ikke opdateret"
  }
  
  #én række i koersel pr søgning = logbog inde i databasen
  dbAppendTable(con, "koersel", data.frame(soegning = navn, antal_biler = nrow(df_søgning),
                                           nye = nrow(df_nye), aendrede = ændrede,
                                           solgte = solgte, status = status))
  log_msg(navn, ":", nrow(df_søgning), "biler,", nrow(df_nye), "nye,",
          ændrede, "ændrede,", solgte, "solgte -", status)
}


#### 3. Kørslen ####

log_msg("Start")

#tid til databasen. bruger og kode ligger i ~/.Renviron på serveren, aldrig på GitHub
library(DBI)
library(RMariaDB)
con <- dbConnect(MariaDB(), dbname = "bilbasen", host = "localhost",
                 user = Sys.getenv("BILBASEN_DB_USER"),
                 password = Sys.getenv("BILBASEN_DB_PASS"))

#tid til Chrome. chromote styrer Chrome uden skærm, fordi Bilbasen bygger siden med JavaScript
library(chromote)
b <- ChromoteSession$new()

#én søgning ad gangen. går den ene galt, kører den anden stadig
for (navn in names(søgninger)) {
  tryCatch({
    df_søgning <- scrape_søgning(navn, søgninger[[navn]])
    gem_søgning(con, df_søgning, navn)
  }, error = function(e) {
    log_msg("FEJL i", navn, ":", conditionMessage(e))
    dbAppendTable(con, "koersel", data.frame(soegning = navn, antal_biler = NA, nye = NA,
                                             aendrede = NA, solgte = NA,
                                             status = substr(paste("fejl:", conditionMessage(e)), 1, 255)))
  })
}

#rydder op efter os
b$close()
dbDisconnect(con)
log_msg("Slut")
