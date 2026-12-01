library(chromote)
library(rvest)
library(dplyr)
library(stringr)
library(DBI)
library(RMariaDB)

soegninger <- c(
  i4 = "https://www.bilbasen.dk/brugt/bil?free=i4&includeengroscvr=true&includeleasing=false",
  i5 = "https://www.bilbasen.dk/brugt/bil?free=i5&includeengroscvr=true&includeleasing=false"
)

antalsiderbb <- 1
bilbasen_browser <- ChromoteSession$new()
biler_bilbasen <- data.frame()

scrapedato <- Sys.time()

for (navn in names(soegninger)) {
  bilbasen_base <- soegninger[[navn]]
  
  for (side in seq_len(antalsiderbb)) {
    bilbasen_browser$go_to(
      paste0(bilbasen_base, "&page=", side)
    )
    Sys.sleep(4)
    
    html <- bilbasen_browser$Runtime$evaluate(
      "document.documentElement.outerHTML",
      returnByValue = TRUE
    )$result$value
    
    billiste <- read_html(html) |>
      html_elements(xpath = '//div[div[@data-e2e="search-result-make-model"]]')
    
    for (bil in billiste) {
      model_felt <- bil |>
        html_element('[data-e2e="search-result-make-model"]')
      
      overskrift <- hent_tekst(
        model_felt,
        '[data-e2e="listing-make-model"]'
      )
      
      egenskaber <- bil |>
        html_elements('[class*="Listing_properties__"] > div') |>
        html_text2()
      
      lokation <- hent_tekst(bil, '[class*="Listing_location__"]') |>
        str_split_fixed(",", 2)
      
      link <- bil |>
        html_element('a[href*="/brugt/bil/"]') |>
        html_attr("href")
      
      forhandler <- bil |>
        html_element('img[class*="Listing_dealerLogoCard__"]') |>
        html_attr("src") |>
        str_extract("(?<=info/).*?(?=\\.jpeg)")
      
      bil_data <- data.frame(
        soegning = navn,
        maerke = toupper(word(overskrift, 1)),
        model = toupper(str_squish(overskrift)),
        pris = hent_tekst(bil, '[data-e2e="search-result-price"]'),
        registrering = egenskaber[1],
        kilometer = egenskaber[2],
        by = str_trim(lokation[1, 1]),
        region = str_trim(lokation[1, 2]),
        forhandler = forhandler,
        link = link,
        id = str_extract(link, "[0-9]+/?$") |>
          str_remove("/$")
      )
      
      biler_bilbasen <- bind_rows(biler_bilbasen, bil_data)
    }
    
    message(
      "Søgning ", navn, ", side ", side, ": ",
      length(billiste), " opslag fundet."
    )
  }
}

bilbasen_browser$close()

if (nrow(biler_bilbasen) == 0) {
  stop("Søgningerne fandt ingen biler.")
}

# Vis antal fund fra hver søgning i terminalen/loggen.
print(biler_bilbasen |> count(soegning, name = "antal_fund"))

# Undgå at gemme samme bil to gange i samme kørsel.
biler_bilbasen <- biler_bilbasen |>
  distinct(id, .keep_all = TRUE)

# -------------------
# Gem scrapet i MySQL
# -------------------

biler <- biler_bilbasen |>
  mutate(
    carid = as.character(id),
    forhandlerid = na_if(trimws(as.character(forhandler)), "")
  ) |>
  filter(!is.na(carid), carid != "")

if (nrow(biler) == 0) {
  stop("Ingen biler med gyldigt ID at gemme.")
}

con <- dbConnect(
  RMariaDB::MariaDB(),
  host = "127.0.0.1",
  port = 3306,
  username = "remote",
  password = "root123@",
  dbname = "bilbasen_ola"
)

# Gem alle tre tabeller samlet. Ved fejl rulles indsættelserne tilbage.
tryCatch({
  dbWithTransaction(con, {
    # Opret de forhandlere, der endnu ikke findes i databasen.
    forhandlere <- biler |>
      filter(!is.na(forhandlerid)) |>
      distinct(forhandlerid) |>
      anti_join(
        dbGetQuery(con, "SELECT forhandlerid FROM forhandler"),
        by = "forhandlerid"
      )

    dbWriteTable(con, "forhandler", forhandlere,
                 append = TRUE, row.names = FALSE)

    # Opret de biler, der endnu ikke findes i databasen.
    biloplysninger <- biler |>
      select(carid, maerke, model, registrering, link, forhandlerid) |>
      anti_join(
        dbGetQuery(con, "SELECT carid FROM bil"),
        by = "carid"
      )

    dbWriteTable(con, "bil", biloplysninger,
                 append = TRUE, row.names = FALSE)

    # Find hver bils seneste observation til sammenkædning med den nye.
    forrige <- dbGetQuery(con, "
      SELECT carid, MAX(observationid) AS forrige_observationid
      FROM bilobservation
      GROUP BY carid
    ")


    
    observationer <- biler |>
      transmute(
        carid,
        scrapedate = scrapedato,
        pris = as.numeric(gsub("[^0-9]", "", as.character(pris))),
        kilometer = as.integer(gsub("[^0-9]", "", as.character(kilometer))),
        sold = FALSE
      ) |>
      left_join(forrige, by = "carid")
    
    dbWriteTable(
      con, "bilobservation", observationer,
      append = TRUE, row.names = FALSE
    )

  })

  message(nrow(observationer), " bilobservationer gemt i bilbasen_ola.")
}, finally = {
  dbDisconnect(con)
})
