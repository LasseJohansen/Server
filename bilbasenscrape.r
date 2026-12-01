library(chromote)
Sys.setenv(CHROMOTE_CHROME = "/usr/bin/google-chrome")
library(rvest)
library(dplyr)
library(stringr)
library(DBI)
library(RMariaDB)

hent_tekst <- function(x, selector) {
  x |> html_element(selector) |> html_text2()
}

bilbasen_base <- "https://www.bilbasen.dk/brugt/bil/bmw/i4?fuel=3&includeengroscvr=true&includeleasing=false&make=bmw&model-bmw=i5&model-bmw=i7&model-bmw=i3&model-bmw=i8"

antalsiderbb <- 1
bilbasen_browser <- ChromoteSession$new()
biler_bilbasen <- data.frame()

scrapedato <- Sys.time()

for (side in 1:antalsiderbb) {
  bilbasen_browser$go_to(paste0(bilbasen_base, "&page=", side))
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
    
    forhandler <-  bil |>
      html_element('img[class*="Listing_dealerLogoCard__"]') |>
      html_attr("src") |>
      str_extract("(?<=info/).*?(?=\\.jpeg)")
    
    bil_data <- data.frame(
      maerke = toupper(word(overskrift, 1)),
      model = toupper(str_squish(overskrift)),
      pris = hent_tekst(bil, '[data-e2e="search-result-price"]'),
      registrering = egenskaber[1],
      kilometer = egenskaber[2],
      by = str_trim(lokation[1, 1]),
      region = str_trim(lokation[1, 2]),
      forhandler = bil |>
        html_element('img[class*="Listing_dealerLogoCard__"]') |>
        html_attr("src") |>
        str_extract("(?<=info/).*?(?=\\.jpeg)"),
      link = link,
      id = str_extract(link, "[0-9]+/?$") |> str_remove("/$")
    )
    
    biler_bilbasen <- bind_rows(biler_bilbasen, bil_data)
  }
}

bilbasen_browser$close()

if (nrow(biler_bilbasen) == 0) {
  stop("Scrapingen fandt ingen biler.")
}

biler_bilbasen <- biler_bilbasen |>
  distinct(id, .keep_all = TRUE)

write.csv2(biler_bilbasen, "bilbasen.csv", row.names = FALSE)

View(biler_bilbasen)

saveRDS(biler_bilbasen, "Bilbasen-Biler.rds")

forhandlere_bilbasen <- biler_bilbasen |>
  filter(!is.na(forhandler)) |>
  count(forhandler, region, name = "antal-biler-til-salg") |>
  rename(
    `Forhandler-id` = forhandler,
    Region = region
  ) |>
  arrange(desc(`antal-biler-til-salg`))

View(forhandlere_bilbasen)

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
  host = "51.20.88.33",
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
