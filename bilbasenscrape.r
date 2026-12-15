# Indlæs nødvendige pakker
library(chromote)
library(rvest)
library(dplyr)
library(stringr)
library(DBI)
library(RMariaDB)

# Placering af Chrome på Ubuntu
Sys.setenv(CHROMOTE_CHROME = "/usr/bin/google-chrome")

logfil <- "bilbasen_scrape.log"

# Skriv tidspunkt og besked til logfilen
skriv_log <- function(...) {
  tidspunkt <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  tekst <- paste(..., collapse = "")
  cat("[", tidspunkt, "] ", tekst, "\n",
      sep = "", file = logfil, append = TRUE)
}

# Hent tekst fra et HTML element, eller returnér NA
hent_tekst <- function(x, selector) {
  element <- x |> html_element(selector)
  
  if (length(element) == 0 || is.na(element)) {
    return(NA_character_)
  }
  
  html_text2(element)
}

# Definér søgningerne på Bilbasen
soegninger <- c(
  i4 = "https://www.bilbasen.dk/brugt/bil/bmw/i4?includeengroscvr=true&includeleasing=false",
  i5 = "https://www.bilbasen.dk/brugt/bil/bmw/i5?includeengroscvr=true&includeleasing=false"
)

# Antal sider pr. søgning
antalsiderbb <- 1

koer_scrape <- function() {
  koersel_start <- Sys.time()
  browser <- NULL
  con <- NULL
  
  # Luk browser og databaseforbindelse, når funktionen afsluttes
  on.exit({
    if (!is.null(browser)) {
      try(browser$close(), silent = TRUE)
    }
    if (!is.null(con)) {
      try(dbDisconnect(con), silent = TRUE)
    }
  }, add = TRUE)
  
  skriv_log("START: Bilbasen-scrape begyndt.")
  
  browser <- ChromoteSession$new()
  biler_bilbasen <- data.frame()
  
  # Gennemgå hver søgning og dens sider
  for (navn in names(soegninger)) {
    antal_fund <- 0L
    
    for (side in seq_len(antalsiderbb)) {
      browser$go_to(paste0(soegninger[[navn]], "&page=", side))
      Sys.sleep(4)
      
      # Hent HTML fra den indlæste side
      html <- browser$Runtime$evaluate(
        "document.documentElement.outerHTML",
        returnByValue = TRUE
      )$result$value
      
      # Find bilannoncerne med XPath
      billiste <- read_html(html) |>
        html_elements(
          xpath = '//div[div[@data-e2e="search-result-make-model"]]'
        )
      
      antal_fund <- antal_fund + length(billiste)
      
      # Udtræk oplysninger fra hver annonce
      for (bil in billiste) {
        model_felt <- bil |>
          html_element('[data-e2e="search-result-make-model"]')
        
        overskrift <- hent_tekst(
          model_felt,
          '[data-e2e="listing-make-model"]'
        )
        
        # Hent registrering og kilometerstand
        egenskaber <- bil |>
          html_elements('[class*="Listing_properties__"] > div') |>
          html_text2()
        
        registrering <- if (length(egenskaber) >= 1) {
          egenskaber[1]
        } else {
          NA_character_
        }
        
        kilometer <- if (length(egenskaber) >= 2) {
          egenskaber[2]
        } else {
          NA_character_
        }
        
        # Hent og opdel lokationen
        lokationstekst <- hent_tekst(
          bil,
          '[class*="Listing_location__"]'
        )
        
        lokation <- str_split_fixed(
          ifelse(is.na(lokationstekst), "", lokationstekst),
          ",",
          2
        )
        
        # Hent annoncens link
        link <- bil |>
          html_element('a[href*="/brugt/bil/"]') |>
          html_attr("href")
        
        # Udtræk forhandlerens identifikator fra logoets URL
        forhandler <- bil |>
          html_element('img[class*="Listing_dealerLogoCard__"]') |>
          html_attr("src") |>
          str_extract("(?<=info/).*?(?=\\.jpeg)")
        
        # Saml annoncens oplysninger i en dataframe
        bil_data <- data.frame(
          soegning = navn,
          maerke = toupper(word(overskrift, 1)),
          model = toupper(str_squish(overskrift)),
          pris = hent_tekst(
            bil,
            '[data-e2e="search-result-price"]'
          ),
          registrering = registrering,
          kilometer = kilometer,
          by = str_trim(lokation[1, 1]),
          region = str_trim(lokation[1, 2]),
          forhandler = forhandler,
          link = link,
          id = str_extract(link, "[0-9]+/?$") |>
            str_remove("/$"),
          stringsAsFactors = FALSE
        )
        
        biler_bilbasen <- bind_rows(biler_bilbasen, bil_data)
      }
    }
    
    # Log antal fund og stop ved tom søgning
    skriv_log(
      "Søgning ", navn, ": ", antal_fund,
      " opslag fundet på ", antalsiderbb, " side(r)."
    )
    
    if (antal_fund == 0) {
      stop("Søgningen ", navn, " fandt ingen biler.")
    }
  }
  
  if (nrow(biler_bilbasen) == 0) {
    stop("Ingen biler blev fundet.")
  }
  
  # Saml søgningsnavne, hvis samme bil findes i flere søgninger
  soegning_pr_bil <- biler_bilbasen |>
    filter(!is.na(id), id != "") |>
    group_by(id) |>
    summarise(
      soegning = paste(sort(unique(soegning)), collapse = ","),
      .groups = "drop"
    )
  
  # Fjern dubletter og tilføj de samlede søgningsnavne
  biler_bilbasen <- biler_bilbasen |>
    filter(!is.na(id), id != "") |>
    distinct(id, .keep_all = TRUE) |>
    select(-soegning) |>
    left_join(soegning_pr_bil, by = "id")
  
  # Klargør bilernes ID'er til databasen
  biler <- biler_bilbasen |>
    mutate(
      carid = as.character(id),
      forhandlerid = na_if(trimws(as.character(forhandler)), "")
    ) |>
    filter(!is.na(carid), carid != "")
  
  if (nrow(biler) == 0) {
    stop("Ingen biler med gyldigt Bilbasen-ID.")
  }
  
  # Opret forbindelse til MySQL på serveren
  con <- dbConnect(
    RMariaDB::MariaDB(),
    host = "127.0.0.1",
    port = 3306,
    username = "remote",
    password = "root123@",
    dbname = "bilbasen_ola"
  )
  
  # Kontrollér, at de nødvendige kolonner findes
  felter <- dbListFields(con, "bilobservation")
  
  paakraevne_felter = c(
    "carid", "scrapedate", "pris", "kilometer",
    "sold", "soegning"
  )
  
  mangler <- setdiff(paakraevne_felter, felter)
  
  if (length(mangler) > 0) {
    stop(
      "Kolonner mangler i bilobservation: ",
      paste(mangler, collapse = ", "),
      ". Kør ALTER TABLE-kommandoen først."
    )
  }
  
  skriv_log(
    "MySQL-forbindelse OK. ", nrow(biler),
    " unikke biler skal gemmes."
  )
  
  # Saml databaseændringerne i én transaktion
  dbWithTransaction(con, {
    
    # Find nye forhandlere, der ikke allerede findes i SQL
    forhandlere <- biler |>
      filter(!is.na(forhandlerid)) |>
      distinct(forhandlerid) |>
      anti_join(
        dbGetQuery(con, "SELECT forhandlerid FROM forhandler"),
        by = "forhandlerid"
      )
    
    if (nrow(forhandlere) > 0) {
      dbWriteTable(
        con, "forhandler", forhandlere,
        append = TRUE, row.names = FALSE
      )
    }
    
    # Find nye biler ud fra carid
    biloplysninger <- biler |>
      select(
        carid, maerke, model, registrering,
        link, forhandlerid
      ) |>
      anti_join(
        dbGetQuery(con, "SELECT carid FROM bil"),
        by = "carid"
      )
    
    if (nrow(biloplysninger) > 0) {
      dbWriteTable(
        con, "bil", biloplysninger,
        append = TRUE, row.names = FALSE
      )
    }
    
    # Klargør observationer med tidspunkt, pris og kilometer
    observationer <- biler |>
      transmute(
        carid,
        scrapedate = koersel_start,
        
        # Fjern alle tegn undtagen cifre og omdan til tal
        pris = as.numeric(
          gsub("[^0-9]", "", as.character(pris))
        ),
        kilometer = as.integer(
          gsub("[^0-9]", "", as.character(kilometer))
        ),
        sold = FALSE,
        soegning
      )
    
    # Tilføj nye observationer og bevar tidligere observationer
    dbWriteTable(
      con, "bilobservation", observationer,
      append = TRUE, row.names = FALSE
    )
  })
  
  # Log resultatet efter gennemført transaktion
  skriv_log(
    "SUCCES: ", nrow(observationer),
    " bilobservationer gemt i bilbasen_ola."
  )
  
  message(
    "SUCCES: ", nrow(observationer),
    " bilobservationer gemt i bilbasen_ola."
  )
}

# Kør scriptet og log eventuelle fejl
tryCatch(
  koer_scrape(),
  error = function(e) {
    skriv_log("FEJL: ", conditionMessage(e))
    message("FEJL: ", conditionMessage(e))
    stop(e)
  }
)