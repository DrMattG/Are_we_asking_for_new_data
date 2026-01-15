# Scrape the data from the web pages

library(chromote)
library(rvest)
library(dplyr)
library(purrr)
library(stringr)
library(tibble)
library(glue)

scrape_one <- function(id) {
  url <- glue(
    "https://www.miljodirektoratet.no/tjenester/kunnskapsbehov/kunnskapsbehov-informasjon/?id={id}"
  )
  
  b <- ChromoteSession$new()
  b$Page$navigate(url)
  b$Page$loadEventFired()
  Sys.sleep(3)  # allow JS to populate content
  
  html <- b$Runtime$evaluate(
    "document.documentElement.outerHTML"
  )$result$value
  
  b$close()
  
  page <- read_html(html)
  
  title <- page |> html_element("h1") |> html_text2()
  
  body <- page |>
    html_elements("main, article, .content, .richtext") |>
    html_text2() |>
    paste(collapse = "\n") |>
    str_squish()
  
  tibble(
    id = id,
    url = url,
    title = title,
    body = body
  )
}

dat <- map_dfr(1:119, scrape_one)


write.csv(dat, "data/miljodir_kunnskapsbehov_1_119.csv")
