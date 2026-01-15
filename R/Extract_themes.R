library(tidyverse)
library(stringr)
library(readr)
library(quanteda)
library(quanteda.textstats)
library(stopwords)
library(ggrepel)

dat_raw <- read_csv("data/miljodir_kunnskapsbehov_1_119.csv", show_col_types = FALSE)

# Keep the useful columns; drop the index column created during export
dat <- dat_raw %>%
  select(id, url, body)
dat

extract_title <- function(x) {
  # Title appears between these markers 
  m <- str_match(
    x,
    "Miljødirektoratets prioriterte kunnskapsbehov\\s+(.*?)\\s+Spesifisering"
  )
  m[,2]
}

extract_desc <- function(x) {
  # Keep everything after "Spesifisering" 
  out <- str_replace(x, "^.*?\\bSpesifisering\\b\\s*", "")
  str_squish(out)
}

dat <- dat %>%
  mutate(
    need_title = extract_title(body),
    need_text  = extract_desc(body)
  )


# Combine title + text for better signal
docs <- dat %>%
  mutate(doc = paste(need_title, need_text, sep = ". ")) %>%
  pull(doc)

corp <- corpus(docs, docnames = dat$id)

# Tokenisation
toks <- tokens(
  corp,
  remove_punct = TRUE,
  remove_numbers = TRUE,
  remove_symbols = TRUE
) %>%
  tokens_tolower()

# Stopwords: Norwegian + English (some entries can include English terms)
sw <- unique(c(stopwords("no"), stopwords("en")))
toks <- tokens_remove(toks, sw)

#toks <- tokens_ngrams(toks, n = 1:2) # Bigrams?? Might be better but need to adjust theme names

dfm_mat <- dfm(toks) %>%
  dfm_trim(min_termfreq = 3)          # trim rare terms to stabilise clustering

# TF–IDF weighting
dfm_tfidf <- dfm_tfidf(dfm_mat)


set.seed(1)

X <- as.matrix(dfm_tfidf)

# Try a small range of k values and inspect interpretability
k_candidates <- 6:12
within_ss <- map_dbl(k_candidates, ~ kmeans(X, centers = .x, nstart = 25)$tot.withinss)

tibble(k = k_candidates, tot_withinss = within_ss) %>%
  ggplot(aes(k, tot_withinss)) +
  geom_line() + geom_point() +
  labs(x = "Number of clusters (k)", y = "Total within-cluster sum of squares")

# Choose k 
k <- 8
km <- kmeans(X, centers = k, nstart = 50)

dat <- dat %>%
  mutate(theme_cluster = factor(km$cluster))

top_terms <- function(cluster_id, n = 12) {
  idx <- which(km$cluster == cluster_id)
  # Mean TF–IDF per term within cluster
  m <- colMeans(X[idx, , drop = FALSE])
  tibble(term = names(sort(m, decreasing = TRUE))[1:n],
         weight = sort(m, decreasing = TRUE)[1:n])
}

labels <- map_dfr(1:k, ~ top_terms(.x) %>% mutate(cluster = .x))

labels %>%
  group_by(cluster) %>%
  summarise(top_terms = paste(term, collapse = ", "), .groups = "drop") %>%
  arrange(cluster)


theme_lookup <- tibble(
  theme_cluster = factor(1:k),
  theme = c(
    "Invasive and anadromous species impacts",
    "Invasive species management and biodiversity impacts",
    "Management measures and policy instruments for biodiversity and climate",
    "Land-use impacts on terrestrial biodiversity",
    "Climate mitigation technologies (CCS and carbon removal)",
    "Circular economy, waste, and material flows",
    "Nature-based recreation and human well-being",
    "Acute pollution events and long-term environmental impacts"
  )
)

dat <- dat %>%
  left_join(theme_lookup, by = "theme_cluster")
dat


dat <- dat %>%
  mutate(text_lc = str_to_lower(paste(need_title, need_text))) %>%
  mutate(
    has_effect      = str_detect(text_lc, "\\beffekt|konsekvens|påvirk|respons\\b"),
    has_measures    = str_detect(text_lc, "\\btiltak|virkemiddel|regulering|forvaltning\\b"),
    has_tradeoffs   = str_detect(text_lc, "\\bavvei|trade[- ]?off|konflikt\\b"),
    has_costs       = str_detect(text_lc, "\\bkostnad|samfunnsøkonom|nytte|kost[- ]?nytte\\b"),
    has_barriers    = str_detect(text_lc, "\\bbarriere|hindring|implement|gjennomfør\\b"),
    is_descriptive  = str_detect(text_lc, "\\bkartlegging|kartlegg|arealstatistikk|status|tilstand\\b"),
    is_monitoring   = str_detect(text_lc, "\\bovervåk|monitor|metod|verktøy|data\\b")
  )

dat <- dat %>%
  mutate(
    synthesis_score =
      1L * has_effect +
      1L * has_measures +
      1L * has_tradeoffs +
      1L * has_costs +
      1L * has_barriers -
      1L * is_descriptive -   # descriptive pulls down readiness
      1L * is_monitoring,     # monitoring/method pulls down readiness
    synthesis_ready = case_when(
      synthesis_score >= 2 ~ "High",
      synthesis_score == 1 ~ "Moderate",
      TRUE ~ "Low"
    )
  )
theme_summary <- dat %>%
  count(theme, synthesis_ready) %>%
  group_by(theme) %>%
  mutate(prop = n / sum(n)) %>%
  ungroup()

theme_summary %>% arrange(theme, synthesis_ready)


# Order themes by share of High readiness (nice for readability)
theme_order <- dat %>%
  mutate(high = synthesis_ready == "High") %>%
  group_by(theme) %>%
  summarise(p_high = mean(high), .groups = "drop") %>%
  arrange(p_high) %>%
  pull(theme)

dat %>%
  mutate(
    theme = factor(theme, levels = theme_order),
    synthesis_ready = factor(synthesis_ready, levels = c("Low","Moderate","High"))
  ) %>%
  count(theme, synthesis_ready) %>%
  ggplot(aes(x = synthesis_ready, y = theme, size = n)) +
  geom_point(alpha = 0.85) +
  scale_size_continuous(name = "Count") +
  labs(
    x = "Synthesis readiness",
    y = NULL)+
    #title = "Synthesis readiness of environmental knowledge-need themes" ) +
  theme_minimal(base_size = 12)


ggsave(
  filename = "plots/Figure_1_synthesis_readiness_matrix.png",
  plot = last_plot(),
  width = 180,      # full-page width
  height = 130,     # adjust for number of themes
  units = "mm",
  dpi = 300,
  bg = "white"
)



id_theme_lookup <- dat %>%
  select(id, theme) %>%
  arrange(theme, id)

id_theme_lookup


## sensitivity of k

summarise_k <- function(k) {
  set.seed(1)
  km <- kmeans(X, centers = k, nstart = 50)
  dat_k <- dat %>%
    mutate(cluster = km$cluster)
  
  dat_k %>%
    summarise(
      k = k,
      prop_high = mean(synthesis_ready == "High")
    )
}

map_dfr(c(7, 8, 9), summarise_k)

table_s1 <- dat %>%
  transmute(
    id,
    title = need_title,
    url,
    theme,
    synthesis_readiness = synthesis_ready,
    synthesis_score = if ("synthesis_score" %in% names(dat)) synthesis_score else NA_integer_
  ) %>%
  arrange(theme, desc(synthesis_score), id)

write_csv(table_s1, "Table_S1_knowledge_needs_theme_readiness.csv")
