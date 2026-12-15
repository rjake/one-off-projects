# Workspace ----
library(glue)
library(tidyverse)
library(rvest)
setwd(dirname(.rs.api.getSourceEditorContext()$path))

mp_areas <-
  list(
    KY = 105868674,
    MD = 106029417,
    NC = 105873282,
    SC = 107638915,
    TN = 105887760,
    VA = 105852400,
    WV = 105855459
  )


area_name <- 'SC'
area_id <- mp_areas[area_name]

output_folder <- file.path("areas", area_name)
output_raw_routes <- glue("{output_folder}/all_routes.csv")
output_descriptions <- glue("{output_folder}/scrape_descriptions.csv")
dir.create(glue("{output_folder}/raw/"), recursive = TRUE, showWarnings = FALSE)

mp_grades <- 
  read_csv("grade-lookup.csv") |> 
  mutate(
    file = glue("{type}-{grade}") |> str_replace("\\.", "")
  )



make_url <- function(
    type = "rock",
    selected_ids = NULL,
    min_rock = "1800",
    max_rock = "2800",
    min_boulder = "20000",
    max_boulder = "20350",
    min_aid = "70000",
    max_aid = "75260",
    min_ice = "30000",
    max_ice = "38500",
    min_mixed = "50000",
    max_mixed = "65050",
    is_trad_climb = NULL,
    is_sport_climb = NULL,
    is_top_rope = NULL,
    stars = 0,
    pitches = 0,
    sort1 = "popularity+desc",
    sort2 = "rating",
    export = TRUE
  ) {
  query_args <- list(
    selectedIds = selected_ids,
    type = type,
    diffMinrock = min_rock,
    diffMinboulder = min_boulder,
    diffMinaid = min_aid,
    diffMinice = min_ice,
    diffMinmixed = min_mixed,
    diffMaxrock = max_rock,
    diffMaxboulder = max_boulder,
    diffMaxaid = max_aid,
    diffMaxice = max_ice,
    diffMaxmixed = max_mixed,
    is_trad_climb = is_trad_climb,
    is_sport_climb = is_sport_climb,
    is_top_rope = is_top_rope,
    stars = stars,
    pitches = pitches,
    sort1 = sort1,
    sort2 = sort2
  ) |>
    purrr::compact()

  base_url <- "https://www.mountainproject.com/route-finder"

  if (export) {
    base_url <- paste0(base_url, "-export")
  }

  query_string <- paste0(names(query_args), "=", unlist(query_args)) |>
    paste(collapse = "&")

  paste0(base_url, "?", query_string)
}

make_url(type = "boulder", min_boulder = "20000", max_boulder = "20350", export = FALSE) |> paste0("&selectedIds=", area_id)

## url_list ----
url_list <-
  list(
    boulder_1 = make_url(type = "boulder", min_boulder = "20000", max_boulder = "20250"),
    boulder_2 = make_url(type = "boulder", min_boulder = "20250", max_boulder = "21700"),
    boulder_3 = make_url(type = "boulder", min_boulder = "20350", max_boulder = "21700"),
    sport_1 = make_url(is_sport_climb = 1, max_rock = "2500"),
    sport_2 = make_url(is_sport_climb = 1, min_rock = "2600"),
    toprope = make_url(is_top_rope = 1),
    trad_1 = make_url(is_trad_climb = 1, max_rock = "2500"),
    trad_2 = make_url(is_trad_climb = 1, min_rock = "2600", max_rock = "3500"),
    trad_3 = make_url(is_trad_climb = 1, min_rock = "4600")
  ) |>
  purrr::map(
    ~ paste0(.x, "&selectedIds=", area_id)
  )


download_data <- function(url, file_id) {
  raw_data <- read_csv(url)

  df <-
    raw_data |>
    janitor::clean_names() |>
    select(-your_stars) |>
    rename(
      x = area_longitude,
      y = area_latitude
    )
  
  #print(glue("{output_folder}/raw_{file_id}.csv"))
  write_csv(df, glue("{output_folder}/raw/{file_id}.csv"))
}


# Get data ----
if (!file.exists(output_raw_routes)) {
  walk(
    .x = seq_along(url_list),
    ~download_data(
      url = url_list[[.x]],
      file_id = names(url_list[.x])
    ),
    .progress = TRUE
  )
}

# Clean data ----
raw_routes <-
  file.path(output_folder, "raw") |> 
  list.files(full.names = TRUE) |> 
  map(
    ~read_csv(.x, id = "url_query") |> mutate_all(as.character),
    .progress = TRUE
  )

final_routes <-
  list_rbind(raw_routes) |> 
  select(-url_query) |> 
  distinct() |> 
  mutate(
    .before = everything(),
    route_id = str_extract(url, "\\d{5,}")
  )

# remove dupes of items that are are in multiple files (ex. TR + Sport)
final_routes |> write_csv(output_raw_routes)

# Download Descriptions ----
all_routes <- read_csv(output_raw_routes)

scrape_mp <- function(route_url) {
  file_exists <- file.exists(output_descriptions)
  # route_url <- all_routes$url[1]
  url_nodes <-
    route_url |>  
    read_html() |>  
    html_nodes("div.mt-2") |>  
    html_text()
  
  deets <-
    url_nodes |> 
    str_replace_all("^(\\s*)", "") |> 
    str_replace_all("(\\s*)$", "") |> 
    str_replace_all("(\\s*\\n\\s*)", "`") |> 
    trimws()
  
  df <-
    tibble(
      route_id = str_extract(route_url, "\\d{5,}"),
      info = deets
    ) |> 
    separate_wider_delim(
      info,
      delim = "`",
      names = c("field", "value"),
      too_few = "align_start",
      too_many = "drop",
      cols_remove = FALSE
    )
  
  write_csv(
    df,
    output_descriptions,
    append = file_exists
  )
}

if (FALSE) { 
  glue(
    n = nrow(all_routes),
    "{n} rouws, ~{0.4 * nrow(all_routes) / 60} mins"
  )
  
  walk(
    all_routes$url,
    possibly({
      Sys.sleep(0.2)
      ~scrape_mp(.x)
    }),
    .progress = TRUE
  )
}
