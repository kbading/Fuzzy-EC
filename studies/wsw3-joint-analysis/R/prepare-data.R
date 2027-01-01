
project_root <- rprojroot::find_rstudio_root_file()

data <- list(
  main = readRDS(file.path(project_root, "studies", "wsw3-main", "data", "data.rds"))
  , pilot2 = readRDS(file.path(project_root, "studies", "wsw3-p2", "data", "data.rds"))          
)

mpt_data_hierarchical <- Map(
  x = data
  , nm = names(data)
  , f = function(x, nm) {
    x$rating$sid <- paste0(nm, "_", x$rating$sid)
    x$rating$study <- nm
    agg <- aggregate(evaluative_rating ~ sid + us_valence + task_focus + study, data = x$rating, FUN = mean) |>
      tidyr::pivot_wider(names_from = "us_valence", values_from = "evaluative_rating") |>
      within({ec_effect <- positive - negative})
    x$mpt_data_hierarchical$sid <- paste0(nm, "_", x$mpt_data_hierarchical$sid)
    # merge(x$mpt_data_hierarchical, agg)
    merge(x$mpt_data_hierarchical, agg, sort = FALSE)
  }
) |>
  do.call(what = "rbind") |>
  within({
    study <- factor(study)
    sid <- factor(sid)
  })


d <- data |>
  lapply(function(x) {
    merge(
      x = subset(x$memory, select = c(sid, cs, task_focus, mpt_response))
      , y = subset(x$rating, select = c(sid, cs, task_focus, evaluative_rating, us_valence))
    )
  }) |>
  dplyr::bind_rows(.id = "study") |>
  within({
    sid <- interaction(study, sid, drop = TRUE, sep = "_")
    study <- factor(study)
    cs <- factor(cs)
    task_focus <- factor(task_focus)
    us_valence <- factor(
      ifelse(
        is.na(us_valence)
        , "distractor"
        , as.character(us_valence)
      )
      , levels = c("positive", "negative", "distractor")
    )
    contrasts(us_valence) <- "contr.helmert"
    
    evaluative_rating <- as.numeric(scale(evaluative_rating))
  })

stopifnot(all(with(d, table(sid, as.integer(cs))) == 1L))


dir.create(file.path(project_root, "studies", "wsw3-joint-analysis", "data"), showWarnings = FALSE)
saveRDS(
  list(mpt_data_hierarchical = mpt_data_hierarchical, mpt_data_long = d)
  , file = file.path(project_root, "studies", "wsw3-joint-analysis", "data", "data.rds")
)



