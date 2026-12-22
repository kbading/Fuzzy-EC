
library(dplyr)
library(tidyr)
library(tinylabels)

study_folder <- file.path(rprojroot::find_rstudio_root_file(), "studies", "wsw4-Ivalidation")

utils::unzip(file.path(study_folder, "data-raw", "test.zip"), exdir = tempdir())

data <- file.path(tempdir(), "test.json") |>
  lapply(function(x) {
    readLines(x) |>
    lapply(FUN = `[[`, i = 1L) |>
    lapply(FUN = Filter, f = function(x) x != "") |>
    lapply(jsonlite::fromJSON, flatten = TRUE) |>
    # lapply(function(x) {x$uss <- NULL; x}) |>
    dplyr::bind_rows() # unequal number of columns!
    # do.call(what = "rbind")
  }) |>
  dplyr::bind_rows()

# data <- readRDS(file.path(study_folder, "data/study2.rds"))

data <- data |>
  fill(url.srid, .direction = "downup") |>
  group_by(url.srid) |>
  fill(consent, pay_attention, serious, comment_study, careful_reading, aids, us_distinctiveness, `-1`, `-2`, `-3`, `-4`, `-0`, .direction = "downup") |>
  ungroup()


data$sports <- ifelse(
data$'-1'==TRUE | data$'-2'==TRUE | data$'-3'==TRUE | data$'-4'==TRUE | data$'-0'==TRUE , 0
, 1
)
data <- data[, grep(colnames(data), pattern = "^meta", invert = TRUE), drop = FALSE]
summary(data)

data <- within(data, {
  evaluative_rating  <- as.numeric(evaluative_rating)
  us_valence <- factor(us_valence, levels = c("positive", "negative"))
  recognition_response  <- factor(recognition_response, levels = c("new", "old"))
  sid <- as.integer(factor(url.srid))
  pay_attention <- as.integer(pay_attention)
  serious <- as.integer(serious)
  aids <- as.integer(aids)
  careful_reading <- as.integer(careful_reading)
  selected_us <- source_mem
  us_position <- Map(
    x = source_mem
    , y = us_options
    , f = function(x, y) {
      if(is.na(x)) return(NA)
      which(x == y)
    }
  ) |>
    unlist()
  # idx_us <- as.integer(gsub(source_mem, pattern = "^us", replacement = ""))
  uuid <- 
    sender_type <-
    sender_id <- 
    consent <- 
    ended_on <- 
    duration <- 
    time_run <- 
    time_render <- 
    time_show <- 
    time_show <- 
    time_end <- 
    time_commit <- 
    timestamp <- 
    time_switch <- 
    response_action <- 
    skip <- 
    previous <- 
    current <- 
    source_mem <- 
    `-0` <- `-1` <- `-2` <- `-3` <- `-4` <- 
    NULL
})

# Exclusion criteria ----
# always the same evaluative rating
rating_sd <- aggregate(evaluative_rating ~ sid, data = data, FUN = sd)
# always old or always new
prop_old <- aggregate(cbind(prop_old = recognition_response == "old") ~ sid, data = data, FUN = mean)
# always the same US position
us_position <- aggregate(us_position ~ sid, data = data, FUN = sd)

test_runs <- integer(0L)

excluded_participants <- list(
  not_attention = subset(data, !duplicated(sid) & pay_attention == 0)$sid
  , not_serious = subset(data, !duplicated(sid) & serious == 0)$sid
  , test_runs   = test_runs
  , always_gave_the_same_rating = with(rating_sd, sid[evaluative_rating == 0])
  , proportion_old              = with(prop_old , sid[prop_old == 0 | prop_old == 1])
  , always_the_same_us_position = with(us_position, sid[us_position == 0])
)

data <- subset(
  data
  , TRUE # !(sid %in% unlist(excluded_participants))
) |>
  label_variables(
    evaluative_rating = "Evaluative rating"
    , us_valence = "US valence"
    , us_distinctiveness = "US distinctiveness"
  )

data_list <- split(data, f = ~ sender)


cols_all <- c("sid", "cs", "us_identity", "us_valence", "us_distinctiveness")

recognition <- subset(data_list$recognition_trial, select = c(cols_all, "recognition_response"))
source      <- subset(data_list$memory_trial     , select = c(cols_all, "us_options", "us_position", "selected_us"))
memory      <- merge(recognition, source, by = cols_all)

memory$correct_us <- memory$us_identity == memory$selected_us



memory$mpt_response <- with(memory, {
  tree <- rep("New", length(us_valence))
  us_valence <- as.character(us_valence)
  us_valence[is.na(us_valence)] <- "dist"
  tree[us_valence == "positive"] <- "PosUS"
  tree[us_valence == "negative"] <- "NegUS"
  
  chosen_valence <- factor(
    grepl(selected_us, pattern = "happy")
    , levels = c(TRUE, FALSE)
    , labels = c("pos", "neg")
  )
  
  correct_US <- ifelse(!correct_us | is.na(correct_us), "incor", "cor")
  
  mpt_response <- paste0(tree, "new")
  idx <- recognition_response == "old"
  mpt_response[idx] <- paste0(tree[idx], chosen_valence[idx], correct_US[idx])
  mpt_response
})

memory$mpt_response_condition <- paste0(
  memory$mpt_response
  , ifelse(memory$us_distinctiveness == "distinct", "_x1", "_x2")
)

unique(memory$mpt_response)
level_order <- MPTinR::check.mpt(
  file.path(rprojroot::find_rstudio_root_file(), "model-equations", "wsw-6.eqn")
)$eqn.order.categories
level_order
memory$mpt_response <- factor(memory$mpt_response, levels = level_order)
# mpt_data <- unclass(table(memory$sid, memory$mpt_response_condition))
mpt_data_hierarchical <- as.data.frame(unclass(table(memory$sid, memory$mpt_response)))
mpt_data_hierarchical$sid <- as.integer(rownames(mpt_data_hierarchical))
mpt_data_hierarchical <- merge(
  mpt_data_hierarchical
  , subset(memory, !duplicated(sid), select = c("sid", "us_distinctiveness"))
  , sort = FALSE
)
rownames(mpt_data_hierarchical) <- as.character(mpt_data_hierarchical$sid)

# Evaluative ratings ----
rating <- subset(
  data_list$rating_trial
  , select = c(cols_all, "evaluative_rating")
) |>
  droplevels()

rating_aggregated <- aggregate(evaluative_rating ~ us_valence + sid, data = rating, FUN = mean)
rating_wide <- tidyr::pivot_wider(
  rating_aggregated
  , values_from = "evaluative_rating"
  , names_from = "us_valence"
) |>
  within({
    ec_effect <- positive - negative
  })

mpt_data_hierarchical <- merge(mpt_data_hierarchical, rating_wide)

dir.create(file.path(study_folder, "data"), showWarnings = FALSE)
saveRDS(
  list(
    rating = rating
    , rating_wide = rating_wide
    , memory = memory
    # , mpt_data = mpt_data
    , mpt_data_hierarchical = mpt_data_hierarchical
    , excluded_participants = excluded_participants
  )
  , file = file.path(study_folder, "data", "data.rds")
)
