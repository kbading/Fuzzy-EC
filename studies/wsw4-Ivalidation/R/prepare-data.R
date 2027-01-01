
library(dplyr)
library(tidyr)
library(tinylabels)

study_folder <- file.path(rprojroot::find_rstudio_root_file(), "studies", "wsw4-Ivalidation")

utils::unzip(file.path(study_folder, "data-raw", "pilot1.zip"), exdir = tempdir())

data <- file.path(tempdir(), "pilot1.json") |>
  lapply(function(x) {
    readLines(x) |>
    lapply(FUN = `[[`, i = 1L) |>
    lapply(FUN = Filter, f = function(x) x != "") |>
    lapply(jsonlite::fromJSON, flatten = TRUE) |>
    # lapply(function(x) {x$uss <- NULL; x}) |>
    # dplyr::bind_rows() # unequal number of columns!
    do.call(what = "rbind")
  }) |>
  dplyr::bind_rows()

# data <- readRDS(file.path(study_folder, "data/study2.rds"))

data <- data |>
  fill(url.srid, .direction = "downup") |>
  group_by(url.srid) |>
  fill(consent, pay_attention, serious, comment_study, careful_reading, aids, us_distinctiveness, `-1`, `-2`, `-3`, `-4`, `-0`, .direction = "downup") |>
  ungroup() |>
  as.data.frame()


data$sports <- ifelse(
data$'-1'==TRUE | data$'-2'==TRUE | data$'-3'==TRUE | data$'-4'==TRUE | data$'-0'==TRUE , 0
, 1
)
data <- data[, grep(colnames(data), pattern = "^meta", invert = TRUE), drop = FALSE]


if(is.null(data$selected_us) && !is.null(data$source_mem)) {
  data$selected_us <- data$source_mem
}

us_levels <- unique(unlist(data$us_options))

format(object.size(data), "KB")


data <- within(data, {
  evaluative_rating  <- as.numeric(evaluative_rating)
  us_valence <- factor(us_valence, levels = c("positive", "negative"))
  recognition_response  <- factor(recognition_response, levels = c("new", "old"))
  sid <- as.integer(factor(url.srid))
  pay_attention <- as.integer(pay_attention)
  serious <- as.integer(serious)
  aids <- as.integer(aids)
  careful_reading <- as.integer(careful_reading)
  us_identity <- factor(us_identity, levels = us_levels)

  us_position <- Map(
    x = selected_us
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


# Check learning phase ----

split(data_list$learning_trial, ~ sid) |>
  lapply(with, {
    
    # 1. Anzahl der Trials, CSs und USs
    stopifnot(
      length(cs) == 96
      , length(unique(cs)) == 16
      , length(unique(us_identity)) == 16
      , all(table(cs) == 6)
      , all(table(us_identity) == 6)
    )
    
    # 2. Anzahl unterschiedlicher USs pro CS
    stopifnot(
      all(tapply(us_identity, cs, function(x) length(unique(x))) == 1)
      , all(tapply(cs, us_identity, function(x) length(unique(x))) == 1)
    )
    stopifnot(
      grepl(us_identity, pattern = "happy") == (us_valence == "positive")
      , grepl(us_identity, pattern = "sad") == (us_valence == "negative") 
    )
    stopifnot(
      !anyNA(cs)
      , !anyNA(us_identity)
      , !anyNA(us_valence)
    )
    stopifnot(
      vapply(us_options, FUN = function(x) {
        length(x) == 8 && length(unique(x)) == 8L
      }, FUN.VALUE = logical(1L))
    )
    
    # 7. Randomisierung der US-Identitäten: Jeder der 16 Männer soll genau einmal ausgewählt werden, entweder in seiner positiven oder seiner negativen Version.
    
    man_identity <- sub("_.*", "", us_identity)
    
    table(man_identity)
    
    stopifnot(
      length(unique(man_identity)) == 16,
      all(table(man_identity) == 6)
    )
    
    # 8. korrekte similarity bedingung
    us <- strsplit(as.character(us_identity), split = "_") |>
      do.call(what = "rbind") |>
      as.data.frame()
    
    stopifnot(
      all(us$V3 == us_distinctiveness)
    )
    us_options <- lapply(us_options, FUN = strsplit, split = "_", fixed = TRUE) |>
      unlist(recursive = FALSE) |>
      do.call(what = "rbind") |>
      as.data.frame()
    
    stopifnot(
      all(us_options$V3 == us_distinctiveness)
    )
  })


# Check recognition phase ----

split(data_list$recognition_trial, ~ sid) |>
  lapply(with, {

    # CS-US-Zuordnungen aus der Lernphase derselben Person
    pairs <- unique(data_list$learning_trial[
      data_list$learning_trial$sid == sid[1L]
      , c("cs", "us_identity", "us_valence")
    ])
    stopifnot(
      nrow(pairs) == 16
      , !anyDuplicated(pairs$cs)
    )

    # 1. Alle 16 CSs und 16 Foils genau einmal
    is_cs <- cs %in% pairs$cs
    stopifnot(
      length(cs) == 32
      , !anyNA(cs)
      , !anyDuplicated(cs)
      , sum(is_cs) == 16
      , sum(!is_cs) == 16
      , all(pairs$cs %in% cs)
      , !anyNA(recognition_response)
      , recognition_response %in% c("new", "old")
    )

    # 2. US-Valenz mit der Lernphase vergleichen (nur CSs)
    idx <- match(cs, pairs$cs)
    expected_us <- pairs$us_identity[idx]
    expected_valence <- pairs$us_valence[idx]
    stopifnot(
      !anyNA(us_valence[is_cs])
      , as.character(us_valence[is_cs]) == as.character(expected_valence[is_cs])
    )

    # 3. Acht unterschiedliche US-Optionen, vier positive und vier negative
    stopifnot(
      vapply(us_options, FUN = function(x) {
        length(x) == 8 && length(unique(x)) == 8L &&
          sum(grepl("_happy_", x)) == 4 && sum(grepl("_sad_", x)) == 4
      }, FUN.VALUE = logical(1L))
    )

    # 4. Der korrekte US ist bei jedem CS enthalten
    stopifnot(
      vapply(which(is_cs), FUN = function(i) {
        expected_us[i] %in% us_options[[i]]
      }, FUN.VALUE = logical(1L))
    )

    # 5. Ausschließlich USs aus der Lernphase als Antwortoptionen
    stopifnot(
      vapply(us_options, FUN = function(x) {
        all(x %in% pairs$us_identity)
      }, FUN.VALUE = logical(1L))
    )
  })


# Check memory phase ----

split(data_list$memory_trial, ~ sid) |>
  lapply(with, {

    # CS-US-Zuordnungen aus der Lernphase derselben Person
    pairs <- unique(data_list$learning_trial[
      data_list$learning_trial$sid == sid[1L]
      , c("cs", "us_identity", "us_valence")
    ])
    stopifnot(
      nrow(pairs) == 16
      , !anyDuplicated(pairs$cs)
    )

    # 1. Alle 16 CSs und 16 Foils genau einmal, wie in der Recognition-Phase
    recognition <- data_list$recognition_trial[
      data_list$recognition_trial$sid == sid[1L],
    ]
    is_cs <- cs %in% pairs$cs
    stopifnot(
      length(cs) == 32
      , !anyNA(cs)
      , !anyDuplicated(cs)
      , sum(is_cs) == 16
      , sum(!is_cs) == 16
      , all(pairs$cs %in% cs)
      , setequal(cs, recognition$cs)
    )

    # 2. US-Valenz mit der Lernphase vergleichen (nur CSs)
    idx <- match(cs, pairs$cs)
    expected_us <- pairs$us_identity[idx]
    expected_valence <- pairs$us_valence[idx]
    stopifnot(
      !anyNA(us_valence[is_cs])
      , as.character(us_valence[is_cs]) == as.character(expected_valence[is_cs])
    )

    # 3. Acht unterschiedliche US-Optionen, vier positive und vier negative
    stopifnot(
      vapply(us_options, FUN = function(x) {
        length(x) == 8 && length(unique(x)) == 8L &&
          sum(grepl("_happy_", x)) == 4 && sum(grepl("_sad_", x)) == 4
      }, FUN.VALUE = logical(1L))
    )

    # 4. Der korrekte US ist bei jedem CS enthalten
    stopifnot(
      vapply(which(is_cs), FUN = function(i) {
        expected_us[i] %in% us_options[[i]]
      }, FUN.VALUE = logical(1L))
    )

    # 5. Ausschließlich USs aus der Lernphase als Antwortoptionen
    stopifnot(
      vapply(us_options, FUN = function(x) {
        all(x %in% pairs$us_identity)
      }, FUN.VALUE = logical(1L))
    )

    # 6. Nur bei "old" wird eine der angebotenen US-Optionen gewählt
    is_old <- recognition$recognition_response[match(cs, recognition$cs)] == "old"
    stopifnot(
      !anyNA(selected_us[is_old])
      , all(is.na(selected_us[!is_old]))
      , vapply(which(is_old), FUN = function(i) {
        selected_us[i] %in% us_options[[i]]
      }, FUN.VALUE = logical(1L))
    )
  })


# Check rating phase ----

split(data_list$rating_trial, ~ sid) |>
  lapply(with, {

    # CS-US-Zuordnungen aus der Lernphase derselben Person
    pairs <- unique(data_list$learning_trial[
      data_list$learning_trial$sid == sid[1L]
      , c("cs", "us_identity", "us_valence")
    ])
    stopifnot(
      nrow(pairs) == 16
      , !anyDuplicated(pairs$cs)
    )

    # 1. Alle 16 gelernten CSs genau einmal, keine Foils
    stopifnot(
      length(cs) == 16
      , !anyNA(cs)
      , !anyDuplicated(cs)
      , setequal(cs, pairs$cs)
      , !anyNA(evaluative_rating)
    )

    # 2. US-Valenz mit der Lernphase vergleichen
    idx <- match(cs, pairs$cs)
    expected_valence <- pairs$us_valence[idx]
    stopifnot(
      !anyNA(us_valence)
      , as.character(us_valence) == as.character(expected_valence)
    )
  })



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
  ifelse(memory$us_distinctiveness == "distinct", "x1_", "x2_")
  , memory$mpt_response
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

level_order <- MPTinR::check.mpt(
  file.path(rprojroot::find_rstudio_root_file(), "model-equations", "wsw-6-two-conditions.eqn")
)$eqn.order.categories

memory$mpt_response_condition <- factor(memory$mpt_response_condition, levels = level_order)
stopifnot(!anyNA(memory$mpt_response_condition))
mpt_data <- as.data.frame(unclass(table(!is.na(memory$sid), memory$mpt_response_condition)))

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
    , mpt_data = mpt_data
    , mpt_data_hierarchical = mpt_data_hierarchical
    , excluded_participants = excluded_participants
  )
  , file = file.path(study_folder, "data", "data.rds")
)
