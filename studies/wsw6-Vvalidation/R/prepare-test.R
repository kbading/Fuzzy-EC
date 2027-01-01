
library(dplyr)
library(tidyr)
library(tinylabels)

study_folder <- file.path(rprojroot::find_rstudio_root_file(), "studies", "wsw6-Vvalidation")

utils::unzip(file.path(study_folder, "data-raw", "pilot1.zip"), exdir = tempdir())

data <- file.path(tempdir(), "pilot1.json") |>
  lapply(function(x) {
    readLines(x) |>
    lapply(FUN = `[[`, i = 1L) |>
    lapply(FUN = Filter, f = function(x) x != "") |>
    lapply(jsonlite::fromJSON, flatten = TRUE) |>
    # lapply(function(x) {x$uss <- NULL; x}) |>
    dplyr::bind_rows() # unequal number of columns!
  }) |>
  dplyr::bind_rows()

# data <- readRDS(file.path(study_folder, "data/study2.rds"))

data <- data |>
  fill(url.srid, .direction = "downup") |>
  group_by(url.srid) |>
  fill(consent, pay_attention, serious, comment_study, careful_reading, aids, us_distinctiveness, `-1`, `-2`, `-3`, `-4`, `-0`, .direction = "downup") |>
  ungroup() |>
  as.data.frame()

####

utils::unzip(file.path(study_folder, "data-raw", "pilot2.zip"), exdir = tempdir())

data2 <- file.path(tempdir(), "pilot2.json") |>
  lapply(function(x) {
    readLines(x) |>
      lapply(FUN = `[[`, i = 1L) |>
      lapply(FUN = Filter, f = function(x) x != "") |>
      lapply(jsonlite::fromJSON, flatten = TRUE) |>
      # lapply(function(x) {x$uss <- NULL; x}) |>
      dplyr::bind_rows() # unequal number of columns!
  }) |>
  dplyr::bind_rows()

# data <- readRDS(file.path(study_folder, "data/study2.rds"))

data2 <- data2 |>
  fill(url.srid, .direction = "downup") |>
  group_by(url.srid) |>
  fill(consent, pay_attention, serious, comment_study, careful_reading, aids, us_distinctiveness, `-1`, `-2`, `-3`, `-4`, `-0`, .direction = "downup") |>
  ungroup() |>
  as.data.frame()

####

utils::unzip(file.path(study_folder, "data-raw", "pilot3.zip"), exdir = tempdir())

data3 <- file.path(tempdir(), "pilot3.json") |>
  lapply(function(x) {
    readLines(x) |>
      lapply(FUN = `[[`, i = 1L) |>
      lapply(FUN = Filter, f = function(x) x != "") |>
      lapply(jsonlite::fromJSON, flatten = TRUE) |>
      # lapply(function(x) {x$uss <- NULL; x}) |>
      dplyr::bind_rows() # unequal number of columns!
  }) |>
  dplyr::bind_rows()

# data <- readRDS(file.path(study_folder, "data/study2.rds"))

data3 <- data3 |>
  fill(url.srid, .direction = "downup") |>
  group_by(url.srid) |>
  fill(consent, pay_attention, serious, comment_study, careful_reading, aids, us_distinctiveness, `-1`, `-2`, `-3`, `-4`, `-0`, .direction = "downup") |>
  ungroup() |>
  as.data.frame()

####

data <- dplyr::bind_rows(data, data2, data3)


data$sports <- ifelse(
data$'-1'==TRUE | data$'-2'==TRUE | data$'-3'==TRUE | data$'-4'==TRUE | data$'-0'==TRUE , 0
, 1
)
data <- data[, grep(colnames(data), pattern = "^meta", invert = TRUE), drop = FALSE]


us_levels <- unique(unlist(data$us_options))

format(object.size(data), "KB")


data <- within(data, {
  us_valence <- factor(us_valence, levels = c("positive", "negative"))
  recognition_response  <- factor(recognition_response, levels = c("new", "old"))
  sid <- as.integer(factor(url.srid))
  pay_attention <- as.integer(pay_attention)
  serious <- as.integer(serious)
  aids <- as.integer(aids)
  careful_reading <- as.integer(careful_reading)
  us_identity <- factor(us_identity, levels = us_levels)
  us_distinctiveness <- factor(us_distinctiveness)
  
  cs <- lapply(cs, function(x) {
    if(length(x)) {
      paste(x, collapse = ",")
    } else {
      NA_character_
    }
  }) |> unlist()
  
  
  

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

data <- split(data, ~ sid) |>
  lapply(function(x){
    y <- subset(x, sender == "reminder_trial")
    if(all(is.na(y$us_valence)) & !anyNA(y$us_neckline)) {
      x$reminder <- "neckline"
    } else if(!anyNA(y$us_valence) & all(is.na(y$us_neckline))) {
      x$reminder <- "valence"
    } else {
      x$reminder <- "none"
    }
    x
  }) |>
  do.call(what = "rbind")

data$reminder <- factor(data$reminder, levels = c("valence", "neckline", "none"))
table(data$reminder, useNA = "ifany")
# Exclusion criteria ----

# always old or always new
data$stimulus_type <- factor(is.na(data$us_identity), c(F, T), labels = c("CS", "Distractor"))
prop_old <- aggregate(
  cbind(prop_old = recognition_response == "old") ~ sid + us_distinctiveness
  , data = data
  , FUN = mean
)
# papaja::apa_beeplot(
#   data = prop_old
#   , id = "sid"
#   , dv = "prop_old"
#   , factors = c("us_distinctiveness", "stimulus_type")
# )
# afex::aov_ez(
#   data = prop_old
#   , id = "sid"
#   , dv = "prop_old"
#   , between = c("us_distinctiveness")
#   , within = c("stimulus_type")
# ) |>
#   emmeans::emmeans(specs = ~ us_distinctiveness | stimulus_type) |>
#   emmeans::contrast(method = list("pairwise" = c(1, -1)))




subset(prop_old, prop_old < .5)
subset(prop_old, sid %in% c(16, 18, 30))

# always the same US position
us_position <- aggregate(us_position ~ sid, data = data, FUN = sd)

test_runs <- integer(0L)

excluded_participants <- list(
  not_attention = subset(data, !duplicated(sid) & pay_attention == 0)$sid
  , sports = subset(data, !duplicated(sid) & sports == 0)$sid
  , not_serious = subset(data, !duplicated(sid) & serious == 0)$sid
  , careful_reading = subset(data, !duplicated(sid) & careful_reading == 0)$sid
  , aids = subset(data, !duplicated(sid) & aids == 1)$sid
  , test_runs   = test_runs
  , proportion_old              = with(prop_old , sid[prop_old == 0 | prop_old == 1])
  , always_the_same_us_position = with(us_position, sid[us_position == 0])
)

data <- subset(
  data
  , TRUE # !(sid %in% unlist(excluded_participants))
) |>
  label_variables(
    us_valence = "US valence"
    , us_distinctiveness = "US distinctiveness"
  )

data_list <- split(data, f = ~ sender)


# Check learning phase ----

split(data_list$learning_trial, ~ sid) |>
  lapply(with, {
    
    # 1. Anzahl der Trials, CSs und USs
    stopifnot(
      length(cs) == 5 * 16
      , length(unique(cs)) == 16
      , length(unique(us_identity)) == 16
      , all(table(cs) == 5)
      #, all(table(us_identity) == 6)
    )
    
    # 2. Anzahl unterschiedlicher USs pro CS
    stopifnot(
      all(tapply(us_identity, cs, function(x) length(unique(x))) == 1)
      # , all(tapply(cs, us_identity, function(x) length(unique(x))) == 1)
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
      all(table(man_identity) == 5)
    )
    
    # 8. korrekte similarity bedingung
    # us <- strsplit(as.character(us_identity), split = "_") |>
    #   do.call(what = "rbind") |>
    #   as.data.frame()
    # 
    # stopifnot(
    #   all(us$V3 == us_distinctiveness)
    # )
    us_options <- lapply(us_options, FUN = strsplit, split = "_", fixed = TRUE) |>
      unlist(recursive = FALSE) |>
      do.call(what = "rbind") |>
      as.data.frame()
    
    # stopifnot(
    #   all(us_options$V3 == us_distinctiveness)
    # )
  })


# Check recognition phase ----

split(data_list$recognition_trial, ~ sid) |>
  lapply(with, {
    

    # CS-US-Zuordnungen aus der Lernphase derselben Person
    pairs <- unique(data_list$learning_trial[
      data_list$learning_trial$sid == sid[1L]
      , c("cs", "us_identity", "us_valence")
    ])
    pairs$cs <- unlist(pairs$cs)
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





cols_all <- c("sid", "cs", "us_identity", "us_valence", "reminder")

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
  as.character(factor(memory$reminder, levels = c("valence", "neckline", "none"), labels = c("x1_", "x2_", "x3_")))
  , memory$mpt_response
)

# as.data.frame(unclass(table(memory)))

unique(memory$mpt_response)
level_order <- MPTinR::check.mpt(
  file.path(rprojroot::find_rstudio_root_file(), "model-equations", "wsw-6.eqn")
)$eqn.order.categories
level_order
memory$mpt_response <- factor(memory$mpt_response, levels = level_order)

MPTinR::check.mpt(
  file.path(rprojroot::find_rstudio_root_file(), "model-equations", "wsw-6-wide.eqn")
)$eqn.order.categories

TreeBUGS::withinSubjectEQN(
  eqnfile = file.path(rprojroot::find_rstudio_root_file(), "model-equations", "wsw-6.eqn")
  , labels = c("x1", "x2", "x3")
  , save = file.path(rprojroot::find_rstudio_root_file(), "model-equations", "wsw-6-three-conditions.eqn")
)

level_order <- MPTinR::check.mpt(
  file.path(rprojroot::find_rstudio_root_file(), "model-equations", "wsw-6-three-conditions.eqn")
)$eqn.order.categories
memory$mpt_response_condition <- factor(memory$mpt_response_condition, levels = level_order)
stopifnot(!anyNA(memory$mpt_response_condition))


mpt_data <- as.data.frame(unclass(table(!is.na(memory$sid), memory$mpt_response_condition)))

# mpt_data <- unclass(table(memory$sid, memory$mpt_response_condition))
mpt_data_hierarchical <- as.data.frame(unclass(table(memory$sid, memory$mpt_response)))
mpt_data_hierarchical$sid <- as.integer(rownames(mpt_data_hierarchical))
mpt_data_hierarchical <- merge(
  mpt_data_hierarchical
  , subset(memory, !duplicated(sid), select = c("sid", "reminder"))
  , sort = FALSE
)
rownames(mpt_data_hierarchical) <- as.character(mpt_data_hierarchical$sid)

HMMTreeC::fit_mpt(
  model = file.path(rprojroot::find_rstudio_root_file(), "model-equations", "wsw-6-three-conditions.eqn")
  , data = mpt_data
  , restrictions = list(
    G = "G_x1 = G_x2 = G_x3"
    , G = 1/4
  )
  , fisher_information = "p"
  , conf.int = list(method = "quantile")
)


dir.create(file.path(study_folder, "data"), showWarnings = FALSE)
saveRDS(
  list(
    memory = memory
    , mpt_data = mpt_data
    , mpt_data_hierarchical = mpt_data_hierarchical
    , excluded_participants = excluded_participants
  )
  , file = file.path(study_folder, "data", "test.rds")
)

table(data$url.srid)
table(data$reminder)/744
table(data$comment_study)
excluded_participants
