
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

###########################################################################################
####### LEARNING PHASE ÜBERPRÜFEN ########

learning <- subset(data, sender == "learning_trial")

# 1. Anzahl der Trials, CSs und USs

stopifnot(
  nrow(learning) == 96,
  length(unique(learning$cs)) == 16,
  length(unique(learning$us_identity)) == 16,
  all(table(learning$cs) == 6),
  all(table(learning$us_identity) == 6)
)

# 2. Anzahl unterschiedlicher USs pro CS

stopifnot(
  all(tapply(learning$us_identity, learning$cs,
             function(x) length(unique(x))) == 1),
  all(tapply(learning$cs, learning$us_identity,
             function(x) length(unique(x))) == 1)
)

# 3. pairs ansehen

pairs <- unique(learning[c("cs", "us_identity", "us_valence")])

pairs[order(pairs$cs), ]

# 4. valenzzuordnung überprüfen

table(learning$us_valence)

table(grepl("_happy_", learning$us_identity))

# 5. stimmt die gespeicherte valenz mit dem US bild überein?

table(
  learning$us_valence,
  ifelse(grepl("_happy_", learning$us_identity),
         "positive", "negative")
)

# 6. bleibt die valenz für jeden cs gleich?

tapply(learning$us_valence, learning$cs,
       function(x) length(unique(x)))

# 7. Randomisierung der US-Identitäten: Jeder der 16 Männer soll genau einmal ausgewählt werden, entweder in seiner positiven oder seiner negativen Version.

man_identity <- sub("_.*", "", learning$us_identity)

table(man_identity)

stopifnot(
  length(unique(man_identity)) == 16,
  all(table(man_identity) == 6)
)

# 8. korrekte similarity bedingung

table(learning$us_distinctiveness)

unique(learning$us_identity)

table(
  learning$us_distinctiveness,
  grepl("_distinct", learning$us_identity)
)

###########################################################################################
####### MEMORY PHASE ÜBERPRÜFEN ########

recognition <- subset(data, sender == "recognition_trial")

# 1. Werden alle 16 CSs und 16 Foils genau einmal getestet?

# Tatsächliche CS-US-Zuordnungen aus der Lernphase
pairs <- unique(learning[c("cs", "us_identity", "us_valence")])

# Erwartet: 16 eindeutige Paarungen
stopifnot(
  nrow(pairs) == 16,
  !anyDuplicated(pairs$cs)
)

# Anzahl der Testtrials
nrow(recognition)

# Häufigkeiten der getesteten Produkte
table(recognition$cs)

# Welche Testprodukte sind CSs und welche Foils?
is_cs <- recognition$cs %in% pairs$cs

table(is_cs) # Erwartet: 32 Testtrials, davon 16 CSs und 16 Foils. Jeder CS und jeder Foil erscheint genau einmal.

stopifnot(
  nrow(recognition) == 32,
  !anyDuplicated(recognition$cs),
  sum(is_cs) == 16,
  sum(!is_cs) == 16,
  all(pairs$cs %in% recognition$cs)
)

# 2. Ist die US-Valenz für jeden CS korrekt gespeichert?

# Passende Lernphase-Zeile für jeden Testtrial
idx <- match(recognition$cs, pairs$cs)

# Erwartete US-Identität und Valenz
expected_us <- pairs$us_identity[idx]
expected_valence <- pairs$us_valence[idx]

# Vergleich nur für CSs
table(
  test = recognition$us_valence[is_cs],
  learning = expected_valence[is_cs],
  useNA = "ifany"
)

# Automatische Prüfung
stopifnot(
  all(
    !is.na(recognition$us_valence[is_cs]) &
      as.character(recognition$us_valence[is_cs]) ==
      as.character(expected_valence[is_cs])
  )
)

table(
  us_valence = recognition$us_valence[is_cs],
  expression = ifelse(
    grepl("_happy_", expected_us[is_cs]),
    "happy", "sad"
  )
)

# 3. Gibt es immer acht US-Optionen, davon vier positive und vier negative?

n_options <- lengths(recognition$us_options)

n_positive <- sapply(
  recognition$us_options,
  function(x) sum(grepl("_happy_", x))
)

n_negative <- sapply(
  recognition$us_options,
  function(x) sum(grepl("_sad_", x))
)

n_unique <- sapply(
  recognition$us_options,
  function(x) length(unique(x))
)

# Überblick
table(n_options)
table(n_positive)
table(n_negative)
table(n_unique)

stopifnot(
  all(n_options == 8),
  all(n_positive == 4),
  all(n_negative == 4),
  all(n_unique == 8)
)

# 4. ist der korrekte US bei jedem CS enthalten?

correct_us_included <- sapply(
  which(is_cs),
  function(i) {
    expected_us[i] %in% recognition$us_options[[i]]
  }
)

table(correct_us_included)

stopifnot(all(correct_us_included))

# 5. Werden ausschließlich USs aus der Lernphase als Antwortoptionen verwendet?

all_options_valid <- sapply(
  recognition$us_options,
  function(x) all(x %in% pairs$us_identity)
)

table(all_options_valid)

stopifnot(all(all_options_valid))

###########################################################################################
####### RATING PHASE ÜBERPRÜFEN ########

rating <- subset(data, sender == "rating_trial")

# CS-US-Zuordnungen aus der Lernphase
pairs <- unique(learning[c("cs", "us_identity", "us_valence")])

# 1. Anzahl der Ratings und Häufigkeit der CSs
nrow(rating)
table(rating$cs)

stopifnot(
  nrow(rating) == 16,
  !anyDuplicated(rating$cs)
)

# 2. Alle gelernten CSs enthalten, keine Foils
stopifnot(
  setequal(rating$cs, pairs$cs)
)

# 3. US-Valenz mit der Lernphase vergleichen
idx <- match(rating$cs, pairs$cs)

expected_valence <- pairs$us_valence[idx]

table(
  rating = rating$us_valence,
  learning = expected_valence,
  useNA = "ifany"
)

stopifnot(
  all(
    !is.na(rating$us_valence) &
      as.character(rating$us_valence) ==
      as.character(expected_valence)
  )
)
