
# scripts/sunday_deepdive.R
# Posts educational content about speech science every Sunday
# SCRIPT VERSION: sunday-deepdive-id-fix-v2

library(atrrr)
library(dplyr)
library(readr)
library(glue)
library(lubridate)
library(stringr)
library(tibble)

# --------------------------------------------------
# 1. Initialize logging
# --------------------------------------------------

log_file <- "sunday_deepdive.log"

# Start with a fresh log for each run
if (file.exists(log_file)) {
  file.remove(log_file)
}

log_message <- function(msg) {
  timestamp <- format(now(), "%Y-%m-%d %H:%M:%S %Z")
  write(
    paste(timestamp, "-", msg),
    file = log_file,
    append = TRUE
  )
  message(msg)
}

log_message("=== Starting Sunday Deep Dive ===")
log_message("SCRIPT VERSION: sunday-deepdive-id-fix-v2")

# --------------------------------------------------
# 2. Authenticate to Bluesky
# --------------------------------------------------

tryCatch({

  pw <- Sys.getenv("ATR_PW")

  if (pw == "") {
    stop("ATR_PW environment variable not set")
  }

  auth(
    user = "speechpapers.bsky.social",
    password = pw,
    overwrite = TRUE
  )

  log_message("Authentication successful")

}, error = function(e) {

  log_message(paste("Authentication failed:", toString(e)))
  stop(e)

})

# --------------------------------------------------
# 3. Define content files
# --------------------------------------------------

facts_file <- "content/educational/speech-history-facts.csv"
used_file <- "content/educational/used-facts.csv"

# --------------------------------------------------
# 4. Check whether curated facts file exists
# --------------------------------------------------

if (!file.exists(facts_file)) {

  log_message("ERROR: Facts file not found. Creating sample file...")

  sample_facts <- tibble(
    id = as.character(1:5),

    title = c(
      "The First Speech Synthesizer",
      "The Discovery of Formants",
      "The Peterson-Barney Study",
      "The Birth of the Spectrogram",
      "McGurk Effect Discovery"
    ),

    content = c(
      "In 1779, Christian Kratzenstein built one of the first speech synthesizers - a set of resonating tubes that could produce vowel sounds when air was blown through them. It was remarkably accurate for its time!",

      "In the 1950s, researchers discovered that vowels could be characterized by their formant frequencies - specific resonances in the vocal tract. This insight revolutionized both speech science and synthesis.",

      "The Peterson & Barney (1952) study measured formant frequencies from 76 speakers. Their vowel charts are STILL used today to teach phonetics, over 70 years later!",

      "During WWII, engineers at Bell Labs developed the sound spectrograph to analyze encrypted speech. After the war, it became the speech scientist's most important tool for visualizing sound.",

      "In 1976, Harry McGurk discovered that what we SEE affects what we HEAR. When watching someone say 'ga' while hearing 'ba', most people perceive 'da'. Vision and hearing integrate automatically!"
    ),

    source = c(
      "🔗 More: en.wikipedia.org/wiki/Speech_synthesis#History",
      "📚 Key paper: Potter et al. (1947) 'Visible Speech'",
      "📊 Original study: Peterson & Barney, JASA 1952",
      "🎙️ Learn more: antiqueradio.org/soundspec.htm",
      "🎥 Watch it yourself: youtube.com/watch?v=G-lN8vWm3m0"
    ),

    category = c(
      "Technology",
      "Discovery",
      "Methods",
      "Technology",
      "Perception"
    )
  )

  dir.create(
    "content/educational",
    recursive = TRUE,
    showWarnings = FALSE
  )

  write_csv(sample_facts, facts_file)

  log_message("Sample facts file created")
}

# --------------------------------------------------
# 5. Load facts
# --------------------------------------------------

facts <- read_csv(
  facts_file,
  col_types = cols(id = col_character()),
  show_col_types = FALSE
)

log_message(paste("Loaded", nrow(facts), "facts"))

# Check that the required columns exist
required_columns <- c(
  "id",
  "title",
  "content",
  "source",
  "category"
)

missing_columns <- setdiff(
  required_columns,
  names(facts)
)

if (length(missing_columns) > 0) {
  stop(
    "Facts file is missing columns: ",
    paste(missing_columns, collapse = ", ")
  )
}

if (nrow(facts) == 0) {
  stop("Facts file contains no facts")
}

# Explicitly standardise fact IDs
facts$id <- trimws(as.character(facts$id))

if (anyNA(facts$id) || any(!nzchar(facts$id))) {
  stop("Facts file contains missing or empty IDs")
}

# --------------------------------------------------
# 6. Load or create used facts tracker
# --------------------------------------------------

if (file.exists(used_file)) {

  used_facts <- read_csv(
    used_file,
    col_types = cols(id = col_character()),
    show_col_types = FALSE
  )

  log_message(
    paste("Loaded", nrow(used_facts), "used facts")
  )

  if (!"id" %in% names(used_facts)) {
    stop("Used facts tracker does not contain an id column")
  }

  # Explicitly standardise tracker IDs
  used_facts$id <- trimws(as.character(used_facts$id))

  # Ensure date_posted exists and has Date type
  if (!"date_posted" %in% names(used_facts)) {

    used_facts$date_posted <- as.Date(
      rep(NA_character_, nrow(used_facts))
    )

  } else if (nrow(used_facts) == 0) {

    used_facts$date_posted <- as.Date(character())

  } else {

    used_facts$date_posted <- as.Date(
      as.character(used_facts$date_posted)
    )

  }

} else {

  used_facts <- tibble(
    id = character(),
    date_posted = as.Date(character())
  )

  write_csv(used_facts, used_file)

  log_message("Created new used facts tracker")
}

# Remove empty entries from the tracker
used_facts <- used_facts %>%
  filter(!is.na(id), nzchar(id))

# --------------------------------------------------
# 7. Diagnose ID types
# --------------------------------------------------

log_message(
  paste("Facts ID type:", typeof(facts$id))
)

log_message(
  paste("Used facts ID type:", typeof(used_facts$id))
)

if (!is.character(facts$id) ||
    !is.character(used_facts$id)) {

  stop("ID columns are not both character")
}

# --------------------------------------------------
# 8. Identify available facts
# --------------------------------------------------

# Use base R matching rather than anti_join().
# Both ID columns have already been converted to character.

available <- facts[
  !(facts$id %in% used_facts$id),
  ,
  drop = FALSE
]

log_message(
  paste("Available facts:", nrow(available))
)

# Reset tracker if all facts have been used
if (nrow(available) == 0) {

  log_message("All facts used - resetting tracker")

  used_facts <- tibble(
    id = character(),
    date_posted = as.Date(character())
  )

  available <- facts

  write_csv(used_facts, used_file)

  log_message("Used facts tracker reset")
}

# --------------------------------------------------
# 9. Select a random fact
# --------------------------------------------------

# Reproducible selection for the current day
set.seed(as.integer(Sys.Date()))

today_fact <- available %>%
  slice_sample(n = 1)

fact_id <- today_fact$id[[1]]
fact_title <- today_fact$title[[1]]
fact_content <- today_fact$content[[1]]
fact_source <- today_fact$source[[1]]
fact_category <- today_fact$category[[1]]

log_message(
  paste("Selected fact ID:", fact_id, "-", fact_title)
)

# --------------------------------------------------
# 10. Create post content and enforce Bluesky limits
# --------------------------------------------------

# Bluesky maximum is 300 graphemes per post.
# We use 295 to leave a small safety margin.

MAX_GRAPHEMES <- 295L

# Count Unicode grapheme clusters using stringi/ICU
grapheme_count <- function(text) {
  as.integer(
    stringi::stri_count_boundaries(
      text,
      type = "character"
    )
  )
}

# Truncate safely at a grapheme boundary
truncate_graphemes <- function(text, max_graphemes) {

  if (is.na(text) || !nzchar(text)) {
    return("")
  }

  clusters <- stringi::stri_split_boundaries(
    text,
    type = "character"
  )[[1]]

  if (length(clusters) <= max_graphemes) {
    return(text)
  }

  if (max_graphemes <= 0L) {
    return("")
  }

  if (max_graphemes == 1L) {
    return("…")
  }

  paste0(
    paste0(
      clusters[seq_len(max_graphemes - 1L)],
      collapse = ""
    ),
    "…"
  )
}

# Construct introductory post
intro_text <- glue(
  "🔬 Speech Science Sunday

{fact_title}

A thread 🧵"
)

# Keep source and hashtags intact
detail_suffix <- paste0(
  "\n\n",
  fact_source,
  "\n\n",
  "#SpeechScience #",
  fact_category
)

# Calculate space available for the main content
suffix_length <- grapheme_count(detail_suffix)

content_budget <- MAX_GRAPHEMES - suffix_length

if (content_budget < 1L) {
  stop("Source and hashtags leave insufficient space for fact content.")
}

# Truncate fact content only when necessary
original_content_length <- grapheme_count(fact_content)

fact_content_short <- truncate_graphemes(
  fact_content,
  content_budget
)

# Assemble final detail post
detail_text <- paste0(
  fact_content_short,
  detail_suffix
)

# Measure final posts
intro_length <- grapheme_count(intro_text)
detail_length <- grapheme_count(detail_text)

log_message(
  paste("Intro length:", intro_length, "graphemes")
)

log_message(
  paste("Detail length:", detail_length, "graphemes")
)

if (original_content_length > content_budget) {
  log_message(
    paste(
      "WARNING: Fact content shortened from",
      original_content_length,
      "to",
      grapheme_count(fact_content_short),
      "graphemes to fit Bluesky limit."
    )
  )
}

# Final safety checks
if (intro_length > 300L || detail_length > 300L) {
  stop("Post exceeds Bluesky's 300-grapheme limit.")
}

if (
  nchar(enc2utf8(intro_text), type = "bytes") > 3000L ||
  nchar(enc2utf8(detail_text), type = "bytes") > 3000L
) {
  stop("Post exceeds Bluesky's 3000-byte limit.")
}

# --------------------------------------------------
# 11. Post to Bluesky
# --------------------------------------------------

tryCatch({

  # Post introduction
  log_message("Posting intro...")

  intro_post <- post_skeet(
    text = intro_text,
    created_at = now(),
    preview_card = FALSE
  )

  Sys.sleep(2)

  # Post details as reply
  log_message("Posting details as reply...")

  detail_post <- post_skeet(
    text = detail_text,
    in_reply_to = intro_post$uri,
    created_at = now(),
    preview_card = FALSE
  )

  log_message("Posts successful!")

  # ------------------------------------------------
  # 12. Update used facts tracker
  # ------------------------------------------------

  used_facts <- bind_rows(
    used_facts,
    tibble(
      id = as.character(fact_id),
      date_posted = today()
    )
  )

  write_csv(used_facts, used_file)

  log_message("Updated tracking file")

}, error = function(e) {

  log_message(
    paste("ERROR posting:", toString(e))
  )

  stop(e)

})

# --------------------------------------------------
# 13. Finish
# --------------------------------------------------

log_message("=== Sunday Deep Dive Complete ===")
