# Loading and labelling the songs

TARGET <- "song.hotttnesss"
FEATURES <- c("artist.hotttnesss", "bars_start", "duration", "end_of_fade_in",
              "loudness", "start_of_fade_out", "tatums_start", "tempo",
              "time_signature")

# A score of exactly 0 usually means nobody measured it, so it is its own class
popularity_class <- function(score) {
  cut(score, c(-Inf, 0, 0.5, Inf), labels = c("unknown", "low", "popular"))
}

# Songs without a popularity score are dropped, not filled in
# Zero tempo or loudness is meaningless
load_songs <- function(path = "data/music.csv") {
  songs <- read.csv(path)
  songs <- songs[complete.cases(songs[c(FEATURES, TARGET)]), ]
  songs <- songs[songs$tempo != 0 & songs$loudness != 0, ]
  songs$popularity <- popularity_class(songs[[TARGET]])
  songs
}
