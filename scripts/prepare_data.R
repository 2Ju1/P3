# Build a standalone app bundle from the user's frozen Data1 outputs.
library(data.table)
args <- commandArgs(trailingOnly = TRUE)
root <- if (length(args)) normalizePath(args[1]) else normalizePath(".")
out <- file.path(root, "spotify_data1")
src <- file.path(root, "data1/checkpoint4/shiny_data")
dir.create(file.path(out, "data"), recursive = TRUE, showWarnings = FALSE)
read <- function(k) as.data.table(readRDS(file.path(src, paste0(k, ".rds"))))
save <- function(x, k) saveRDS(x, file.path(out, "data", paste0(k, ".rds")), compress = "xz")
keys <- c("cp1__missingness", "cp1__date_quality", "cp1__market_coverage",
          "cp2__country_month", "cp2__numeric_histograms", "cp2__market_summary",
          "cp2__spread_curve_all59", "cp3__model_effects", "cp3__adjusted_curves")
for (k in keys) save(read(k), k)
metadata <- read("song_metadata")
tracks <- read("cp2__track_summary")
first <- read("cp2__first_markets")
pm <- read("cp2__track_market_summary")
early <- read("cp2__early_future_relations")
pred <- function(k) as.data.table(readRDS(file.path(root, "data1/checkpoint4/prediction", paste0(k, ".rds"))))
quality <- pred("cohort_and_quality")
f <- pred("features_at_landmark")
targets <- pred("targets_after_landmark")
splits <- pred("split_assignments")

# Keep the exact CP2 primary cohort; do not use release dates to select new songs.
s <- metadata[quality[primary_34008 == TRUE, .(song_id)], on = "song_id"]
s <- merge(s, early[observation_days == 7, .(song_id, active7 = observed_track_days,
                 markets7 = initial_markets, new8_90 = future_additional_markets)], by = "song_id", all.x = TRUE)
s <- merge(s, f[landmark_day == 1, .(song_id, markets1 = initial_markets,
              first_log_streams = initial_log_streams, rank1 = initial_rank_norm,
              artist_prior_tracks, artist_prior_markets, label_prior_tracks,
              label_prior_streams, entry_year, entry_month, entry_weekday)], by = "song_id", all.x = TRUE)
s <- merge(s, tracks[, .(song_id, release_date, active_days, remaining_days)], by = "song_id", all.x = TRUE)
s[, artist_id := sub("[|].*$", "", as.character(artist_uris))]
s[, early_new := markets7 - markets1]
s[, stay := factor(ifelse(active7 <= 3, "1–3일", "4–7일"), c("1–3일", "4–7일"))]
origins <- first[lag_day == 0, .(n_origins = .N, first_country = if (.N == 1) as.character(country[1]) else NA_character_), by = song_id]
s <- merge(s, origins, by = "song_id", all.x = TRUE)
# For single-origin exploration only, match the country at the first observation.
path <- pm[s[n_origins == 1, .(song_id, country = first_country)], on = .(song_id, country)]
path <- path[, .(song_id, first_rank, peak_rank = observed_peak,
                 days_to_peak = time_to_observed_peak + 1L)]
s <- merge(s, path, by = "song_id", all.x = TRUE)
stopifnot(nrow(s) == 34008L, !anyDuplicated(s$song_id), !anyNA(s$active7),
          all(s$early_new >= 0), all(s$new8_90 >= 0))
route_first <- first[s[, .(song_id)], on = "song_id"]
stopifnot(!any(as.character(route_first$country) == "global"))
save(as.data.frame(s), "songs")
save(as.data.frame(route_first), "first_markets")

# Curated gallery uses original CP1/CP2 EDA figures and their exact notes.
# The rejected duration-group mean/median comparison C3_01 is never included.
catalog <- as.data.frame(readRDS(file.path(src, "plot_catalog.rds")))
catalog <- catalog[catalog$checkpoint %in% c(1, 2), ]
dir.create(file.path(out, "www/eda"), recursive = TRUE, showWarnings = FALSE)
for (i in seq_len(nrow(catalog))) {
  from <- normalizePath(file.path(root, "data1/checkpoint4", catalog$original_png[i]), mustWork = TRUE)
  to <- file.path(out, "www/eda", paste0(catalog$id[i], ".png"))
  stopifnot(file.copy(from, to, overwrite = TRUE))
}
save(catalog, "eda_catalog")

# Export public maps geometry once; maps is not required on the app server.
if (!requireNamespace("maps", quietly = TRUE)) .libPaths(c("/private/tmp/prism-shiny-r-lib", .libPaths()))
world <- ggplot2::map_data("world")
iso <- maps::iso3166
world$code <- tolower(iso$a2[match(world$region, sub("[(:].*$", "", iso$mapname))])
world$code[world$region == "UK"] <- "gb"
world$code[world$region == "USA"] <- "us"
world$code[world$region == "Finland"] <- "fi"
world$code[world$subregion %in% "Hong Kong"] <- "hk"
world$code[world$subregion %in% "Taiwan"] <- "tw"
big <- world[!is.na(world$code), ]
big <- big[ave(big$long, big$group, FUN = length) == ave(ave(big$long, big$group, FUN = length), big$code, FUN = max), ]
centers <- aggregate(cbind(long, lat) ~ code, big, function(v) mean(range(v)))
# Centers for small islands / special map labels, in geographic coordinates.
override <- data.frame(code = c("hk", "sg", "tw", "is", "lu"), long = c(114.17,103.82,120.96,-19.02,6.13), lat = c(22.32,1.35,23.70,64.96,49.82))
centers <- rbind(centers[!centers$code %in% override$code, ], override)
stopifnot(all(unique(as.character(first$country)) %in% centers$code))
save(list(world = world, centers = centers, scope = sort(unique(as.character(first$country)))), "geography")

# Input for the optional AUC extension: pre-existing purged chronological split.
# Hold the future target fixed at days 8–90; day-1 inputs never contain M7.
fx <- f[landmark_day == 1]
fx <- merge(fx, f[landmark_day == 7 & feature_window_complete == TRUE,
                  .(song_id, active7 = initial_observed_days, markets7 = initial_markets)], by = "song_id")
fx <- merge(fx, targets[target_start_day == 7 & target_complete == TRUE,
                       .(song_id, y = as.integer(any_additional_market))], by = "song_id")
fx <- merge(fx, splits[split_role %in% c("train", "validation", "test"), .(song_id, split_role, first_date)], by = "song_id")
fx <- merge(fx, metadata[, .(song_id, artist_id = sub("[|].*$", "", as.character(artist_uris)))], by = "song_id")
save(as.data.frame(fx), "auc_inputs")
save(data.frame(source = c("Data1 CP4 Shiny bundle", "Data1 CP4 prediction split", "Moona visualization reference"),
                location = c("data1/checkpoint4/shiny_data", "data1/checkpoint4/prediction", "https://github.com/luna2725/Prism_project3_merge/tree/main/문아_수정/spotify_merged")), "provenance")
cat("Prepared", nrow(s), "Data1 songs;", nrow(catalog), "original EDA figures.\n")
