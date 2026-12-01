###############################################################################
# Title: Classifying Rain Events 
# Author: Will Harrod
# Date Created: 2026-11-01
################################################################################

################################################################################
# 1) Prep ######################################################################
################################################################################

# 1.1) Add packages ------------------------------------------------------------

# Clear environments
rm(list = ls())

# Load Packages
library(tidyverse)
library(fs)
library(remotes)
library(tuneR)
remotes::install_git("https://github.com/Cdevenish/hardRain.git")
# library(hardRain)

# set seed
set.seed(27606)

# 1.2) File directories (Change these for your device) -------------------------

# Directory where the raw audio files are held 
csv_dir <-  "/home/will/NCSU/R_Code/Timbermill_Covariates/Data"

# View the avilable data
dir_ls(csv_dir)

# Add in the weather data 
weather <- read_csv(path(csv_dir, "weather_data.csv"))
# View
glimpse(weather)

# Audio data directory
audio_dir <- "/media/will/Timbermill/Bird_Anuran_ARUs"

# Output for the new training Data 
out_dir <- "/home/will/NCSU/Data/BirdNet_Validations/MinConf_025_Shiny"
rain_dir <-  path(out_dir, "Rain")

# Create a folder for each rain if it doesn't yet exisit
if (!dir.exists(rain_dir)) {
  dir_create(rain_dir)
}

################################################################################
# 2) Find when it rained #######################################################
################################################################################

#2.1) When did it rain? --------------------------------------------------------

# Plot hourly rain
rain_plot <- weather |> 
  ggplot() +
  geom_col(aes(x = date.time, y = rain.mm), col = "blue2", fill = "blue2") +
  theme_classic() +
  labs(
    y = "Hourly Precipitation (mm)",
    x = "Date"
    ) +
  theme(
    plot.title = element_text(size = 14),
    axis.title.y = element_text(size = 14),
    axis.title.x = element_text(size = 14),
    axis.text.x = element_text(size = 14),,
    axis.text.y = element_text(size = 14),
    legend.text = element_text(size = 14),
    legend.position = "right",
    legend.title = element_text(size = 14),
    strip.text = element_text(size = 12),
  ) 
rain_plot

# Rain cutoff
rain_thresh <- 1

# List of rainy hours
rainy_hours <- weather |> 
  filter(rain.mm > rain_thresh) |> 
  mutate(
    hour = str_pad(as.character(hour), width = 2, side = "left", pad = "0"),
    date.hour = paste0(as.character(date), "-H", hour)
    ) |> 
  select(date.hour, rain.mm) 
# View
rainy_hours |> print(n = Inf)

# 2.2) What are the hours in the recordings?-------------------------------------

# List of Plots 
audio_dirs <- dir_ls(audio_dir)
audio_dirs

# List of all files in those directories
audio_files <- tibble(wav.path = dir_ls(audio_dirs, glob = "*.wav")) |> 
  mutate(
    plot.id = basename(dirname(wav.path)),
    file.name = basename(wav.path),
    date = as.character(ymd(str_extract(file.name, "\\d{8}"))),
    hour = as.numeric(str_sub(str_remove(str_extract(file.name, "\\d{6}.wav"), ".wav"), start = 1, end = 2)),
    hour = str_pad(as.character(hour), width = 2, side = "left", pad = "0"),
    date.hour = paste0(as.character(date), "-H", hour)
    ) 
glimpse(audio_files)

# 2.3) Resample the recordings to specific audio windows -----------------------

# List some audio length parameters
n_secs <-  300
out_secs <- 3
n_windows <- n_secs / out_secs
sec_seq <-  seq(from = 1, to = n_secs, by = out_secs)

# Select only the times when it rained 
rainy_audio_files <- rainy_hours |> 
  left_join(audio_files, by = "date.hour") |> 
  select(wav.path, plot.id, date, hour, rain.mm) |>
  mutate(n.windows = n_windows)
glimpse(rainy_audio_files)

# Number of audio files
n_files <- nrow(rainy_audio_files)

# Duplicate the data for sequence of 3 second intervals for the first 5 minutes of each recording 
rainy_audio_secs <- rainy_audio_files |> 
  uncount(n.windows) |> 
  mutate(
    start.sec = rep(sec_seq, n_files),
    end.sec = start.sec + out_secs
         ) |> 
  filter(end.sec <= n_secs) |> 
  drop_na(everything())

# View
glimpse(rainy_audio_secs)
rainy_audio_secs |> count(wav.path)

# Number of qudio files to check for rain
n_snippets <- 1000

#Subsample
rainy_audio_sub <- rainy_audio_secs |> 
  slice_sample(n = n_snippets) |> 
  mutate(
    date = str_remove_all(date, "-"),
    hour = str_pad(hour, width = 2, side = "left", pad = "0"),
    start.sec = str_pad(as.character(start.sec), width = 3, side = "left", pad = "0"),
    end.sec = str_pad(as.character(end.sec), width = 3, side = "left", pad = "0")
         ) |> 
  arrange(date, hour, plot.id)

# View
glimpse(rainy_audio_sub)
rainy_audio_sub |> count(plot.id) |> print(n = Inf)
rainy_audio_sub |> count(date) |> print(n = Inf)
rainy_audio_sub |> count(hour) |> print(n = Inf)

# Check for missing or tiny/corrupted files
bad_files <- rainy_audio_sub %>%
  mutate(
    exists = file_exists(wav.path),
    size_bytes = as.numeric(file_size(wav.path))
  ) %>%
  filter(!exists | is.na(size_bytes) | size_bytes < 100) |> 
  pull(wav.path)
bad_files

# drop the bad audio files
rainy_audio_good <-  rainy_audio_sub |> filter(!wav.path %in% bad_files)
glimpse(rainy_audio_good)

################################################################################
# 3) Copy those files for validation ###########################################
################################################################################

# Function to pull the audio files 
extract_rain_sound <- function(wav.path, plot.id, hour, start.sec, end.sec, date, new.wav.path, rain_dir, ...) {
  
  # Name of the new audio file
  new_file_name <- paste0("Rain_", plot.id, "_", date, "_H", hour, "_S", start.sec, "_E", end.sec, ".wav")
  
  # path to the new audio file
  new_audio_file <- path(rain_dir, new_file_name)
  
  # Only copy if the file doesn't exist 
  if(!file.exists(new_audio_file)){
  
  # Read in the audio file that contains our sound of interest
  wav_tmp <- readWave(
    filename = wav.path,
    from = as.numeric(start.sec),
    to = as.numeric(end.sec),
    units = "seconds"
  )
  
  # Copy it to a new location
  writeWave(
    object = wav_tmp,
    filename = new_audio_file
  )
  
  } # End check for file overwrite
  
} # End function

# Run across all 897 rows
pwalk(rainy_audio_good, extract_rain_sound, rain_dir = rain_dir)

# List the saved files 
new_rainy_files <- tibble(New.File.Path = dir_ls(rain_dir)) |> 
  mutate(
    file.name = basename(New.File.Path),
    plot.id = str_extract(file.name, "[A-Z]{2}\\d{2}"),
    date = str_extract(file.name, "\\d{8}"),
    hour = str_remove_all(str_extract(file.name, "H\\d{2}"), "H"),
    start.sec = str_remove_all(str_extract(file.name, "S\\d{3}"), "S")
  ) |> 
  select(-file.name)
glimpse(new_rainy_files)
new_rainy_files |> filter(is.na(start.sec))

# assign the file names to the csv
rainy_audio_new_path <-  rainy_audio_good |> 
  left_join(new_rainy_files, by = c("plot.id", "date", "hour", "start.sec"))
glimpse(rainy_audio_new_path)
rainy_audio_new_path |> filter(is.na(New.File.Path))

################################################################################
# 4) Update the csv showing where all the rain files to validate are ###########
################################################################################

# read in the audio csv
valdiations <- read_csv(path(out_dir, "birdnet_validations.csv"))
glimpse(valdiations)
max_valid_row <- max(valdiations$rowid)
max_valid_row

# View the rain file
glimpse(rainy_audio_new_path)

# Clean it so it matches
rain_audio_cleaned <- rainy_audio_new_path |> 
  mutate(
    date = as.numeric(date),
    hour = as.numeric(hour),
    start.sec = as.numeric(start.sec),
    end.sec = as.numeric(end.sec),
    Plot.Type = str_extract(plot.id, "[A-Z]{2}"),
    Confidence = as.numeric(rain.mm),
    Species = "Rain",
    rowid = seq(from = max_valid_row + 1, to = max_valid_row + n_snippets, by = 1),
    Class = "Geophony",
    True.Positive = NA_integer_
  ) |> 
  rename(
    File = wav.path,
    Plot = plot.id,
    Date = date,
    Rec.Hour = hour,
    Start.Sec = start.sec,
    End.Sec = end.sec
  ) |> 
  select(-rain.mm)
glimpse(rain_audio_cleaned)

# Join the two
rain_valdiations <- valdiations |> 
  bind_rows(rain_audio_cleaned)

# View
glimpse(rain_valdiations)
rain_valdiations |> filter(Species == "Rain")
rain_valdiations |> filter(!is.na(True.Positive)) |> count(Species, True.Positive) |> print(n = Inf)
# Save the csv showing where the audio files go
write_csv(rain_valdiations, path(out_dir,"birdnet_validations.csv"))

