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
remotes::install_git("https://github.com/Cdevenish/hardRain.git")
# library(hardRain)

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
out_dir <- "/home/will/NCSU/Data/BirdNet_Validations/MinConf_025_Shiny/Rain"

# Create a folder for each rain if it doesn't yet exisit
if (!dir.exists(out_dir)) {
  dir_create(out_dir)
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
n_snippets <- 500

#Subsample
rainy_audio_sub <- rainy_audio_secs |> 
  slice_sample(n = n_snippets) |> 
  mutate(date = str_remove_all(date, "-"))
# View
glimpse(rainy_audio_sub)
rainy_audio_sub |> count(plot.id) |> print(n = Inf)
rainy_audio_sub |> count(date) |> print(n = Inf)

################################################################################
# 3) Copy those files for validation ###########################################
################################################################################


# Function to pull the audio files 
extract_rain_sound <- function(wav.path, plot.id, start.sec, end.sec, date, out_dir, ...) {
  
  # Paths to the audio training data output
  new_file_name <- paste0("Rain_", Plot, "_", Date, "_H", hour, "_S", start.sec, "_E", end.sec, ".wav")
  
  # path to the new audio file
  new_audio_file <- path(species_out_dir, new_file_name)
  
  # Only copy if the file doesn't exist 
  if(!file.exists(new_audio_file)){
  
  # Read in the audio file that contains our sound of interest
  wav_tmp <- readWave(
    filename = wav.path,
    from = Start.Sec,
    to = End.Sec,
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
pwalk(rainy_audio_sub, extract_rain_sound, out_dir = out_dir)

