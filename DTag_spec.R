## SPECTROGRAM
# Before import all .wav files, consider that I did a manual doublecheck of the extracts
# of audio of each tag which have LFS (QC 2 and 3), not for the spectogram but
# I have extra time to do the measurements analysis.
# oo22_170a: oo22_170a001, oo22_170a002,#oo22_170a008, oo22_170a009, oo22_170a010, oo22_170a011, oo22_170a013, oo22_170a014, oo22_170a016
# oo22_171a: oo22_171a001
# oo23_181a: oo23_181a094, oo23_181a095, oo23_181a096, oo23_181a097, oo23_181a098, oo23_181a102, oo23_181a103, oo23_181a112, oo23_181a113, oo23_181a115,
# oo23_181b: oo23_181b005, oo23_181b009, oo23_181b011, oo23_181b015, oo23_181b016, oo23_181b021
# oo23_184a: oo23_184a005, oo23_184a008
# oo23_188a: oo23_188a093, oo23_188a096, oo23_188a104,oo23_188a105, oo23_188a106,oo23_188a110 # falta 104
# oo23_188b: oo23_188b013
# oo23_191a: oo23_191a092, oo23_191a093, oo23_191a094, oo23_191a098, oo23_191a099, oo23_191a101,
# oo23_191b: oo23_191b001, oo23_191b002, oo23_191b003
# oo24_184a: oo24_184a001, oo24_184a005, oo24_184a006, oo24_184a016
# oo24_184b: oo24_184b001, oo24_184b002, oo24_184b003, oo24_184b004, oo24_184b005, oo24_184b006, oo24_184b008, oo24_184b021, oo24_184b022, oo24_184b023
# oo24_197a: oo24_197a003, oo24_197a006, oo24_197a007, oo24_197a013, oo24_197a014, oo24_197a017, oo24_197a018, oo24_197a019.

## LIBRARIES
library(R.matlab)
library(lubridate)
library(dplyr)
library(tuneR)
library(seewave)
library(warbleR)  

rm(list = ls())
#wav <- readWave("D:/oo23_188a/oo23_188a104.wav")
wav <- readWave("C:/MSc Ocenography/Master Thesis - Orca Project/Data Analysis/Data/oo23_191b/oo23_191b003.wav")
txt <- read.table("C:/MSc Ocenography/Master Thesis - Orca Project/Data Analysis/DTag/oo23_191b/oo23_191b003.txt", header = FALSE, sep = "\t")
tag_id <- "oo23_19b003_QC3"


t0 <- txt$V1
t1 <- txt$V2
label <- txt$V3

# choose LFS QC2 or 3.
LFS <- txt[grepl("LFS 3", txt$V3, fixed = TRUE) | grepl("LFS? 3", txt$V3, fixed = TRUE), ]
#LFS <- txt[grepl("LFS 2", txt$V3, fixed = TRUE) | grepl("LFS? 2", txt$V3, fixed = TRUE),]



## Audacity settings (Filipa's LFS paper)
FFT <- 256
overlap <- 87.7 #%
window <- "hanning"
freq_res <- 7.8 #Hz
time_res <- 16  #ms

real_sr <- wav@samp.rate 
lfs_sr <- 2200   # Hz
# the initial sampling rate is so high and we will not be able to see properly the
# results, so we adapt the sr to our FFT and time resolution, doing256 * 7.8 = 2000
delay <- 1
time_aud <- length(wav@left)/ wav@samp.rate

outdir <- "C:/MSc Ocenography/Master Thesis - Orca Project/Figures/Spectogram"

x_to <- 3
x_center <- x_to /2  # LFS centered

for (i in seq_len(nrow(LFS))) {
  
  lfs_duration <- LFS$V2[i] - LFS$V1[i]
  
  delay_antes <- (x_to - lfs_duration) / 2
  delay_despues <- (x_to - lfs_duration) / 2
  
  ti <- max(LFS$V1[i] - delay_antes, 0)
  tf <- min(LFS$V2[i] + delay_despues, time_aud)
  
  snip <- extractWave(wav, from = ti, to = tf, xunit = "time")
  if (snip@stereo) snip <- mono(snip, which = "left")
  snip <- resamp(snip, g = lfs_sr, output = "Wave")
  
  
  n_target <- round(x_to * snip@samp.rate)
  n_available <- length(snip@left)
  
  if (n_available < n_target) {
    snip@left <- c(as.integer(snip@left), rep(0L, n_target - n_available))
  } else {
    snip@left <- as.integer(snip@left)[1:n_target]
  }
  
  
  png(filename = file.path(outdir, paste0(tag_id, "_LFS_", sprintf("%03d", i), ".png")),
      width = 4000, height = 2500, res = 600)
  
  par(family = "serif", font.lab = 2, font.axis = 2, mar = c(5, 5, 2, 2))
  
  spectro(
    snip,
    f = snip@samp.rate,
    wl = FFT,
    ovlp = overlap,
    wn = window,
    palette = reverse.gray.colors.1,
    collevels = seq(-100, 0, 0.5),
    scale = FALSE,
    grid = FALSE
  )
  
  dev.off()
  
}