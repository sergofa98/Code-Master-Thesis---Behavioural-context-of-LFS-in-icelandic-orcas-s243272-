## SPECTROGRAM
# Before import all .wav files, consider that I did a manual doublecheck of the extracts
# of audio of each tag which have LFS (QC 2 and 3), not for the spectogram but
# I have extra time to do the measurements analysis.
# oo22_170a: oo22_170a001, oo22_170a002,#oo22_170a008, oo22_170a009, oo22_170a010, oo22_170a011, oo22_170a013, oo22_170a014, oo22_170a016
# oo22_171a: oo22_171a001


# oo23_181a: oo23_181a094, oo23_181a095, oo23_181a096, oo23_181a097, oo23_181a098, oo23_181a102, oo23_181a103, oo23_181a112, oo23_181a113, oo23_181a115,

# NO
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
wav <- readWave("D:/oo22_170a/oo22_170a001.wav")
#wav <- readWave("C:/MSc Ocenography/Master Thesis - Orca Project/Data Analysis/Data/oo23_191b/oo23_191b003.wav")
txt <- read.table("C:/MSc Ocenography/Master Thesis - Orca Project/Data Analysis/DTag/oo22_170a/oo22_170a001.txt", header = FALSE, sep = "\t")
tag_id <- "oo22_170a"


t0 <- txt$V1
t1 <- txt$V2
label <- txt$V3

LFS <- txt[grepl("LFS 3", txt$V3, fixed = TRUE) | grepl("LFS? 3", txt$V3, fixed = TRUE), ]
LFS <- txt[grepl("LFS 2", txt$V3, fixed = TRUE) | grepl("LFS? 2", txt$V3, fixed = TRUE),]

## LIBRARIES
library(tuneR)
library(seewave)



wav <- readWave("D:/oo22_170a/oo22_170a001.wav")
txt <- read.table(
  "C:/MSc Ocenography/Master Thesis - Orca Project/Data Analysis/DTag/oo22_170a/oo22_170a001.txt",
  header = FALSE, sep = "\t", stringsAsFactors = FALSE
)
colnames(txt) <- c("V1", "V2", "V3")

tag_id <- "oo22_170a001"

t0    <- txt$V1
t1    <- txt$V2
label <- txt$V3


LFS <- unique(txt[
  grepl("LFS 2",  txt$V3, fixed = TRUE) | grepl("LFS? 2", txt$V3, fixed = TRUE) |
    grepl("LFS 3",  txt$V3, fixed = TRUE) | grepl("LFS? 3", txt$V3, fixed = TRUE),
])

cat("Eventos LFS (QC 2+3+?):", nrow(LFS), "\n")

FFT     <- 256
overlap <- 87.7  # %
window  <- "hanning"
lfs_sr  <- 2200  # Hz — downsample para FFT=256 → ~7.8 Hz / 16 ms


outdir   <- "C:/MSc Ocenography/Master Thesis - Orca Project/Figures/Spectogram"
time_aud <- length(wav@left) / wav@samp.rate


for (i in seq_len(nrow(LFS))) {
  

  snip_lfs <- extractWave(wav, from = LFS$V1[i], to = LFS$V2[i], xunit = "time")

  if (snip_lfs@stereo) snip_lfs <- mono(snip_lfs, which = "left")

  snip_lfs <- resamp(snip_lfs, g = lfs_sr, output = "Wave")

  snip_lfs_filt <- bwfilter(snip_lfs, f = snip_lfs@samp.rate,
                            to = 500, output = "Wave")
  
 
  png(
    filename = file.path(outdir,
                         paste0(tag_id, "_LFS_", sprintf("%03d", i), "_Amplitude.png")),
    width  = 4000,
    height = 1200,
    res    = 600
  )
  
  par(family = "serif", font.lab = 2, font.axis = 2, mar = c(5, 5, 2, 2))
  
  oscillo(
    snip_lfs_filt,
    f        = snip_lfs_filt@samp.rate,
    tlab     = "Time (s)",
    alab     = "Amplitude",
    labels   = TRUE,
    title    = FALSE,
    colwave  = "black",
    bty      = "l",
    fontlab  = 2,
    fontaxis = 2,
    cexlab   = 1.3,
    cexaxis  = 1.2,
    coly0    = "grey70",
    tcl      = -0.3,
    type     = "l"
  )
  
  dev.off()
  
  cat(sprintf("Guardado LFS #%03d  (%.2f - %.2f s, dur=%.2f s)\n",
              i, LFS$V1[i], LFS$V2[i], LFS$V2[i] - LFS$V1[i]))
}

cat("\nOscilogramas guardados en:", outdir, "\n")