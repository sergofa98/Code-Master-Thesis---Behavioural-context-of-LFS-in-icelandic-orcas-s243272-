## DATA PROCESSING CODE
rm(list = ls())
setwd("C:/MSc Ocenography/Master Thesis - Orca Project/Data Analysis/Dive Profiles")

## LIBRARIES
library(R.matlab)
library(readr)
library(lubridate)  
library(dplyr)      
library(ggplot2)


## DATA
# NOTE: REPEAT THIS CODE FOR EACH DTAG
# oo23_181b and oo23_184a no DATA

tag = "oo24_197a" # select tag id for run the code
label_tag = "oo24_197aaud"

# IMPORTANT: consider that oo23_191b and oo23_196a have .ma1 format
data = readMat(paste0(tag,".mat"))
label_data <- readMat(paste0(label_tag, ".ma1"))

## TAG OFF
tag_off <- c(
  "oo22_166a" = (4 * 3600) + (37 * 60),
  "oo22_170a" = (17 * 3600) + (9 * 60),
  "oo22_171a" = (6 * 3600) + (35 * 60),
  "oo22_228a" = (4 * 3600) + (38 * 60),
  "oo23_181a" = (24 * 3600) + (46 * 60),
  #"oo23_181b" = (23 * 3600) + (59 * 60), DATA CORRUPTED
  #"oo23_184a" = (10 * 3600) + (23 * 60), DATA CORRUPTED
  "oo23_188a" = (21 * 3600) + (9 * 60),
  "oo23_188b" = (13 * 3600) + (29 * 60),
  "oo23_191a" = (11 * 3600) + (51 * 60),
  "oo23_191b" = (2 * 3600) + (12 * 60),
  "oo23_196a" = (8 * 3600) + (26 * 60),
  "oo24_184a" = (24 * 3600) + (53 * 60),
  "oo24_184b" = (23 * 3600) + (11 * 60),
  "oo24_197a" = (19 * 3600) + (49 * 60)
)

## TIME CONVERSION

# extract data considering t.start as a ref
ts <- data[["t.start"]][1, ]
# we directly define what is each column on the timeset
ts <- make_datetime(
  year = ts[1],
  month = ts[2],
  day = ts[3],
  hour = ts[4],
  min = ts[5],
  sec = ts[6],
  tz = "UTC"
)

# Variable of time
tf <- ts + seconds(data$t)

## FILTER
# we start looking for the specific time of the tag and the tag when its off
tag_t <- tag_off[tag]
# we create a vector which keeps the value if TRUE/FALSE when the tag is supposed to be off
tag_true <- data$t <= tag_t
# exception for one tag where something was going wrong at the beginning so we fix that!
tag_true <- data$t <= tag_t

# exception for this two tags
if (tag == "oo23_181a") {
  ex_tag_true <- seq_along(data$t) >= 11169
  tag_true <- tag_true & ex_tag_true
}
if (tag == "oo23_196a") {
  ex_tag_true <- seq_along(data$t) >= 5900
  tag_true <- tag_true & ex_tag_true
}

tf <- tf[tag_true]
pf <- data$p[tag_true]
hf <- data$head[tag_true]

# we will create an array with all the Time bins and merge everything in the same dataframe
tbins <- c(60, 120, 180, 240, 300, 600, 900)
# we apply the function in each bin

calc_bins <- function(bin) {
  bins <- dseconds(bin)
  to <- tf[1] # initial time
  ti <- tail(tf, 1) # final time
  breaks <- seq(to, ti, by = bins) # we create the breaks of time for each bin, 
  # considering the distance of the bin.
  binid <- cut(tf, breaks = breaks, include.lowest = TRUE)
  idx <- !duplicated(binid)
  tb <- tf[idx]
  pb <- pf[idx]
  hb <- hf[idx]
  
  r <- numeric(length(tb)) 
  s <- numeric(length(tb))
  
  for (i in 1:length(tb)) {
    hf_bin <- hf[tf >= tb[i] & tf < tb[i] + bin]
    # tf >= tb[i] time higher or equal to the beginning of the bin
    # tf < tb[i] + 300  time lower at the end of the bin.
    # Give me all heading values whose time falls within bin i,
    # from the start of that bin until just before the next bin begins
    # for applyting it to the equation.
    
    n <- length(hf_bin)
    r[i] <- sqrt((sum(cos(hf_bin)) / n)^2 + (sum(sin(hf_bin)) / n)^2)
    s[i] <- (180 / pi) * sqrt(2 * (1 - r[i]))
  }
  # center of the bin
  
  tb_center <- tb + dseconds(bin / 2)
  
  # DEPTH CENTERED
  depth_center <- approx(x = as.numeric(tf), y = pf, xout = as.numeric(tb_center))$y
  # using linear interpolation between the nearest actual tf/pf points (approx())
  # DEPTH MEAN
  depth_mean <- numeric(length(tb))
  for (i in 1:length(tb)) {
    pf_bin <- pf[tf >= tb[i] & tf < tb[i] + bin]
    depth_mean[i] <- mean(pf_bin, na.rm = TRUE)
  }
  
  # include everything in a dataframe for each bin
  
  data.frame(
    bin = bin,
    tb = tb,
    tb_center = tb_center,
    OriginalDepth = pb,
    CentredDepth = depth_center,
    MeanDepth = depth_mean,
    AngularDeviation= s
  )
}
DTag_Data_bins <- bind_rows(lapply(tbins, calc_bins))




## LABEL DATA
code <- label_data$code
duraudit <- label_data$duraudit
taudit <- label_data$taudit

taudit_posix <- as.POSIXct((taudit - 719529) * 86400, origin = "1970-01-01", tz = "UTC")
labels <- sapply(code, function(x) x[[1]][1])

# dataframe for labels, just to organise and work more comfortable later. 

DTag_labels <- data.frame(
  time = taudit_posix,
  duration = as.numeric(duraudit),
  label = unlist(labels),
  stringsAsFactors = FALSE
)

## FILTER LABELS

events <- DTag_labels[ grepl("^(TAILSLAP|HERDING|LFS\\??)\\s*3$", DTag_labels$label, ignore.case = TRUE), ]

eventXY<- sapply(events$time, function(t) { which.min(abs(tf - t)) })

## SAVE DATA
output_dir <- "C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data/DTag"

write.csv(DTag_Data_bins,file = file.path(output_dir, "DTag_oo24_197a.csv"),row.names = FALSE,na = "")
write.csv(DTag_labels, file = file.path(output_dir, "DTag_labels_oo24_197a.csv"),row.names = FALSE,na = "")

## IMPORT DATA for each tag
DTag_22_166a <- read_csv("C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data//DTag//DTag_oo22_166a.csv", show_col_types = FALSE)
DTag_22_170a <- read_csv("C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data//DTag//DTag_oo22_170a.csv", show_col_types = FALSE)
DTag_22_171a <- read_csv("C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data//DTag//DTag_oo22_171a.csv", show_col_types = FALSE)
DTag_22_228a <- read_csv("C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data//DTag//DTag_oo22_228a.csv", show_col_types = FALSE)
DTag_23_181a <- read_csv("C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data//DTag//DTag_oo23_181a.csv", show_col_types = FALSE)
DTag_23_188a <- read_csv("C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data//DTag//DTag_oo23_188a.csv", show_col_types = FALSE)
DTag_23_188b <- read_csv("C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data//DTag//DTag_oo23_188b.csv", show_col_types = FALSE)
DTag_23_191a <- read_csv("C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data//DTag//DTag_oo23_191a.csv", show_col_types = FALSE)
DTag_23_191b <- read_csv("C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data//DTag//DTag_oo23_191b.csv", show_col_types = FALSE)
DTag_23_196a <- read_csv("C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data//DTag//DTag_oo23_196a.csv", show_col_types = FALSE)
DTag_24_184a <- read_csv("C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data//DTag//DTag_oo24_184a.csv", show_col_types = FALSE)
DTag_24_184b <- read_csv("C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data//DTag//DTag_oo24_184b.csv", show_col_types = FALSE)
DTag_24_197a <- read_csv("C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data//DTag//DTag_oo24_197a.csv", show_col_types = FALSE)
labels_166a <- read_csv("C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data//DTag//DTag_labels_oo22_166a.csv", show_col_types = FALSE)
labels_170a <- read_csv("C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data//DTag//DTag_labels_oo22_170a.csv", show_col_types = FALSE)
labels_171a <- read_csv("C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data//DTag//DTag_labels_oo22_171a.csv", show_col_types = FALSE)
labels_228a <- read_csv("C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data//DTag//DTag_labels_oo22_228.csv", show_col_types = FALSE)
labels_181a <- read_csv("C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data//DTag//DTag_labels_oo23_181.csv", show_col_types = FALSE)
labels_188a <- read_csv("C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data//DTag//DTag_labels_oo23_188a.csv", show_col_types = FALSE)
labels_188b <- read_csv("C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data//DTag//DTag_labels_oo23_188b.csv", show_col_types = FALSE)
labels_191a <- read_csv("C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data//DTag//DTag_labels_oo23_191a.csv", show_col_types = FALSE)
labels_191b <- read_csv("C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data//DTag//DTag_labels_oo23_191b.csv", show_col_types = FALSE)
labels_196a <- read_csv("C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data//DTag//DTag_labels_oo23_196a.csv", show_col_types = FALSE)
labels_184a <- read_csv("C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data//DTag//DTag_labels_oo24_184a.csv", show_col_types = FALSE)
labels_184b <- read_csv("C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data//DTag//DTag_labels_oo24_184b.csv", show_col_types = FALSE)
labels_197a <- read_csv("C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data//DTag//DTag_labels_oo24_197a.csv", show_col_types = FALSE)
DTag_22_166a$Tag <- "oo22_166a"
DTag_22_170a$Tag <- "oo22_170a"
DTag_22_171a$Tag <- "oo22_171a"
DTag_22_228a$Tag <- "oo22_228a"
DTag_23_181a$Tag <- "oo23_181a"
DTag_23_188a$Tag <- "oo23_188a"
DTag_23_188b$Tag <- "oo23_188b"
DTag_23_191a$Tag <- "oo23_191a"
DTag_23_191b$Tag <- "oo23_191b"
DTag_23_196a$Tag <- "oo23_196a"
DTag_24_184a$Tag <- "oo24_184a"
DTag_24_184b$Tag <- "oo24_184b"
DTag_24_197a$Tag <- "oo24_197a"
labels_166a$Tag <- "oo22_166a"
labels_170a$Tag <- "oo22_170a"
labels_171a$Tag <- "oo22_171a"
labels_228a$Tag <- "oo22_228a"
labels_181a$Tag <- "oo23_181a"
labels_188a$Tag <- "oo23_188a"
labels_188b$Tag <- "oo23_188b"
labels_191a$Tag <- "oo23_191a"
labels_191b$Tag <- "oo23_191b"
labels_196a$Tag <- "oo23_196a"
labels_184a$Tag <- "oo24_184a"
labels_184b$Tag <- "oo24_184b"
labels_197a$Tag <- "oo24_197a"

tags <- bind_rows(DTag_22_166a, DTag_22_170a, DTag_22_171a, DTag_22_228a,
                  DTag_23_181a, DTag_23_188a, DTag_23_188b, DTag_23_191a, DTag_23_191b, DTag_23_196a,
                  DTag_24_184a, DTag_24_184b, DTag_24_197a) %>% select(Tag, everything())
labels <- bind_rows(labels_166a, labels_170a, labels_171a, labels_228a, labels_181a, labels_188a,
                    labels_188b, labels_191a, labels_191b, labels_196a, labels_184a, labels_184b,
                    labels_197a) %>% select(Tag, everything())

# change here the quality level of LFS and adapt the code just for create a new column for QC 2.

labels$label <- iconv(labels$label, from = "UTF-8", to = "UTF-8", sub = "")

labels_lfs2 <- filter(labels, grepl("LFS 2", label, fixed = TRUE) | grepl("LFS? 2", label, fixed = TRUE) | grepl("LFS 3", label, fixed = TRUE) | grepl("LFS? 3", label, fixed = TRUE) )

labels_lfs <- filter(labels, grepl("LFS 3", label, fixed = TRUE) | grepl("LFS? 3", label, fixed = TRUE))

labels_tail <- filter(labels, grepl("TAILSLAP 3", label))


lfs2_match <- data.frame()
lfs_match <- data.frame()
tail_match <- data.frame()


for (b in tbins) {
  tags_bin <- tags[tags$bin == b, ]
  
# LFS QC 3
  for (i in 1:nrow(labels_lfs)) {
    bin_tag <- tags_bin[tags_bin$Tag == labels_lfs$Tag[i], ]
    # bin tag identification between labels and the whole data to make sure that we dont missmatch LFS
    if (nrow(bin_tag) == 0) next
    
    
    class <- which(labels_lfs$time[i] >= bin_tag$tb & labels_lfs$time[i] <= bin_tag$tb + b)
    # basically here bin we define that the time of the bin of LFS is bigger or equal than the beggining of the time of the bin
    # and we also determine that is smaller or equal to the end of the bin. 
    
    if (length(class) == 0) next
    
    row <- bin_tag[class[1], ]
    row$label <- labels_lfs$label[i]
    row$timeLFS <- labels_lfs$time[i]
    lfs_match <- rbind(lfs_match, row)
  }
# LFS QC 2 
    for (i in 1:nrow(labels_lfs2)) {
    
    bin_tag <- tags_bin[tags_bin$Tag == labels_lfs2$Tag[i], ]
    if (nrow(bin_tag) == 0) next
    
    class <- which(labels_lfs2$time[i] >= bin_tag$tb &
                     labels_lfs2$time[i] <= bin_tag$tb + b)
    
    if (length(class) == 0) next
    
    row <- bin_tag[class[1], ]
    row$label <- labels_lfs2$label[i]
    row$timeLFS2 <- labels_lfs2$time[i]
    
    lfs2_match <- rbind(lfs2_match, row)
  }
# TAILSLAP
  for (i in 1:nrow(labels_tail)) {
    bin_tag <- tags_bin[tags_bin$Tag == labels_tail$Tag[i], ]
    if (nrow(bin_tag) == 0) next
    
    class <- which(labels_tail$time[i] >= bin_tag$tb & 
                      labels_tail$time[i] <= bin_tag$tb + b)
    
    if (length(class) == 0) next
    
    row <- bin_tag[class[1], ] 
    
    row$label <- labels_tail$label[i]
    row$timeTAIL <- labels_tail$time[i]
    tail_match <- rbind(tail_match, row)
  }
}


tags$LFS <- 0
tags$LFS2 <- 0
tags$TAILSLAP <- 0
tags$TAILSLAPn <- 0

for (i in 1:nrow(tags)) {
  if (any(lfs_match$Tag  == tags$Tag[i] & lfs_match$tb  == tags$tb[i] & lfs_match$bin  == tags$bin[i])) {tags$LFS[i]      <- 1}
  if (any(lfs2_match$Tag  == tags$Tag[i] & lfs2_match$tb  == tags$tb[i] & lfs2_match$bin  == tags$bin[i])) {tags$LFS2[i]      <- 1}
  if (any(tail_match$Tag == tags$Tag[i] & tail_match$tb == tags$tb[i] & tail_match$bin == tags$bin[i])) {tags$TAILSLAP[i] <- 1}
}

for (i in 1:nrow(tags)) {
  tags$TAILSLAPn[i] <- sum(tail_match$Tag == tags$Tag[i] & tail_match$tb == tags$tb[i] & tail_match$bin == tags$bin[i])
}


## SAVE DATA
output_dir <- "C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data/DTag"
write.csv(tags, file = file.path(output_dir, "tags.csv"), row.names = FALSE, na = "")