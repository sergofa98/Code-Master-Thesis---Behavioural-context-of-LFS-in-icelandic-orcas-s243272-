## PLOTS 
# supported by IA for configuration and more prettier plots.
library(ggrepel)

## RAW PLOT
par(family = "serif", tcl = 0.3)

start_hour <- as.numeric(format(min(tf), "%H"))
start_hour <- start_hour - (start_hour %% 1)

start_align <- as.POSIXct(paste(format(min(tf), "%Y-%m-%d"), sprintf("%02d:00:00", start_hour)), tz = "UTC")

x.ticks <- seq(from = start_align, to = max(tf), by = "1 hour")

layout(matrix(c(1,2), nrow = 2),heights = c(0.30,0.70))

par(mar = c(0,5,1,1),mgp = c(3,0.3,0))

plot(tf, hf,
     type = "l",
     col = "#252525",
     lwd = 0.3,
     xlab = "",
     ylab = "",
     xaxt = "n",
     yaxt = "n",
     xlim = range(tf),
     xaxs = "i",
     yaxs = "r")

axis(2,
     las = 1,
     cex.axis = 0.7,
     tcl = 0.3)

mtext("Heading (°)",
      side = 2,
      line = 2.5,
      cex = 1)

par(mar = c(4,5,1,1),mgp = c(3,0.3,0))

plot(tf, -pf,
     type = "l",
     col = "#252525",
     lwd = 0.3,
     xlab = "",
     ylab = "",
     xaxt = "n",
     yaxt = "n",
     xlim = range(tf),
     xaxs = "i",
     yaxs = "i")

axis(2, las = 1, cex.axis = 0.7, tcl = 0.3)

axis.POSIXct(1, at = x.ticks, format = "%H:%M", las = 0, cex.axis = 0.7, tcl = 0.3)

mtext("Depth (m)", side = 2, line = 2.5, cex = 1)

mtext("Time (UTC)", side = 1, line = 1.5, cex = 1)




## CLEAN PLOT WITH ALL CALLS

other_calls <- DTag_labels[
  (grepl("^CS\\s*3$|^CS\\s*23$", DTag_labels$label, ignore.case = TRUE)) |
    (grepl("BUZZ|PHS", DTag_labels$label, ignore.case = TRUE) & 
       grepl("3", DTag_labels$label)),
]

bin_plot <- DTag_Data_bins %>% filter(bin == 300)
tb <- bin_plot$tb
s  <- bin_plot$AngularDeviation
par(family = "serif", tcl = 0.3)
start_hour  <- as.numeric(format(min(tb), "%H"))
start_hour  <- start_hour - (start_hour %% 1)
start_align <- as.POSIXct(
  paste(format(min(tb), "%Y-%m-%d"), sprintf("%02d:00:00", start_hour)),
  tz = "UTC"
)
x.ticks <- seq(from = start_align, to = max(tb), by = "1 hours")
layout(matrix(c(1, 2), nrow = 2), heights = c(0.30, 0.70))

## PLOT 1 - ANGULAR DEVIATION
par(mar = c(0, 5, 1, 1), mgp = c(3, 0.3, 0))
plot(tb, s,
     type = "l", col = "#252525", lwd = 0.3,
     xlab = "", ylab = "", xaxt = "n", yaxt = "n",
     xlim = range(tb), xaxs = "i", yaxs = "r")
axis(2, las = 1, cex.axis = 0.85, tcl = 0.3)
mtext("Angular Deviation (°)", side = 2, line = 2.5, cex = 1)

## PLOT 2 - DEPTH
par(mar = c(4, 5, 1, 1), mgp = c(3, 0.3, 0))
depth_range <- range(-pf, na.rm = TRUE)
plot(tf, -pf,
     type = "l", col = "#949698", lwd = 0.3,
     xlab = "", ylab = "", xaxt = "n", yaxt = "n",
     xlim = range(tf), ylim = depth_range * c(1.05, 1.05),
     xaxs = "i", yaxs = "r")
axis(2, las = 1, cex.axis = 0.85, tcl = 0.3)

axis.POSIXct(1, at = x.ticks, format = "%H:%M",
             las = 0, cex.axis = 0.85, tcl = 0.3)
mtext("Depth (m)", side = 2, line = 2.5, cex = 1)
mtext("Time (UTC)", side = 1, line = 1.5, cex = 1)

y_asterisk <- depth_range[2] * 3
points(other_calls$time, rep(y_asterisk, nrow(other_calls)),
       pch = 8,
       col = "black",
       cex = 0.5,
       lwd = 2)

col_vals <- ifelse(grepl("LFS", events$label, ignore.case = TRUE), "#a6611a",
                   ifelse(grepl("Herding", events$label, ignore.case = TRUE), "#7b3294",
                          ifelse(grepl("Tailslap", events$label, ignore.case = TRUE), "#006d2c", "black")))

pch_vals <- ifelse(grepl("LFS", events$label, ignore.case = TRUE), 16,
                   ifelse(grepl("Herding", events$label, ignore.case = TRUE), 18,
                          ifelse(grepl("Tailslap", events$label, ignore.case = TRUE), 22, 1)))


depth_interp <- approx(x = tf, y = -pf, xout = events$time)$y


idx_LFS      <- grepl("LFS", events$label, ignore.case = TRUE)
idx_Herding  <- grepl("Herding", events$label, ignore.case = TRUE)
idx_Tailslap <- grepl("Tailslap", events$label, ignore.case = TRUE)


points(events$time[idx_LFS],
       depth_interp[idx_LFS],
       pch = 16,
       col = "#a6611a",
       cex = 1.3)


points(events$time[idx_Herding],
       depth_interp[idx_Herding],
       pch = 18,
       col = "#7b3294",
       cex = 1.5)

points(events$time[idx_Tailslap],
       depth_interp[idx_Tailslap],
       pch = 22,
       col = "#006d2c",
       cex = 1.3,
       lwd = 2)

legend(
  "bottomright",
  inset = c(0.02, 0.02),   # separación del borde (x, y)
  legend = c("LFS", "Herding", "Tailslap", "Other calls"),
  col = c("#a6611a", "#7b3294", "#006d2c", "black"),
  pch = c(16, 18, 22, 8),
  pt.lwd = c(1, 1, 3, 1),
  pt.cex = c(1.5, 1.5, 1.8, 1),
  text.font = 2,
  bty = "o",
  cex = 0.7
)

# ZOOM IN PLOT

# Introduce the time range!
start_zoom <- as.POSIXct(
  paste(format(min(tf), "2024-07-16"), "06:00:00"),
  tz = "UTC"
)

end_zoom <- as.POSIXct(
  paste(format(min(tf), "2024-07-16"), "07:00:00"),
  tz = "UTC"
)

keep_zoom <- tf >= start_zoom & tf <= end_zoom

tf_zoom <- tf[keep_zoom]
pf_zoom <- pf[keep_zoom]

events_zoom <- events[
  events$time >= start_zoom &
    events$time <= end_zoom,
]

event_idx_zoom <- sapply(events_zoom$time, function(t) {
  which.min(abs(tf_zoom - t))
})

x.ticks.zoom <- seq(
  from = start_zoom,
  to = end_zoom,
  by = "15 min"
)

par(family = "serif")

plot(
  tf_zoom,
  -pf_zoom,
  type = "l",
  col  = "#969696",
  lwd  = 2,
  xlab = "",
  ylab = "",
  xaxt = "n",
  yaxt = "n",
  xlim = c(start_zoom, end_zoom),
  ylim = range(-pf_zoom, na.rm = TRUE) * c(1.05, 1.05),
  xaxs = "i",
  yaxs = "r"
)


axis(2, las = 1, cex.axis = 1.2, tcl = 0.3)
axis.POSIXct(
  1,
  at = x.ticks.zoom,
  format = "%H:%M",
  cex.axis = 0.8
)

mtext("Depth (m)", side = 2, line = 2.5, cex = 1.5)
mtext("Time (UTC)", side = 1, line = 2, cex = 0.9)

col_vals <- ifelse(grepl("LFS", events$label, ignore.case = TRUE), "#a6611a",
                   ifelse(grepl("Herding", events$label, ignore.case = TRUE), "#7b3294",
                          ifelse(grepl("Tailslap", events$label, ignore.case = TRUE), "#006d2c", "black")))

pch_vals <- ifelse(grepl("LFS", events$label, ignore.case = TRUE), 16,
                   ifelse(grepl("Herding", events$label, ignore.case = TRUE), 18,
                          ifelse(grepl("Tailslap", events$label, ignore.case = TRUE), 22, 1)))


depth_interp <- approx(x = tf, y = -pf, xout = events$time)$y


idx_LFS      <- grepl("LFS", events$label, ignore.case = TRUE)
idx_Herding  <- grepl("Herding", events$label, ignore.case = TRUE)
idx_Tailslap <- grepl("Tailslap", events$label, ignore.case = TRUE)


points(events$time[idx_LFS],
       depth_interp[idx_LFS],
       pch = 16,
       col = "#a6611a",
       cex = 1.3)

points(events$time[idx_Herding],
       depth_interp[idx_Herding],
       pch = 18,
       col = "#7b3294",
       cex = 1.5)


points(events$time[idx_Tailslap],
       depth_interp[idx_Tailslap],
       pch = 22,
       col = "#006d2c",
       cex = 1.3,
       lwd = 2)
abline(
  h = axTicks(2),
  col = "grey85",
  lty = 1,
  lwd = 0.8
)



## SCATTER PLOT

tags_300 <- tags[tags$bin == 300, ]
lfs_plot <- lfs_match[lfs_match$bin == 300, ]


ggplot() +
  
  geom_point(data = tags_300[tags_300$Tag == "oo22_166a", ],
             aes(x = AngularDeviation, y = -MeanDepth, colour = "oo22_166a"), shape = 15, size = 2) +
  geom_point(data = tags_300[tags_300$Tag == "oo22_170a", ],
             aes(x = AngularDeviation, y = -MeanDepth, colour = "oo22_170a"), shape = 15, size = 2) +
  geom_point(data = tags_300[tags_300$Tag == "oo22_171a", ],
             aes(x = AngularDeviation, y = -MeanDepth, colour = "oo22_171a"), shape = 15, size = 2) +
  geom_point(data = tags_300[tags_300$Tag == "oo22_228a", ],
             aes(x = AngularDeviation, y = -MeanDepth, colour = "oo22_228a"), shape = 15, size = 2) +
  
  geom_point(data = tags_300[tags_300$Tag == "oo23_181a", ],
             aes(x = AngularDeviation, y = -MeanDepth, colour = "oo23_181a"), shape = 16, size = 2) +
  geom_point(data = tags_300[tags_300$Tag == "oo23_188a", ],
             aes(x = AngularDeviation, y = -MeanDepth, colour = "oo23_188a"), shape = 16, size = 2) +
  geom_point(data = tags_300[tags_300$Tag == "oo23_188b", ],
             aes(x = AngularDeviation, y = -MeanDepth, colour = "oo23_188b"), shape = 16, size = 2) +
  geom_point(data = tags_300[tags_300$Tag == "oo23_191a", ],
             aes(x = AngularDeviation, y = -MeanDepth, colour = "oo23_191a"), shape = 16, size = 2) +
  geom_point(data = tags_300[tags_300$Tag == "oo23_191b", ],
             aes(x = AngularDeviation, y = -MeanDepth, colour = "oo23_191b"), shape = 16, size = 2) +
  geom_point(data = tags_300[tags_300$Tag == "oo23_196a", ],
             aes(x = AngularDeviation, y = -MeanDepth, colour = "oo23_196a"), shape = 16, size = 2) +
  geom_point(data = tags_300[tags_300$Tag == "oo24_184a", ],
             aes(x = AngularDeviation, y = -MeanDepth, colour = "oo24_184a"), shape = 17, size = 2) +
  geom_point(data = tags_300[tags_300$Tag == "oo24_184b", ],
             aes(x = AngularDeviation, y = -MeanDepth, colour = "oo24_184b"), shape = 17, size = 2) +
  geom_point(data = tags_300[tags_300$Tag == "oo24_197a", ],
             aes(x = AngularDeviation, y = -MeanDepth, colour = "oo24_197a"), shape = 17, size = 2) +
  

  geom_point(data = lfs_plot,
             aes(x = AngularDeviation, y = -MeanDepth, colour = "LFS"),
             shape = 20, size = 4) +
  
  
  geom_text_repel(
    data = lfs_plot,
    aes(x = AngularDeviation, y = -MeanDepth, label = Tag),
    family = "serif",
    size = 2.5,
    fontface = "bold",
    bg.color = "white",
    bg.r = 0.12,
    box.padding = 0.15,
    point.padding = 0.1,
    segment.color = "grey40",
    min.segment.length = 0
  ) +
  
  scale_colour_manual("LEGEND",
                      breaks = c("oo22_166a", "oo22_170a", "oo22_171a", "oo22_228a",
                                 "oo23_181a", "oo23_188a", "oo23_188b", "oo23_191a",
                                 "oo23_191b", "oo23_196a", "oo24_184a", "oo24_184b",
                                 "oo24_197a", "LFS"),
                      values = c("oo22_166a" = "#41ae76", "oo22_170a" = "#238b45",
                                 "oo22_171a" = "#006d2c", "oo22_228a" = "#00441b",
                                 "oo23_181a" = "#9ebcda", "oo23_188a" = "#8c96c6",
                                 "oo23_188b" = "#8c6bb1", "oo23_191a" = "#88419d",
                                 "oo23_191b" = "#810f7c", "oo23_196a" = "#4d004b",
                                 "oo24_184a" = "#0570b0", "oo24_184b" = "#045a8d",
                                 "oo24_197a" = "#023858", "LFS" = "#de2d26")) +
  
  theme_minimal() +
  theme(text = element_text(family = "serif")) +
  labs(x = "Angular Deviation (°)", y = "Mean Depth (m)")



