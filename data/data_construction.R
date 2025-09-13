# Setup -------------------------------------------------------------------

## Set working directory
setwd("../Replication")

# Create example data -----------------------------------------------------
z <- c(rep(x = 0, times = 3425),
       rep(x = 1, times = 2575))
y <- NA
y[which(z == 0)] <- c(rep(x = 0, times = 1440), rep(x = 1, times = 1985))
y[which(z == 1)] <- c(rep(x = 0, times = 1223), rep(x = 1, times = 1352))

example_data <- data.frame(z, y)

write.table(x = example_data,
            file = "data/example_data.tab",
            sep = "\t",
            row.names = FALSE,
            col.names = TRUE)
save(example_data, file = "data/example_data.RData")