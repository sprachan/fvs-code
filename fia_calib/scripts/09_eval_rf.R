# DESCRIPTION ==================================================================
#>
#> Purpose:
#> 
#> Outputs:
#> 
#> Notes: Help from Stack Exchange for getting OOB predictions:
#> https://stackoverflow.com/questions/75453420/how-to-obtain-tree-level-out-of-bag-predictions-from-a-random-forest-using-the
#> Data Sources: 
#> 
# ==============================================================================
library(ranger)
library(dplyr)
library(ggplot2)


# Train data ---
rf_data <- readRDS(file.path('data', 'rf_train_data.RDS'))

# Random Forests -----
mods <- c('v5', 'v5.0', 'v6', 'v7', 'v8.1')
r2 <- numeric(length(mods))

N <- nrow(rf_data)
oob_preds <- list(numeric(N), numeric(N), numeric(N), numeric(N), numeric(N))
imps <- list(v5 = NULL, v5.0 = NULL, v6 = NULL, v7 = NULL, v8.1 = NULL)
names(oob_preds) <- mods

for(i in seq_along(mods)){
  rf <- readRDS(file.path('model_outputs', paste0('err_rf_', mods[i], '.RDS')))
  r2[i] <- rf$r.squared
  imps[[i]] <- sort(importance(rf), decreasing = TRUE)
  inbag_counts <- do.call(cbind, rf$inbag.counts)
  preds <- predict(rf, rf_data, predict.all = TRUE)$predictions
  preds[inbag_counts > 0] <- NA # don't use in-bag to calculate prediction
  oob_preds[[i]] <- apply(preds, MARGIN = 1, FUN = mean, na.rm = TRUE)
}
rm(inbag_counts, preds, rf)


# Variable Importance ----
plot_imp <- function(imps, main = ''){
  plot(imps, type = 'h', xaxt = 'n', ylab = 'Impurity Importance',
       xlab = '', main = main)
  axis(side = 1, at = seq_along(names(imps)), labels = names(imps), las = 2,
       cex.axis = 0.75)
}

mapply(plot_imp, imps = imps, main = names(imps))

# MSE by model ----
errs <- lapply(oob_preds, \(x) x-rf_data$ldds_err)
mses <- sapply(errs, \(x) mean(x^2, na.rm = TRUE))

plot(seq_along(names(mses)), mses, xaxt = 'n', ylab = 'MSE', xlab = 'Version', type = 'b')
axis(side = 1, at = seq_along(names(mses)), labels = names(mses))

# MSE by species etc ----
err_data <- cbind(rf_data, errs) |>
  tidyr::pivot_longer(cols = c('v5', 'v5.0', 'v6', 'v7', 'v8.1'),
                      names_to = 'model', values_to = 'err')

ggplot(err_data)+
  geom_boxplot(aes(x = common_name, y = err))+
  facet_wrap(facets = vars(model))+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))

err_data |>
  summarize(mean_err = mean(err),
            sd_err = sd(err),
            .by = c(common_name, model)) |>
  ggplot()+
  geom_hline(aes(yintercept = 0))+
  geom_jitter(aes(x = common_name, y = mean_err, col = model),
              width = 0.1)+
  theme_bw()+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))+
  labs(x = 'Species', y = 'Mean MSE')

