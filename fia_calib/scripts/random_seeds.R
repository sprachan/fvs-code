seeds <- sample(1:1e6, size = 2500, replace = FALSE)
df <- data.frame(seeds = seeds)

write.csv(df, file = file.path('data', 'run_seeds.csv'), row.names = FALSE)
