
gc()
cat('data i/o')
system.time({
rf_data <- readRDS(file.path('data', 'rf_train_data.RDS'))

rf_data$dominant_sp <- as.factor(as.character(rf_data$dominant_sp))
rf_data$LOCATION <- as.factor(as.character(rf_data$LOCATION))
rf_data$forest_type_grp <- as.factor(as.character(rf_data$forest_type_grp))
rf_data$PHYSIO_REGION <- as.factor(as.character(rf_data$PHYSIO_REGION))
rf_data$common_name <- as.factor(rf_data$common_name)
rf_data$ecosection <- as.factor(rf_data$ecosection)

rf_vars <- c('ldds_err', 
             'sasp', 'casp', 'SLOPE', 'ELEVFT',
             'dominant_sp', 'LOCATION', 'forest_type_grp', 'PHYSIO_REGION',
             'ecosection', 'common_name')

train_data <- rf_data[rf_data$train&!rf_data$enc, rf_vars]
mtry <- 3
n_trees <- 1
})

# from Claude: get # of allocated CPUs, default to 1 if not on Slurm or
#> cpus-per-task not set.
n_cpus <- as.integer(Sys.getenv('SLURM_CPUS_PER_TASK', unset = '1')) 

cat('Timing ', n_trees, 'tree run with full training data and ', n_cpus, 'CPUs \n')
system.time({
	rf <- ranger::ranger(ldds_err ~ .,
                     data = train_data,
                     num.trees = n_trees,
                     mtry = mtry,
                     importance = 'impurity',
                     respect.unordered.factors = 'partition',
                     keep.inbag = TRUE,
                     verbose = TRUE,
		     num.threads = n_cpus)
})
