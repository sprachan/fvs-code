rf_data <- readRDS(file.path('data', 'rf_train_data.RDS'))

rf_data$PV_CODE <- as.factor(as.character(rf_data$PV_CODE))
rf_data$LOCATION <- as.factor(as.character(rf_data$LOCATION))
rf_data$forest_type_grp <- as.factor(as.character(rf_data$forest_type_grp))
rf_data$PHYSIO_REGION <- as.factor(as.character(rf_data$PHYSIO_REGION))
rf_data$common_name <- as.factor(rf_data$common_name)
rf_data$ecosection <- as.factor(rf_data$ecosection)
# rf_vars <- c('ldds_err',
#              'ELEVFT', 'SLOPE', 'PV_CODE', 'LOCATION', 'forest_type_grp',
#              'PHYSIO_REGION', 'common_name', 'ecosection', 'sasp', 'casp')

rf_vars <- c('ldds_err', 'ELEVFT', 'common_name', 'PHYSIO_REGION')
mini_data <- sample(which(rf_data$train&!rf_data$enc), 50)
train_data <- rf_data[mini_data, rf_vars]

rf_fit <- ranger::ranger(ldds_err ~ ., data = train_data,
                         mtry = 1, num.trees = 1000,
                         importance = 'impurity',
                         keep.inbag = TRUE,
                         respect.unordered.factors = 'partition')
print('fit random forest with ranger')
saveRDS(rf_fit, file = 'test_outputs/mini_data_rf.RDS')
