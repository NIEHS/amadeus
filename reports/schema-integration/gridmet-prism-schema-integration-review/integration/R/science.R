# Adapter entry point. Shared runner calls these dataset-specific operations.
ordinary_values<-function(day,year)adapter$ordinary_values(day,year)
reference_observations<-function(windows)adapter$reference_observations(windows)
