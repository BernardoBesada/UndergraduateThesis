
min_max <- function(arr){
    return((arr - min(arr))/(max(arr) - min(arr)))
}

reverse_min_max <- function(arr){
    return((arr - max(arr))/(min(arr) - max(arr)))
}

spearman_cor <- function(x, y){
    rank_x <- rank(x, ties.method = "average")
    rank_y <- rank(y, ties.method = "average")
    return( cov(rank_x, rank_y)/(sd(rank_x)*sd(rank_y)))
}

spearman_cor_matrix <- function(mat){
    cor_matrix <- outer(
      colnames(mat), 
      colnames(mat), 
      Vectorize(function(i,j) spearman_cor(mat[, i], mat[,j]))
    )
    return(cor_matrix)
}

geomean <- function(arr){
    return(exp(mean(log(arr))))
}

CRITIC <- function(mat){
    stds <- apply(mat, 2, sd)
    cors_matrix <- spearman_cor_matrix(mat)
    conflict_measure <- apply(1-cors_matrix, 2, sum)
    info <- stds*conflict_measure
    return(info/sum(info))
}

MABAC <- function(mat, weights){
    weighted <- sweep((mat + 1), 2, weights, "*")
    border <- apply(weighted, 2, geomean)
    distance <- sweep(weighted, 2, border, "-")
    score <- apply(distance, 1, sum)
    return(score)
}

calculate_scores <- function(num_values, normalization){
    num_values[, !normalization] <- apply(num_values[, !normalization, drop = FALSE], 2, min_max)
    num_values[, normalization] <- apply(num_values[, normalization, drop = FALSE], 2, reverse_min_max)
    weights <- CRITIC(num_values)
    scores <- MABAC(num_values, weights)

    return(list("Criteria" = colnames(num_values), "Scores" = scores, "Weights" = weights))
}

optim_ratio <- function(cfw, cfs, area = c(1/1.84, 1/6.63), emiss = c(12.7, 40.07)){

    cv_function <- function(ratio, cfw, cfs) {
        s <- ratio * cfw + (1 - ratio) * cfs
        cv <-  (emiss[1]/max(emiss) + area[1]/max(area))*ratio + (emiss[2]/max(emiss) + area[2]/max(area))*(1-ratio) + (ratio*mean(cfw) + (1 - ratio)*mean(cfs))*sd(s)/mean(s)
        return(cv)
    }

    ratio <- optimize(cv_function, interval = c(0, 1), cfw = cfw, cfs = cfs)

    return(ratio)
}

process_file <- function(file_path, source_label) {
    df <- read_excel(file_path)
    
    # Extract filename and remove ".xlsx" extension
    file_name <- basename(file_path)
    alternative_id <- sub("\\.xlsx$", "", file_name)

    df <- df %>%
        select(1, 2) %>%
        rename(timestamp = 1, generation = 2) %>%
        mutate(
          timestamp = as_datetime(timestamp),
          alternative = sub("\\.xlsx$", "", basename(file_path)),
          hour_ = hour(timestamp),
          day_ = day(timestamp),
          month_ = month(timestamp)
        ) %>%
        filter(!(month(timestamp) == 2 & day(timestamp) == 29)) %>%
        group_by(alternative, month_, day_, hour_) %>%
        summarise(generation = median(generation, na.rm = TRUE), .groups = "drop")

    return(df)
}

process_folder <- function(folder_path, source_label) {
    files <- list.files(folder_path, pattern = "\\.xlsx$", full.names = TRUE)
    return(map_dfr(files, process_file, source_label))
}

get_ratios <- function(wind_data, solar_data){

    # Compute mean generation per alternative for wind
    mean_wind <- wind_data %>%
        group_by(alternative) %>%
        summarise(mean_generation = mean(generation, na.rm = TRUE)) %>%
        arrange(alternative)

    # Compute mean generation per alternative for solar
    mean_solar <- solar_data %>%
        group_by(alternative) %>%
        summarise(mean_generation = mean(generation, na.rm = TRUE)) %>%
        arrange(alternative)

    results_list <- list()
    for (nm in unique(wind_data$alternative)){
        ws <- wind_data %>% filter(alternative == nm) %>% pull(generation)
        ss <- solar_data %>% filter(alternative == nm) %>% pull(generation)
        ratio <- optim_ratio(ws, ss)
        res <- data.frame(alternative = nm, ratio = ratio$minimum)
        results_list[[nm]] <- res
    }

    results_df <- bind_rows(results_list)
    
    mean_solar <- mean_solar %>% rename(solar = mean_generation)
    mean_wind  <- mean_wind  %>% rename(wind  = mean_generation)

    combined_df <- mean_solar %>%
        inner_join(mean_wind, by = "alternative") %>%
        inner_join(results_df, by = "alternative")

    combined_df <- combined_df %>%
        mutate("Weighted capacity factor" = solar * (1 - ratio) + wind * ratio)

    return(combined_df)
}

join_df <- function(data_df, ratio_df){
    new_df <- inner_join(data_df, ratio_df %>% select(-wind, -solar, -ratio), by = setNames(names(ratio_df)[1], names(data_df)[1]))
    return(new_df)
}
