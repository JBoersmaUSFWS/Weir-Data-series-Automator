library(dplyr)
library(gt)

# ==============================================
# Starting point: group1, group2, group3, group4
# ==============================================
ASL_species_table <- function(group1, group2, group3, group4) {
# Step 3: Create "Age" column as character
tab1 <- group1 %>%
  mutate(
    Age = as.character(Total_age)
  ) %>%
  select(Species, Sex, Age, n, a, p_hat, se_p, N_hat, se_N, mu_bar, se_mu_bar,Range)

tab2 <- group2 %>%
  mutate(
    Age = "Total"
  ) %>%
  select(Species, Sex, Age, n, a, p_hat, se_p, N_hat, se_N, mu_bar, se_mu_bar,Range)

tab3 <- group3 %>%
  mutate(
    Age = as.character(Total_age),
    Sex = "Total"
  ) %>%
  select(Species, Sex, Age, n, a, p_hat, se_p, N_hat, se_N, mu_bar, se_mu_bar,Range)

tab4 <- group4 %>%
  mutate(
    Sex = "Total",
    Age = "Total"
  ) %>%
  select(Species, Sex, Age, n, a, p_hat, se_p, N_hat, se_N, mu_bar, se_mu_bar,Range)

# Step 4: Combine all
combined <- bind_rows(tab1, tab3, tab2, tab4)

# Step 5: Fix Sex labels
combined <- combined %>%
  mutate(
    Sex = ifelse(Sex == "F", "Female", ifelse(Sex == "M", "Male", ifelse(Sex == "Total", "Total", Sex)))
  )

# Step 6: Prepare table function ------------------------------------
prepare_species_table <- function(df_species) {
  
  # Get sex-level total rows
  sex_totals <- df_species %>%
    filter(Age == "Total" & Sex != "Total") %>%
    mutate(
      Group = paste(Sex, "Total"),
      Sex = "",
      Age = ""
    )

  # Get age-level rows
  age_rows <- df_species %>%
    filter(Age != "Total" & Sex != "Total") %>%
    mutate(Group = "")
  
  # Get total age-level rows
  Total_rows <- df_species %>%
    filter(Age != "Total" & Sex == "Total") %>%
    mutate(Group = "")
  
  # Grand total row
  grand_total <- df_species %>%
    filter(Sex == "Total" & Age == "Total") %>%
    mutate(
      Group = "Grand Total",
      Sex = "",
      Age = ""
    )
  
  # Combine: each sex total followed by its ages
  combined_table <- tibble()
  
  # Female age rows first
  female_age_rows <- age_rows %>% filter(Sex == "Female") %>% arrange(as.numeric(Age))
  combined_table <- bind_rows(combined_table, female_age_rows)
  
  # Female Total row next
  female_total_row <- sex_totals %>% filter(grepl("Female", Group))
  combined_table <- bind_rows(combined_table, female_total_row)
  
  # Male age rows next
  male_age_rows <- age_rows %>% filter(Sex == "Male") %>% arrange(as.numeric(Age))
  combined_table <- bind_rows(combined_table, male_age_rows)
  
  # Male Total row
  male_total_row <- sex_totals %>% filter(grepl("Male", Group))
  combined_table <- bind_rows(combined_table, male_total_row)
  
  unk_total_row <- sex_totals %>% filter(grepl("Unknown", Group))
  combined_table <- bind_rows(combined_table, unk_total_row)
  
  # Total age rows next
  Total_age_rows <- Total_rows %>% filter(Sex == "Total") 
  combined_table <- bind_rows(combined_table, Total_age_rows)
  
  # Finally grand total
  combined_table <- bind_rows(combined_table, grand_total)
  
  # Format columns
  combined_table <- combined_table %>%
    mutate(
      n = ifelse(is.na(n), "", as.character(as.integer(n))),
      p_hat = round(p_hat,2),
      se_p = round(se_p, 3),
      N_hat = round(N_hat),
      se_N = round(se_N, 1),
      mu_bar = round(mu_bar),
      se_mu_bar = round(se_mu_bar, 1),
      Range = Range,
      a = a
    ) %>%
    select(Group, Sex, Age, n, p_hat, se_p, N_hat, se_N, mu_bar, se_mu_bar,Range) %>%
    rename(
      "̂p" = p_hat,
      "SE(̂p)" = se_p,
      "N̂" = N_hat,
      "SE(N̂)" = se_N,
      "μ̂" = mu_bar,
      "SE(μ̂)" = se_mu_bar,
      "Range" = Range
    )

  # Build gt table
  gt_tbl <- combined_table %>%
    gt(rowname_col = "Group") %>%
    #tab_header(title = md(paste0(unique(df_species$Species), " Salmon"))) %>%
    opt_align_table_header(align = "left")%>%
    tab_footnote(
      footnote = paste0("Samples with incomplete age, sex or length data were excluded from this analysis: (n=", 
                        max(df_species$a,na.rm=T),')'),
      locations = cells_column_labels(columns = n)) %>%
    cols_label(
      Sex = "Sex",
      Age = "Age",
      n = "n",
      `̂p` = md("$\\hat{p}$"),
      `SE(̂p)` = md("$SE(\\hat{p})$"),
      `N̂` = md("$\\hat{N}$"),
      `SE(N̂)` = md("$SE(\\hat{N})$"),
      `μ̂` = md("$\\hat{\\mu}$"),
      `SE(μ̂)` = md("$SE(\\hat{\\mu})$"),
      `Range` = "Range"
    ) %>%
    tab_spanner(
      label = "Sample Size",
      columns = c(n)
    ) %>%
    tab_spanner(
      label = "Estimated Escapement",
      columns = c(`̂p`, `SE(̂p)`,`N̂`, `SE(N̂)`)
    ) %>%
    tab_spanner(
      label = "Mid-eye to fork length (mm)",
      columns = c(`μ̂`, `SE(μ̂)`, `Range`)
    ) %>%
    cols_align(align = "center", columns = everything()) %>%
    fmt_missing(everything(), missing_text = "") %>%
    tab_style(
      style = cell_text(weight = "bold"),
      locations = cells_row_groups()
    )%>%
    # Remove lines under each row
    tab_options(
      data_row.padding = px(1),
      stub.border.width = px(0),
      table_body.hlines.style = "none",
      table_body.hlines.width = 0,
      row_group.border.top.style = "solid",
      row_group.border.top.width = px(1),
      row_group.border.bottom.style = "solid",
      row_group.border.bottom.width = px(1)
    ) 
  return(gt_tbl)
}

# Step 7: Loop through species and generate tables ----------------------
species_list <- unique(combined$Species)

species_tables <- lapply(species_list, function(sp) {
  df_sp <- combined %>% filter(Species == sp)
  prepare_species_table(df_sp)
})
}


create_passage_summary_table <- function(Esc_data, 
                                         chunk_size = NULL, 
                                         col_chunk_size = NULL,
                                         vwidth = 1000, 
                                         vheight = 1500, 
                                         zoom = 2, 
                                         expand = 5) {
  library(dplyr)
  library(tidyr)
  library(forcats)
  library(gt)
  library(lubridate)
  library(purrr)
  
  # Step 1: Prepare long format data
  long_passage_data <- Esc_data %>%
    select(Species, Date, True_esc) %>%
    filter(!is.na(True_esc)) %>%
    mutate(Count = True_esc) %>%
    group_by(Species) %>%
    mutate(cs = cumsum(Count),
           cPr = cs / max(cs)) %>%
    ungroup() %>%
    mutate(Species = fct_recode(Species, "Dolly Varden" = "DV")) %>%
    filter(Species != "Unk") %>%
    mutate(Species = fct_drop(Species))
  
  species_levels <- levels(long_passage_data$Species)
  
  species_display_lookup <- c(
    "Dolly Varden" = "Dolly Varden",
    "Chinook" = "Chinook Salmon",
    "Chum" = "Chum Salmon",
    "Pink" = "Pink Salmon",
    "Coho" = "Coho Salmon",
    "Sockeye" = "Sockeye Salmon"
  )
  
  summary_table <- long_passage_data %>%
    group_by(Species, Date) %>%
    summarise(Daily_Count = sum(Count), .groups = "drop") %>%
    group_by(Species) %>%
    arrange(Date) %>%
    mutate(
      Cumulative_Count = cumsum(Daily_Count),
      Cumulative_Proportion = Cumulative_Count / max(Cumulative_Count)
    ) %>%
    ungroup() %>%
    mutate(Species = fct_drop(Species))
  
  start_date <- summary_table %>%
    filter(Cumulative_Proportion > 0) %>%
    slice(1) %>%
    pull(Date)
  
  end_date <- summary_table %>%
    group_by(Date) %>%
    summarise(all_one = all(Cumulative_Proportion == 1), .groups = "drop") %>%
    filter(all_one) %>%
    slice_tail(n = 1) %>%
    pull(Date)
  
  summary_table_filtered <- summary_table %>%
    filter(Date >= start_date, Date <= end_date)
  
  final_table <- summary_table_filtered %>%
    select(Species, Date, Daily_Count, Cumulative_Count, Cumulative_Proportion) %>%
    pivot_wider(
      names_from = Species,
      values_from = c(Daily_Count, Cumulative_Count, Cumulative_Proportion),
      names_sep = "_"
    ) %>%
    arrange(Date)
  
  RunTime <- long_passage_data %>%
    mutate(Date = as.Date(Date)) %>%
    group_by(Species) %>%
    summarise(
      q1 = max(Date[cPr <= 0.25], na.rm = TRUE) + days(1),
      q2 = max(Date[cPr <= 0.5], na.rm = TRUE) + days(1),
      q3 = max(Date[cPr <= 0.75], na.rm = TRUE) + days(1),
      .groups = "drop"
    ) %>%
    filter(!is.na(q1) & !is.na(q2) & !is.na(q3))
  
  build_gt_table <- function(data_chunk) {
    gt_table <- data_chunk %>%
      gt(rowname_col = "Date") %>%
      fmt_date(columns = vars(Date), date_style = 28) %>%
      fmt_number(columns = contains("Daily_Count"), sep_mark = ",", decimals = 0) %>%
      fmt_number(columns = contains("Cumulative_Count"), sep_mark = ",", decimals = 0) %>%
      fmt_number(columns = contains("Cumulative_Proportion"), decimals = 3) %>%
      cols_align(align = "center", columns = everything()) %>%
      tab_options(
        table_body.hlines.style = "none",
        table_body.hlines.width = 0,
        data_row.padding = px(0),
        table.margin.right = px(5),
        table.layout = "fixed", table.width = pct(100)
      )
    
    sp_in_chunk <- unique(gsub(".*_", "", names(data_chunk)[-1]))
    sp_in_chunk <- intersect(species_levels, sp_in_chunk)
    
    for (sp in sp_in_chunk) {
      label <- species_display_lookup[[sp]]
      if (is.null(label)) label <- sp
      col_prefix <- paste0("_", sp)
      gt_table <- gt_table %>%
        tab_spanner(
          label = label,
          columns = matches(paste0("Daily_Count", col_prefix, "|Cumulative_Count", col_prefix, "|Cumulative_Proportion", col_prefix))
        ) %>%
        cols_label(
          !!paste0("Daily_Count_", sp) := "Daily Count",
          !!paste0("Cumulative_Count_", sp) := "Cumulative Count",
          !!paste0("Cumulative_Proportion_", sp) := "Cumulative Proportion"
        )
    }
    
    species_lookup <- setNames(
      paste0("Cumulative_Proportion_", species_levels),
      species_levels
    )
    
    for (i in 1:nrow(RunTime)) {
      sp <- RunTime$Species[i]
      col_name <- species_lookup[[sp]]
      if (!(col_name %in% colnames(data_chunk))) next
      
      q1_date <- RunTime$q1[i]
      q2_date <- RunTime$q2[i]
      q3_date <- RunTime$q3[i]
      
      rows_range <- data_chunk$Date >= q1_date & data_chunk$Date <= q3_date
      row_q1 <- data_chunk$Date == q1_date
      row_q2 <- data_chunk$Date == q2_date
      row_q3 <- data_chunk$Date == q3_date
      
      gt_table <- gt_table %>%
        tab_style(style = cell_borders(sides = c("left", "right"), color = "black", weight = px(2)),
                  locations = cells_body(columns = all_of(col_name), rows = rows_range)) %>%
        tab_style(style = cell_borders(sides = "top", color = "black", weight = px(2)),
                  locations = cells_body(columns = all_of(col_name), rows = row_q1)) %>%
        tab_style(style = cell_borders(sides = "bottom", color = "black", weight = px(2)),
                  locations = cells_body(columns = all_of(col_name), rows = row_q3)) %>%
        tab_style(style = cell_borders(sides = "all", color = "black", weight = px(3)),
                  locations = cells_body(columns = all_of(col_name), rows = row_q2))
    }
    
    return(gt_table)
  }
  
  get_species_colnames <- function(species_subset) {
    purrr::map(species_subset, function(sp) {
      paste0(c("Daily_Count_", "Cumulative_Count_", "Cumulative_Proportion_"), sp)
    }) %>% unlist()
  }
  
  # --------- Combined chunking logic ---------
  if (!is.null(col_chunk_size) && !is.null(chunk_size)) {
    species_chunks <- split(species_levels, ceiling(seq_along(species_levels) / col_chunk_size))
    
    image_paths <- flatten(imap(species_chunks, function(species_subset, i) {
      selected_cols <- c("Date", get_species_colnames(species_subset))
      chunk_table <- final_table[, selected_cols, drop = FALSE]
      
      row_chunks <- split(seq_len(nrow(chunk_table)), ceiling(seq_along(1:nrow(chunk_table)) / chunk_size))
      
      imap(row_chunks, function(rows, j) {
        chunk <- chunk_table[rows, , drop = FALSE]
        gt_chunk <- build_gt_table(chunk)
        tmp_file <- tempfile(fileext = paste0("_gt_rowcol_chunk_", i, "_", j, ".png"))
        gtsave(gt_chunk, filename = tmp_file, vwidth = vwidth, vheight = vheight, expand = expand, zoom = zoom)
        return(tmp_file)
      })
    }))
    
    return(image_paths)
    
  } else if (!is.null(col_chunk_size)) {
    species_chunks <- split(species_levels, ceiling(seq_along(species_levels) / col_chunk_size))
    image_paths <- imap(species_chunks, function(species_subset, i) {
      selected_cols <- c("Date", get_species_colnames(species_subset))
      chunk_table <- final_table[, selected_cols, drop = FALSE]
      gt_chunk <- build_gt_table(chunk_table)
      tmp_file <- tempfile(fileext = paste0("_gt_colchunk_", i, ".png"))
      gtsave(gt_chunk, filename = tmp_file, vwidth = vwidth, vheight = vheight, expand = expand, zoom = zoom)
      return(tmp_file)
    })
    return(image_paths)
    
  } else if (!is.null(chunk_size)) {
    row_chunks <- split(seq_len(nrow(final_table)), ceiling(seq_along(1:nrow(final_table)) / chunk_size))
    image_paths <- imap(row_chunks, function(rows, i) {
      chunk <- final_table[rows, ]
      gt_chunk <- build_gt_table(chunk)
      tmp_file <- tempfile(fileext = paste0("_gt_rowchunk_", i, ".png"))
      gtsave(gt_chunk, filename = tmp_file, vwidth = vwidth, vheight = vheight, expand = expand, zoom = zoom)
      return(tmp_file)
    })
    return(image_paths)
    
  } else {
    return(build_gt_table(final_table))
  }
}

Stratified_ASL_species_table <- function(group1, group2, group3, group4) {
  library(dplyr)
  library(gt)
  
  # Combine all four groups with proper Age/Sex values
  tab1 <- group1 %>%
    mutate(Age = as.character(Total_age))
  
  tab2 <- group2 %>%
    mutate(Age = "Total")
  
  tab3 <- group3 %>%
    mutate(Age = as.character(Total_age), Sex = "Total")
  
  tab4 <- group4 %>%
    mutate(Sex = "Total", Age = "Total")
  
  combined <- bind_rows(tab1, tab3, tab2, tab4) %>%
    mutate(
      Sex = case_when(
        Sex == "F" ~ "Female",
        Sex == "M" ~ "Male",
        TRUE ~ Sex
      )
    )
  
  # ==== PREPARE TABLE FUNCTION (your existing code) ======================
  prepare_species_table <- function(df_species) {
    sex_totals <- df_species %>%
      filter(Age == "Total" & Sex != "Total") %>%
      mutate(Group = paste(Sex, "Total"), Sex = "", Age = "")
    
    age_rows <- df_species %>%
      filter(Age != "Total" & Sex != "Total") %>%
      mutate(Group = "")
    
    total_rows <- df_species %>%
      filter(Age != "Total" & Sex == "Total") %>%
      mutate(Group = "")
    
    grand_total <- df_species %>%
      filter(Sex == "Total" & Age == "Total") %>%
      mutate(Group = "Grand Total", Sex = "", Age = "")
    
    combined_table <- bind_rows(
      age_rows %>% filter(Sex == "Female") %>% arrange(as.numeric(Age)),
      sex_totals %>% filter(grepl("Female", Group)),
      age_rows %>% filter(Sex == "Male") %>% arrange(as.numeric(Age)),
      sex_totals %>% filter(grepl("Male", Group)),
      sex_totals %>% filter(grepl("Unknown", Group)),
      total_rows,
      grand_total
    )
    
    combined_table <- combined_table %>%
      mutate(
        n = ifelse(is.na(n), "", as.character(as.integer(n))),
        p_hat = round(p_hat, 2),
        se_p = round(se_p, 3),
        N_hat = round(N_hat),
        se_N = round(se_N, 1),
        mu_bar = round(mu_bar),
        se_mu_bar = round(se_mu_bar, 1),
        a = a
      ) %>%
      select(Group, Sex, Age, n, p_hat, se_p, N_hat, se_N, mu_bar, se_mu_bar, Range) %>%
      rename(
        "̂p" = p_hat,
        "SE(̂p)" = se_p,
        "N̂" = N_hat,
        "SE(N̂)" = se_N,
        "μ̂" = mu_bar,
        "SE(μ̂)" = se_mu_bar
      ) %>%
      gt(rowname_col = "Group") %>%
      opt_align_table_header(align = "left") %>%
      tab_footnote(
        footnote = paste0("Samples with incomplete age, sex or length data were excluded from this analysis: (n=",
                          max(df_species$a, na.rm = TRUE), ")"),
        locations = cells_column_labels(columns = n)
      ) %>%
      cols_label(
        Group = "FUCK",
        Sex = "Sex",
        Age = "Age",
        n = "n",
        `̂p` = md("$\\hat{p}$"),
        `SE(̂p)` = md("$SE(\\hat{p})$"),
        `N̂` = md("$\\hat{N}$"),
        `SE(N̂)` = md("$SE(\\hat{N})$"),
        `μ̂` = md("$\\hat{\\mu}$"),
        `SE(μ̂)` = md("$SE(\\hat{\\mu})$"),
        Range = "Range"
      ) %>%
      
      tab_spanner(label = "Sample Size", columns = c(n)) %>%
      tab_spanner(label = "Estimated Escapement", columns = c(`̂p`, `SE(̂p)`, `N̂`, `SE(N̂)`)) %>%
      tab_spanner(label = "Mid-eye to fork length (mm)", columns = c(`μ̂`, `SE(μ̂)`, Range)) %>%
      cols_align(align = "center", columns = everything()) %>%
      fmt_missing(everything(), missing_text = "") %>%
      tab_style(
        style = cell_text(weight = "bold"),
        locations = cells_row_groups()
      ) %>%
      tab_options(
        data_row.padding = px(1),
        stub.border.width = px(0),
        table_body.hlines.style = "none",
        table_body.hlines.width = 0,
        row_group.border.top.style = "solid",
        row_group.border.top.width = px(1),
        row_group.border.bottom.style = "solid",
        row_group.border.bottom.width = px(1)
      )
    
    return(combined_table)
  }
  
  # ==== LOOP OVER STRATA AND SPECIES =====================================
  strata_species_tables <- combined %>%
    split(.$strata) %>%
    lapply(function(df_stratum) {
      df_stratum %>%
        split(.$Species) %>%
        lapply(prepare_species_table)
    })
  
  return(strata_species_tables)
}

