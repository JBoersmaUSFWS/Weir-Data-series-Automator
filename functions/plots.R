library(grid)
library(scales)
library(ggplot2)
library(dplyr)
library(purrr)
library(patchwork)
#' @export

plot_passage_species <- function(species_name, Esc_data, Total_Pred_df) {
  
  # Filter for this species
  df <- Esc_data %>% mutate(Species = fct_recode(Species, "Dolly Varden" = "DV"))%>%
  filter(Species == species_name)
  total_row <- Total_Pred_df %>%
    mutate(Species = fct_recode(Species, "Dolly Varden" = "DV"))%>%
    filter(Species == species_name)

  # Convert Date if needed
  df <- df %>% mutate(Date = as.Date(Date))

  # Calculate cumulative passage numbers for legend text
  obs_total <- sum(df$Obs, na.rm = TRUE)
  pred_total <- round(sum(df$est, na.rm = TRUE))
  pred_total_LCI <- round(sum(df$True_LCI, na.rm = TRUE)-sum(df$Obs, na.rm = TRUE))
  pred_total_UCI <- round(sum(df$True_UCI, na.rm = TRUE)-sum(df$Obs, na.rm = TRUE))
  pred_LCI <- round(total_row$Total_Pred_LCI)
  pred_UCI <- round(total_row$Total_Pred_UCI)
  total_pred <- round(total_row$Total_Pred)
  
  # Plot
  main_plot <-ggplot(df, aes(x = Date)) +
    geom_bar(aes(y = Obs), stat = "identity", fill = "black", width = 0.7) +
    geom_bar(aes(y = est), stat = "identity", color = "black", fill = NA, width = 0.7) +
    geom_errorbar(aes(ymin = True_LCI, ymax = True_UCI), width = 0.2) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
    labs(
      y = expression("Daily " * hat(N) * " ± 95% CI"),
      x = "Date",
      #title = paste(species_name, "Passage"),
      #subtitle = bquote(
        #"Total Passage (" * hat(N) * "): " * .(comma(total_pred, accuracy = 1)) *
          #" (95% CI: " * .(comma(pred_LCI, accuracy = 1)) * " - " * .(comma(pred_UCI, accuracy = 1)) * ")"
     # )
    ) +
    theme_minimal(base_size = 7) +
    theme_bw() +
    theme(panel.grid = element_blank(),
          axis.text.x = element_text(angle = 45, hjust = 1))
  
  df_sp <- Esc_data%>% mutate(Species = fct_recode(Species, "Dolly Varden" = "DV"))%>%
    filter(Species == species_name)%>%
    arrange(Date) %>%
    mutate(cum_obs = cumsum(True_esc),
           cum_prop = cum_obs / sum(True_esc, na.rm = TRUE),
           Cum_p_est = cumsum(Pred) / sum(Pred),
           Cum_p_LCI = cumsum(True_LCI) / sum(True_LCI),
           Cum_p_UCI  = cumsum(True_LCI) / sum(True_UCI)
           ) %>%
    ungroup()
  
  inset_plot <- ggplot(df_sp, aes(x = as.Date(Date), y = cum_prop)) +
    geom_line(size = 1) +
    #geom_ribbon(aes(ymin = Cum_p_LCI, ymax = Cum_p_UCI, fill = "Predicted 95% CI"), alpha = 0.2) +
    #geom_line(aes(y = Cum_p_est, color = "Predicted"), size = 0.8) +
    #scale_fill_manual(name = "Ribbon", values = c("Predicted 95% CI" = "gray")) +
    theme_minimal(base_size = 7) +
    labs(x = NULL, y = "Cumulative Proportion") +
    theme_minimal(base_size = 7) +
    theme(
      legend.position = "none",
      panel.grid = element_blank(),
      axis.text.x = element_text(angle = 45, hjust = 1),
      axis.title.y = element_text(size = 7),
      plot.margin = margin(2, 2, 2, 2)
    )

  inset_grob <- ggplotGrob(inset_plot)
  # Auto-pick inset position
  y_max <- max(df_sp$Obs, na.rm = TRUE)
  x_min <- min(as.Date(df_sp$Date))
  x_max <- max(as.Date(df_sp$Date))
  
  x_range <- as.numeric(x_max - x_min)
  
  # Define inset width/height (in data units)
  inset_width_days <- x_range * 0.3
  inset_xmin <- x_max - inset_width_days
  inset_xmax <- x_max
  
  inset_height <- y_max * 0.4
  inset_ymin <- y_max * 0.5
  inset_ymax <- inset_ymin + inset_height
  
  # Add inset
  final_plot <- main_plot +
    annotation_custom(
      grob = inset_grob,
      xmin = inset_xmin,
      xmax = inset_xmax,
      ymin = inset_ymin,
      ymax = inset_ymax
    )+
    theme(panel.grid = element_blank())+
    annotate("text", x = x_min, y = y_max * 0.95, label = "⬛ Observed", hjust = 0, size = 3) +
    annotate("text", x = x_min, y = y_max * 0.90, label = "▭ Predicted", hjust = 0, size = 3) +
    annotate("text", x = x_min, y = y_max * 0.85, label = "│ 95% CI", hjust = 0, size = 3)
  
  return(final_plot)
}

plot_passage_species_S_S <- function(species_name, Esc_data, Total_Pred_df) {
  library(ggplot2)
  library(dplyr)
  library(forcats)
  library(scales)
  library(patchwork)
  
  # Prepare data
  df <- Esc_data %>%
    mutate(Species = fct_recode(Species, "Dolly Varden" = "DV")) %>%
    filter(Species == species_name) %>%
    mutate(Date = as.Date(Date))
  
  total_row <- Total_Pred_df %>%
    mutate(Species = fct_recode(Species, "Dolly Varden" = "DV")) %>%
    filter(Species == species_name)
  df_stacked <- df %>%
    mutate(Unobserved = pmax(est - Obs, 0)) %>%
    select(Date, Obs, Unobserved) %>%
    pivot_longer(cols = c("Obs", "Unobserved"), names_to = "Type", values_to = "Count")
  
  main_plot <- ggplot(df_stacked, aes(x = Date, y = Count, fill = Type)) +
    geom_bar(stat = "identity", width = 0.7, color = "black") +
    geom_errorbar(data = df, aes(x = Date, ymin = True_LCI, ymax = True_UCI),
                  inherit.aes = FALSE, width = 0.2) +
    scale_fill_manual(values = c("Obs" = "black", "Unobserved" = "white")) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
    labs(
      y = expression("Daily " * hat(N) * " ± 95% CI"),
      x = "Date"
    ) +
    theme_minimal(base_size = 7) +
    theme(panel.grid = element_blank(),
          legend.position = "none",
          axis.text.x = element_text(angle = 45, hjust = 1)) +
    annotate("text", x = min(df$Date), y = max(df$Obs, na.rm = TRUE) * 0.95, label = "⬛ Observed", hjust = 0, size = 3) +
    annotate("text", x = min(df$Date), y = max(df$Obs, na.rm = TRUE) * 0.90, label = "▭ Predicted", hjust = 0, size = 3) +
    annotate("text", x = min(df$Date), y = max(df$Obs, na.rm = TRUE) * 0.85, label = "│ 95% CI", hjust = 0, size = 3)
  
  # Cumulative plot data
  df_sp <- df %>%
    arrange(Date) %>%
    mutate(
      cum_obs = cumsum(True_esc),
      cum_prop = cumsum(True_esc) / sum(True_esc),
      Cum_p_est = cumsum(Pred) / sum(Pred),
      Cum_p_LCI = cumsum(True_LCI) / sum(True_LCI),
      Cum_p_UCI  = cumsum(True_UCI) / sum(True_UCI)
    )
  
  # Cumulative proportion plot with legend
  inset_plot <- ggplot(df_sp, aes(x = Date)) +
    geom_line(aes(y = cum_prop, color = "Observed"), size = 0.8) +
    geom_ribbon(aes(ymin = Cum_p_LCI, ymax = Cum_p_UCI, fill = "Predicted 95% CI"), alpha = 0.2) +
    geom_line(aes(y = Cum_p_est, color = "Predicted"), size = 0.8) +
    scale_color_manual(name = "Line", values = c("Observed" = "black", "Predicted" = "gray")) +
    scale_fill_manual(name = "Ribbon", values = c("Predicted 95% CI" = "black")) +
    #guides(fill = guide_legend(order = 1), color = guide_legend(order = 2)) +
    labs(x = "Date", y = "Cumulative Proportion") +
    theme_minimal(base_size = 7) +
    theme(
      legend.position = "none",
      panel.grid = element_blank(),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
  
  # Combine
  final_plot <- main_plot + inset_plot + plot_layout(ncol = 2, widths = c(2, 2))
  
  return(final_plot)
}



#' @export
create_species_combined_plots <- function(Strata, Strata_sex, Strata_Age) {
  
  # X-bar plot list
  Strata <- Strata %>% ungroup()
  
  strata_list_Xbar <- Strata %>%
    group_by(Species) %>%
    group_split()
  
  X_bar_plot_list <- strata_list_Xbar %>%
    set_names(map_chr(., ~ unique(.x$Species))) %>%
    map(~ {
      ggplot(.x, aes(x = factor(strata), y = mu_bar)) +
        geom_point(size = 3) +
        geom_errorbar(aes(ymin = mu_bar - se_mu_bar, ymax = mu_bar + se_mu_bar), width = 0.2) +
        labs(x = "Strata", y = bquote(hat(mu) * " (mm, ±SE)") )+
        theme_minimal() +
        theme(axis.text.x = element_text(angle = 45, hjust = 1))
    })
  
  # Sex plot list (stacked with text labels using group name, grayscale, no legend)
  Strata_sex <- Strata_sex %>% ungroup()
  
  strata_list_sex <- Strata_sex %>%
    group_by(Species) %>%
    group_split()
  
  Sex_plot_list <- strata_list_sex %>%
    set_names(map_chr(., ~ unique(.x$Species))) %>%
    map(~ {
      .x <- .x %>%
        mutate(Sex_symbol = ifelse(Sex == "M", "\u2642", "\u2640"))
      
      # Calculate stacked total per strata for error bar
      stacked_summaries <- .x %>%
        group_by(strata) %>%
        summarise(
          total_N = sum(N_hat),
          total_se = sqrt(sum(se_N^2)),
          ymin = pmax(total_N - total_se, 0),
          ymax = total_N + total_se,
          .groups = "drop"
        )
      
      ggplot(.x, aes(x = factor(strata), y = N_hat, fill = Sex)) +
        geom_bar(stat = "identity", position = "stack", color = "gray30", alpha = 0.6) +
        geom_text(aes(label = ifelse(N_hat > 0, Sex_symbol, "")),
                  position = position_stack(vjust = 0.5), size = 5) +
   
        scale_fill_grey(start = 0.2, end = 0.8) +
        labs(x = "Strata", y = bquote(hat(N))) +
        theme_minimal() +
        theme(axis.text.x = element_text(angle = 45, hjust = 1),
              legend.position = "none")
    })

  # Age plot list (stacked with text labels using age group, grayscale, no legend)
  Strata_Age <- Strata_Age[which(!is.na(Strata_Age$mu_bar)|Strata_Age$Species=="Unk"),] %>% 
    ungroup()
  
  strata_list_age <- Strata_Age %>%
    group_by(Species) %>%
    group_split()
  
  Age_plot_list <- strata_list_age %>%
    set_names(map_chr(., ~ unique(.x$Species))) %>%
    map(~ {
      .x <- .x %>% mutate(label = as.character(Total_age))
      
      ggplot(.x, aes(x = factor(strata), y = p_hat, fill = factor(Total_age))) +
        geom_bar(stat = "identity", position = "stack", color = "black", alpha = 0.6) +
        geom_text(aes(label = ifelse(p_hat > 0, label, "")),
                  position = position_stack(vjust = 0.5), size = 3,
                  check_overlap = F)  +
        scale_fill_grey(start = 0.2, end = 0.8) +
        labs(x = "Strata", y = bquote(hat(p))) +
        theme_minimal() +
        theme(axis.text.x = element_text(angle = 45, hjust = 1),
              legend.position = "none")
    })
  
  # Fix lists
  species_list <- names(X_bar_plot_list)
  Esc_data
  Sex_plot_list <- map(Sex_plot_list, ~ if (inherits(.x, "list")) .x[[1]] else .x)
  Age_plot_list <- map(Age_plot_list, ~ if (inherits(.x, "list")) .x[[1]] else .x)
  X_bar_plot_list <- map(X_bar_plot_list, ~ if (inherits(.x, "list")) .x[[1]] else .x)
  
  # Combine plots
  combined_species_plots <- map(species_list, function(sp) {
    p1 <- X_bar_plot_list[[sp]]
    p2 <- Sex_plot_list[[sp]]
    p3 <- Age_plot_list[[sp]]
    
    combined <- wrap_plots(p1, p2, p3, ncol = 3) +
    plot_annotation(tag_levels = "A", tag_suffix = "") &
      theme(plot.tag = element_text(size = 10, face = "bold"), 
            plot.tag.position = c(0.95, 0.98))  # upper right
      #plot_annotation(title = paste("Stratified Age, Sex and Mean Length for", sp,"Salmon"))
    
    return(combined)
  })
  
  names(combined_species_plots) <- species_list
  
  return(combined_species_plots)
}

