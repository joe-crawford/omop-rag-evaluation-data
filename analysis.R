# ============================================================
# Analyse LLM mapping validation results
# ============================================================

# Install packages once if required:
# install.packages(c(
#   "readxl",
#   "dplyr",
#   "tidyr",
#   "purrr",
#   "stringr",
#   "tibble",
#   "binom",
#   "exact2x2",
#   "multcompView"
# ))

library(readxl)
library(dplyr)
library(tidyr)
library(purrr)
library(stringr)
library(tibble)
library(binom)
library(exact2x2)
library(multcompView)
library(ggpattern)
library(grid)

# ------------------------------------------------------------
# Settings
# ------------------------------------------------------------

file_path <- "Results.xlsx"

alpha <- 0.05
p_adjust_method <- "holm"

# Worksheets are expected in this order:
#
# 1. omop-rag labs
# 2. omop-vocab-llm-rag labs
# 3. lettuce labs
# 4. omop-rag medications
# 5. omop-vocab-llm-rag medications
# 6. lettuce medications

sheet_details <- tribble(
  ~sheet_number, ~domain,       ~tool,
  1,             "Labs",        "omop-rag",
  2,             "Labs",        "omop-vocab-llm-rag",
  3,             "Labs",        "lettuce",
  4,             "Medications", "omop-rag",
  5,             "Medications", "omop-vocab-llm-rag",
  6,             "Medications", "lettuce"
)

# Check workbook structure
workbook_sheets <- excel_sheets(file_path)

if (length(workbook_sheets) < nrow(sheet_details)) {
  stop(
    "The workbook contains fewer than six worksheets. Found: ",
    paste(workbook_sheets, collapse = ", ")
  )
}

sheet_details <- sheet_details |>
  mutate(sheet_name = workbook_sheets[sheet_number])

print(sheet_details)


# ------------------------------------------------------------
# Function to read and prepare one worksheet
# ------------------------------------------------------------

read_validation_sheet <- function(sheet_name, domain, tool) {
  
  dat <- read_excel(
    path = file_path,
    sheet = sheet_name,
    .name_repair = "unique"
  )
  
  # Standardise column names
  names(dat) <- names(dat) |>
    str_squish() |>
    str_to_upper()
  
  # Store the column name as a string, not its numeric position.
  validation_column <- names(dat)[
    names(dat) == "MANUAL VALIDATION"
  ]
  
  if (length(validation_column) != 1) {
    stop(
      "Could not uniquely identify MANUAL VALIDATION in sheet: ",
      sheet_name,
      ". Columns found: ",
      paste(names(dat), collapse = ", ")
    )
  }
  
  # Preserve the original worksheet row position as the paired
  # case identifier. This assumes corresponding cases occur in
  # the same order for all three tools within each domain.
  dat |>
    mutate(
      case_id = row_number(),
      manual_validation = as.character(
        .data[[validation_column]]
      ),
      manual_validation = str_squish(manual_validation)
    ) |>
    filter(
      !is.na(manual_validation),
      manual_validation != "",
      !str_detect(
        manual_validation,
        regex(
          paste0(
            "^RESULTS$|",
            "^excluded\\b|",
            "^included\\b|",
            "^correct\\b|",
            "^accuracy$|",
            "^Wilson$|",
            "^Confidence interval"
          ),
          ignore_case = TRUE
        )
      )
    ) |>
    mutate(
      # Exclude any value containing the word "exclude".
      excluded = str_detect(
        manual_validation,
        regex("exclude", ignore_case = TRUE)
      ),
      
      # Only an exact "OK", ignoring case and surrounding
      # whitespace, is mapped to 1. All other included values
      # are mapped to 0.
      correct = if_else(
        str_detect(str_to_upper(manual_validation), "^OK"),
        1L,
        0L
      ),
      
      domain = domain,
      tool = tool,
      sheet = sheet_name
    ) |>
    select(
      domain,
      tool,
      case_id,
      manual_validation,
      excluded,
      correct
    )
}


# ------------------------------------------------------------
# Read all six worksheets
# ------------------------------------------------------------

validation_long <- pmap_dfr(
  sheet_details |>
    select(sheet_name, domain, tool),
  read_validation_sheet
)

# Inspect the classifications
classification_check <- validation_long |>
  count(domain, tool, excluded, correct)

print(classification_check)


# ============================================================
# 1. Accuracy and Wilson 95% confidence intervals
# ============================================================

# Accuracy and confidence limits are stored as numeric
# percentages on a 0 to 100 scale.
accuracy_results <- validation_long |>
  filter(!excluded) |>
  group_by(domain, tool) |>
  summarise(
    included = n(),
    correct = sum(correct),
    .groups = "drop"
  ) |>
  mutate(
    # Calculate from the aggregated numerator and denominator.
    # Do not use mean(correct) here because correct is now the
    # summarised count rather than the original binary column.
    accuracy = 100 * correct / included,
    wilson = map2(
      correct,
      included,
      \(x, n) binom.confint(
        x = x,
        n = n,
        conf.level = 0.95,
        methods = "wilson"
      )
    )
  ) |>
  unnest_wider(wilson, names_sep = "_") |>
  transmute(
    domain,
    tool,
    included,
    correct,
    incorrect = included - correct,
    accuracy,
    ci_lower = 100 * wilson_lower,
    ci_upper = 100 * wilson_upper
  ) |>
  arrange(domain, desc(accuracy))

print(accuracy_results)


# Formatted version with percentage symbols for reporting.
# The numeric percentage columns are retained for analysis.
accuracy_formatted <- accuracy_results |>
  mutate(
    accuracy_percent = sprintf("%.1f%%", accuracy),
    ci_lower_percent = sprintf("%.1f%%", ci_lower),
    ci_upper_percent = sprintf("%.1f%%", ci_upper),
    wilson_95_ci = sprintf(
      "%.1f%% to %.1f%%",
      ci_lower,
      ci_upper
    ),
    accuracy_with_ci = sprintf(
      "%.1f%% (95%% CI %.1f%% to %.1f%%)",
      accuracy,
      ci_lower,
      ci_upper
    )
  )

print(accuracy_formatted)


# ============================================================
# 2. Pairwise exact McNemar tests within each domain
# ============================================================

# McNemar's test uses only paired cases that are non-excluded
# for both tools in the relevant comparison.

run_exact_mcnemar <- function(data, tool_1, tool_2) {
  
  paired <- data |>
    filter(
      tool %in% c(tool_1, tool_2),
      !excluded
    ) |>
    select(case_id, tool, correct) |>
    distinct(case_id, tool, .keep_all = TRUE) |>
    pivot_wider(
      names_from = tool,
      values_from = correct
    ) |>
    filter(
      !is.na(.data[[tool_1]]),
      !is.na(.data[[tool_2]])
    )
  
  # Rows represent tool 1 and columns represent tool 2.
  tab <- table(
    factor(paired[[tool_1]], levels = c(0, 1)),
    factor(paired[[tool_2]], levels = c(0, 1))
  )
  
  dimnames(tab) <- list(
    tool_1 = c("Wrong", "Correct"),
    tool_2 = c("Wrong", "Correct")
  )
  
  # Exact conditional two-sided McNemar test.
  test <- exact2x2::mcnemar.exact(tab)
  
  tibble(
    tool_1 = tool_1,
    tool_2 = tool_2,
    comparison = paste(tool_1, "vs", tool_2),
    paired_n = nrow(paired),
    
    both_wrong = unname(tab["Wrong", "Wrong"]),
    tool_1_wrong_tool_2_correct =
      unname(tab["Wrong", "Correct"]),
    tool_1_correct_tool_2_wrong =
      unname(tab["Correct", "Wrong"]),
    both_correct = unname(tab["Correct", "Correct"]),
    
    discordant_n =
      tool_1_wrong_tool_2_correct +
      tool_1_correct_tool_2_wrong,
    
    p_value = test$p.value
  )
}


run_domain_mcnemar <- function(data) {
  
  tools <- sort(unique(data$tool))
  
  comparisons <- combn(
    tools,
    2,
    simplify = FALSE
  )
  
  map_dfr(
    comparisons,
    \(pair) run_exact_mcnemar(
      data = data,
      tool_1 = pair[1],
      tool_2 = pair[2]
    )
  ) |>
    mutate(
      p_holm = p.adjust(
        p_value,
        method = p_adjust_method
      ),
      significant = p_holm < alpha
    ) |>
    arrange(p_holm)
}


mcnemar_results <- validation_long |>
  group_split(domain) |>
  map_dfr(
    \(domain_data) {
      run_domain_mcnemar(domain_data) |>
        mutate(
          domain = unique(domain_data$domain),
          .before = 1
        )
    }
  )

print(mcnemar_results)


# Formatted McNemar results for reporting.
mcnemar_formatted <- mcnemar_results |>
  mutate(
    p_value_formatted = format.pval(
      p_value,
      digits = 3,
      eps = 0.001
    ),
    p_holm_formatted = format.pval(
      p_holm,
      digits = 3,
      eps = 0.001
    ),
    significance = case_when(
      p_holm < 0.001 ~ "***",
      p_holm < 0.01  ~ "**",
      p_holm < 0.05  ~ "*",
      TRUE           ~ "ns"
    )
  )

print(mcnemar_formatted)


# ============================================================
# 3. Compact letter display within each domain
# ============================================================

make_cld <- function(mcnemar_data, accuracy_data, alpha = 0.05) {
  
  # multcompLetters uses hyphens to separate comparison names.
  # Replace hyphens within tool names temporarily to avoid
  # ambiguous parsing.
  tool_lookup <- accuracy_data |>
    distinct(tool) |>
    mutate(
      safe_tool = str_replace_all(tool, "-", "_")
    )
  
  cld_p_values <- mcnemar_data |>
    left_join(
      tool_lookup,
      by = c("tool_1" = "tool")
    ) |>
    rename(safe_tool_1 = safe_tool) |>
    left_join(
      tool_lookup,
      by = c("tool_2" = "tool")
    ) |>
    rename(safe_tool_2 = safe_tool) |>
    mutate(
      cld_comparison = paste(
        safe_tool_1,
        safe_tool_2,
        sep = "-"
      )
    ) |>
    select(cld_comparison, p_holm) |>
    deframe()
  
  # Generate the original statistical CLD.
  raw_letters <- multcompView::multcompLetters(
    cld_p_values,
    threshold = alpha
  )$Letters
  
  # Join the CLD to accuracy results and order tools from
  # highest to lowest accuracy.
  cld_table <- tibble(
    safe_tool = names(raw_letters),
    raw_cld = unname(raw_letters)
  ) |>
    left_join(
      tool_lookup,
      by = "safe_tool"
    ) |>
    left_join(
      accuracy_data,
      by = "tool"
    ) |>
    arrange(desc(accuracy), tool)
  
  # Identify the original letters in the order in which they
  # first appear after sorting by descending accuracy.
  letter_order <- cld_table$raw_cld |>
    str_extract_all("[A-Za-z]") |>
    unlist() |>
    unique()
  
  # Assign a to the group containing the highest-accuracy tool,
  # followed by b, c, and so on.
  replacement_letters <- c(letters, LETTERS)[
    seq_along(letter_order)
  ]
  
  letter_map <- setNames(
    replacement_letters,
    letter_order
  )
  
  # Relabel while preserving all shared-letter relationships.
  cld_table |>
    mutate(
      cld = map_chr(
        raw_cld,
        \(x) {
          old_letters <- str_extract_all(
            x,
            "[A-Za-z]"
          )[[1]]
          
          paste0(
            unname(letter_map[old_letters]),
            collapse = ""
          )
        }
      )
    ) |>
    select(
      tool,
      cld,
      included,
      correct,
      incorrect,
      accuracy,
      ci_lower,
      ci_upper
    ) |>
    arrange(desc(accuracy), tool)
}


cld_results <- map_dfr(
  unique(validation_long$domain),
  \(current_domain) {
    
    make_cld(
      mcnemar_data = mcnemar_results |>
        filter(domain == current_domain),
      accuracy_data = accuracy_results |>
        filter(domain == current_domain),
      alpha = alpha
    ) |>
      mutate(
        domain = current_domain,
        .before = 1
      )
  }
)

print(cld_results)


# Final publication-ready summary table.
# Preserve the tool order defined in sheet_details.
tool_order <- sheet_details |>
  distinct(domain, tool, sheet_number)

final_summary <- cld_results |>
  left_join(
    tool_order,
    by = c("domain", "tool")
  ) |>
  mutate(
    accuracy_percent = sprintf("%.1f%%", accuracy),
    ci_lower_percent = sprintf("%.1f%%", ci_lower),
    ci_upper_percent = sprintf("%.1f%%", ci_upper),
    result = sprintf(
      "%.1f%% (95%% CI %.1f%% to %.1f%%)",
      accuracy,
      ci_lower,
      ci_upper
    )
  ) |>
  arrange(sheet_number) |>
  select(
    domain,
    tool,
    included,
    correct,
    incorrect,
    accuracy,
    ci_lower,
    ci_upper,
    accuracy_percent,
    ci_lower_percent,
    ci_upper_percent,
    cld,
    result
  )

print(final_summary)


# ============================================================
# 4. Optional checks
# ============================================================

# Number excluded for each tool.
exclusion_summary <- validation_long |>
  group_by(domain, tool) |>
  summarise(
    total_cases = n(),
    excluded = sum(excluded),
    included = sum(!excluded),
    .groups = "drop"
  )

print(exclusion_summary)


# Check whether the same number of source rows was found for all
# tools within each domain.
row_count_check <- validation_long |>
  count(domain, tool, name = "rows_found")

print(row_count_check)


# Display pairwise discordant counts.
discordant_count_summary <- mcnemar_results |>
  select(
    domain,
    comparison,
    paired_n,
    tool_1_wrong_tool_2_correct,
    tool_1_correct_tool_2_wrong,
    discordant_n,
    p_value,
    p_holm,
    significant
  )

print(discordant_count_summary)


# ============================================================
# 5. CSV exports
# ============================================================

# Includes numeric percentages and formatted percentage columns.
write.csv(
  accuracy_formatted,
  "accuracy_wilson_results.csv",
  row.names = FALSE
)

write.csv(
  mcnemar_formatted,
  "pairwise_exact_mcnemar_results.csv",
  row.names = FALSE
)

write.csv(
  final_summary,
  "accuracy_wilson_cld_summary.csv",
  row.names = FALSE
)

write.csv(
  exclusion_summary,
  "exclusion_summary.csv",
  row.names = FALSE
)

write.csv(
  discordant_count_summary,
  "mcnemar_discordant_counts.csv",
  row.names = FALSE
)

# Display the main result tables at the end of an interactive run.
accuracy_formatted
mcnemar_formatted
final_summary

# ============================================================
# Graph-ready results for Excel
# ============================================================

# Numeric columns are percentages on a 0 to 100 scale.
# ci_minus and ci_plus can be used directly as Excel custom
# negative and positive error-bar values.

graph_results <- cld_results |>
  left_join(
    tool_order,
    by = c("domain", "tool")
  ) |>
  group_by(domain) |>
  arrange(sheet_number, .by_group = TRUE) |>
  mutate(
    tool_order = row_number()
  ) |>
  ungroup() |>
  mutate(
    accuracy = round(accuracy, 1),
    ci_lower = round(ci_lower, 1),
    ci_upper = round(ci_upper, 1),
    
    # Distances from the point estimate for Excel custom
    # negative and positive error bars.
    ci_minus = round(accuracy - ci_lower, 1),
    ci_plus = round(ci_upper - accuracy, 1),
    
    accuracy_label = sprintf("%.1f%%", accuracy),
    ci_label = sprintf(
      "%.1f%% to %.1f%%",
      ci_lower,
      ci_upper
    ),
    
    # Optional Excel data label combining accuracy and CLD.
    graph_label = sprintf(
      "%.1f%% %s",
      accuracy,
      cld
    )
  ) |>
  arrange(sheet_number) |>
  select(
    domain,
    tool_order,
    tool,
    accuracy,
    ci_lower,
    ci_upper,
    ci_minus,
    ci_plus,
    cld,
    accuracy_label,
    ci_label,
    graph_label
  )

print(graph_results)

write.csv(
  graph_results,
  "graph_results_all_domains.csv",
  row.names = FALSE
)

# ============================================================
# Grouped accuracy plot with Wilson CIs and CLDs
# ============================================================

# Prepare plotting data
plot_results <- final_summary |>
  mutate(
    domain = factor(
      domain,
      levels = c("Medications", "Labs"),
      labels = c("Medications", "Laboratory tests")
    ),
    tool = factor(
      tool,
      levels = c(
        "omop-rag",
        "omop-vocab-llm-rag",
        "lettuce"
      )
    ),
    
    # Position CLD letters slightly above the upper CI
    cld_position = ci_upper + 2
  )

# Use the same dodge width for bars, error bars and CLD labels
dodge_width <- 0.8

# Tool colours
tool_colours <- c(
  "omop-rag" = "#4472C4",
  "omop-vocab-llm-rag" = "#ED7D31",
  "lettuce" = "#70AD47"
)

# Tool labels
tool_labels <- c(
  "omop-rag" = "omop-rag  ",
  "omop-vocab-llm-rag" = "omop-vocab-llm-rag  ",
  "lettuce" = "Lettuce (first result)"
)

accuracy_plot <- ggplot(
  plot_results,
  aes(
    x = domain,
    y = accuracy,
    fill = tool
  )
) +
  
  # Gradient bars
  ggpattern::geom_col_pattern(
    aes(pattern_fill = tool),
    position = position_dodge(width = dodge_width),
    width = 0.7,
    colour = "black",
    linewidth = 0.5,
    pattern = "gradient",
    pattern_fill2 = "white",
    pattern_orientation = "vertical",
    pattern_density = 1,
    pattern_colour = NA,
    show.legend = c(
      fill = TRUE,
      pattern_fill = FALSE
    )
  ) +
  
  # Wilson 95% confidence intervals
  geom_errorbar(
    aes(
      ymin = ci_lower,
      ymax = ci_upper
    ),
    position = position_dodge(width = dodge_width),
    width = 0.18,
    linewidth = 0.6,
    colour = "black"
  ) +
  
  # Compact letter display
  geom_text(
    aes(
      y = cld_position,
      label = cld
    ),
    position = position_dodge(width = dodge_width),
    vjust = 0,
    fontface = "italic",
    family = "Helvetica Neue",
    size = 14,
    size.unit = "pt"
  ) +
  
  # Bar and legend colours
  scale_fill_manual(
    values = tool_colours,
    labels = tool_labels,
    drop = FALSE
  ) +
  
  # Gradient colours
  scale_pattern_fill_manual(
    values = tool_colours,
    guide = "none"
  ) +
  
  # Simple coloured squares in the legend
  guides(
    fill = guide_legend(
      title = "",
      nrow = 1,
      byrow = TRUE,
      override.aes = list(
        pattern = "none",
        colour = "black",
        linewidth = 0.8
      )
    )
  ) +
  
  # Percentage axis
  scale_y_continuous(
    name = "Accuracy (%)",
    limits = c(
      0,
      max(plot_results$cld_position) + 5
    ),
    breaks = seq(0, 100, by = 10),
    expand = expansion(mult = c(0, 0))
  ) +
  
  scale_x_discrete(
    name = NULL
  ) +
  
  labs(
    fill = "Tool"
  ) +
  
  theme_classic(
    base_family = "Helvetica Neue",
    base_size = 14
  ) +
  
  theme(
    # All text
    text = element_text(
      family = "Helvetica Neue",
      size = 14
    ),
    
    # Legend
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.box = "horizontal",
    legend.key.size = grid::unit(14, "pt"),
    legend.spacing.x = grid::unit(8, "pt"),
    legend.text = element_text(size = 14),
    legend.title = element_text(size = 14),
    
    # Axes
    axis.text = element_text(size = 14),
    axis.title = element_text(size = 14),
    
    # Remove x-axis ticks and add space above labels
    axis.ticks.x = element_blank(),
    axis.ticks.length.x = grid::unit(0, "pt"),
    axis.text.x = element_text(
      size = 14,
      margin = margin(t = 10)
    ),
    
    # Longer y-axis tick marks
    axis.ticks.y = element_line(
      colour = "black",
      linewidth = 0.5
    ),
    axis.ticks.length.y = grid::unit(8, "pt")
  )

print(accuracy_plot)

ggsave(
  filename = "llm_accuracy_by_domain.svg",
  plot = accuracy_plot,
  device = svglite::svglite,
  width = 9,
  height = 6,
  units = "in"
)