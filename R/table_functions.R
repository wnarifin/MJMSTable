# descriptive table ----

#' Descriptive statistic
#'
#' @description A descriptive table describing demographic or simple variable
#' @param data Data frame
#' @param group_var Grouping variable (optional)
#' @param included_var Variable to be included from the data frame
#' @param non_normal_vars Variables to be presented as continuous but reported as median and IQR
#' @param continuous_vars Additional variables to summarise as continuous, e.g. 0/1
#'   variables to report as mean (SD). Numeric variables in `included_var` (except
#'   0/1 variables) and `non_normal_vars` are always summarised as continuous
#' @param table_caption Caption for the table in string
#' @param abbreviation Full name of abbreviated variables
#' @details Numeric variables are summarised as continuous regardless of the number
#'   of unique values; store numeric-coded categories (e.g. stage 1-4) as factors.
#'   0/1 variables are summarised as dichotomous, n (%), unless listed in
#'   `continuous_vars`, in which case they are reported as mean (SD) with two
#'   decimal places.
#' @return A descriptive table
#' @importFrom rlang .data .env
#' @examples
#' descriptive_tbl(
#'   data = mjms_data,
#'   group_var = "Treatment_Group",
#'   included_var = c("Age", "BMI", "Sex", "Smoker"),
#'   non_normal_vars = c("Age"),
#'   table_caption = "Baseline Patient Characteristics",
#'   abbreviation = "BMI = Body Mass Index, SBP = Systolic Blood Pressure"
#' )
#' @export
descriptive_tbl <- function(data, group_var = NULL, included_var, non_normal_vars = NULL,
                            continuous_vars = NULL,
                            table_caption = "Patient Demographics",
                            abbreviation = NULL){

  if (!is.null(group_var) && !group_var %in% names(data)) {
    stop("The grouping variable was not found in the dataset.", call. = FALSE)
  }

  gtsummary::with_gtsummary_theme(
    gtsummary::theme_gtsummary_journal("jama"),
    {

      # 1. Base lists: all_continuous() MUST come first
      stat_list <- list(
        gtsummary::all_continuous() ~ "{mean} ({sd})",
        gtsummary::all_categorical() ~ "{n} ({p})"
      )

      digits_list <- list(
        gtsummary::all_continuous() ~ c(1, 1),
        gtsummary::all_categorical() ~ c(0, 1)
      )

      # 2. Append non-normal overrides so they evaluate LAST and override all_continuous
      if (!is.null(non_normal_vars)) {
        stat_list <- c(
          stat_list,
          list(dplyr::all_of(non_normal_vars) ~ "{median} ({IQR})")
        )
        # Note: {median} and {IQR} are two numbers, so the base c(1,1) from
        # all_continuous() works perfectly and does not need to be overridden.
      }

      # 3. Define the columns to select
      cols_to_select <- included_var
      if (!is.null(group_var)) {
        cols_to_select <- c(group_var, cols_to_select)
      }

      # 3b. Force continuous type. By default, gtsummary summarises numeric
      # variables with < 10 unique values as categorical; an explicit type
      # overrides this. Continuous variables = numeric variables (except 0/1)
      # + continuous_vars (additive, e.g. 0/1 variables) + non_normal_vars.
      is_cont <- vapply(
        data[included_var],
        function(x) is.numeric(x) && !all(stats::na.omit(x) %in% c(0, 1)),
        logical(1)
      )
      continuous_vars <- unique(c(included_var[is_cont], continuous_vars, non_normal_vars))

      not_numeric <- continuous_vars[!vapply(data[continuous_vars], is.numeric, logical(1))]
      if (length(not_numeric) > 0) {
        stop("These variables must be numeric to be summarised as continuous: ",
             paste(not_numeric, collapse = ", "),
             ". Convert them first, e.g. with as.numeric().", call. = FALSE)
      }

      type_list <- if (length(continuous_vars) > 0) {
        list(dplyr::all_of(continuous_vars) ~ "continuous")
      } else {
        NULL
      }

      # 0/1 variables summarised as continuous: mean = p, so use two decimals
      binary_cont <- continuous_vars[vapply(
        data[continuous_vars],
        function(x) all(stats::na.omit(x) %in% c(0, 1)),
        logical(1)
      )]
      if (length(binary_cont) > 0) {
        digits_list <- c(digits_list, list(dplyr::all_of(binary_cont) ~ c(2, 2)))
      }

      tbl_desc <- data |>
        dplyr::select(dplyr::all_of(cols_to_select))|>
        gtsummary::tbl_summary(
          by = if (!is.null(group_var)) dplyr::all_of(group_var) else NULL,
          type = type_list,
          missing_text = "Missing",
          statistic = stat_list,
          digits = digits_list
        )

      # 4. Conditionally add overall and format headers (MJMS Table 1):
      # "Group (n = x)" with "n (%)" under every column, including Total.
      # The total n is given in the caption only. "n (%)" is dropped when
      # there are no categorical variables.
      has_categorical <- any(tbl_desc$table_body$var_type %in% c("categorical", "dichotomous"))
      np_line <- if (has_categorical) "  \n_n_ (%)" else ""

      if (!is.null(group_var)) {
        tbl_desc <- tbl_desc |>
          gtsummary::add_overall(last = TRUE) |>
          gtsummary::modify_header(
            label = "**Variables**",
            stat_0 = paste0("**Total**", np_line),
            gtsummary::all_stat_cols(stat_0 = FALSE) ~ paste0("**{level}** (_n_ = {n})", np_line)
          )
      } else {
        tbl_desc <- tbl_desc |>
          gtsummary::modify_header(
            label = "**Variables**",
            stat_0 = paste0("**Total**", np_line)
          )
      }

      # 5. Process caption and clear old footnotes
      final_desc <- tbl_desc |>
        gtsummary::modify_caption(mjms_caption(table_caption, n = "{N}")) |>
        gtsummary::remove_footnote_header()

      # 6. Apply Footnotes
      if (is.null(non_normal_vars)) {
        final_desc <- final_desc |>
          gtsummary::modify_footnote_body(
            footnote = "Mean (SD)",
            columns = "label",
            rows = .data$var_type == "continuous" & .data$row_type == "label"
          )
      } else {
        final_desc <- final_desc |>
          gtsummary::modify_footnote_body(
            footnote = "Mean (SD)",
            columns = "label",
            rows = .data$var_type == "continuous" & !(.data$variable %in% .env$non_normal_vars) & .data$row_type == "label"
          ) |>
          gtsummary::modify_footnote_body(
            footnote = "Median (IQR)",
            columns = "label",
            rows = .data$var_type == "continuous" & (.data$variable %in% .env$non_normal_vars) & .data$row_type == "label"
          )
      }

      # 7. Drop gtsummary's redundant "<label>, Mean (SD)" style suffix,
      # since footnotes above already state the statistic shown.
      final_desc <- final_desc |>
        gtsummary::modify_post_fmt_fun(
          fmt_fun = ~ strip_stat_suffix(.),
          columns = "label"
        )

      # 8. GT conversions and source notes
      final_desc <- final_desc |>
        gtsummary::as_gt() |>
        gt::opt_footnote_marks(marks = "letters") |>
        add_abbreviation_note(abbreviation)

      return(final_desc)
    }
  )
}


# independent t-test ----

#' Independent t-test
#'
#' @description An Independent t-test output table
#' @param data Data frame
#' @param outcome_var Continuous output variable
#' @param group_var Grouping variable consisting of two levels
#' @param equal_var TRUE(t-test) FALSE(Welch t-test)
#' @param table_caption Caption for the table in string
#' @param abbreviation Full name of abbreviated variables
#' @return An independent t-test output table
#' @importFrom stats t.test as.formula
#' @importFrom rlang .data
#' @examples
#' ttest_tbl(
#'   data = mjms_data,
#'   outcome_var = "BMI",
#'   group_var = "Sex",
#'   equal_var = TRUE,
#'   table_caption = "Comparison of BMI by Biological Sex",
#'   abbreviation = "BMI = body mass index"
#' )
#'
#' @export
ttest_tbl <- function(data, outcome_var, group_var, equal_var = TRUE,
                      table_caption = "Comparison between groups",
                      abbreviation = NULL){

  if (!all(c(outcome_var, group_var) %in% names(data))) {
    stop("Outcome or grouping variable missing from data.", call. = FALSE)
  }

  grp <- droplevels(as.factor(data[[group_var]]))
  lvls <- levels(grp)
  if (length(lvls) != 2) {
    stop("The grouping variable must have exactly two levels.", call. = FALSE)
  }
  y <- data[[outcome_var]]

  # The second factor level is shown first, so the mean difference and t are
  # (first-shown column) - (second-shown column), i.e. level 2 - level 1.
  ttest_out <- stats::t.test(
    y[grp == lvls[2]], y[grp == lvls[1]],
    var.equal = equal_var
  )

  tstat <- unname(ttest_out$statistic)
  tdf <- unname(ttest_out$parameter)
  tstat_format <- if (equal_var) "%.2f (%.0f)" else "%.2f (%.2f)"
  mean_diff <- unname(ttest_out$estimate[1] - ttest_out$estimate[2])
  diff_text <- sprintf("%.2f (%.2f, %.2f)", mean_diff,
                       ttest_out$conf.int[1], ttest_out$conf.int[2])
  p_text <- mjms_pvalue(ttest_out$p.value)

  gtsummary::with_gtsummary_theme(
    gtsummary::theme_gtsummary_journal("jama"),
    {
      ttest_tbl <- data |>
        dplyr::select(dplyr::all_of(c(outcome_var, group_var)))|>
        gtsummary::tbl_summary(
          by = dplyr::all_of(group_var),
          type = list(gtsummary::all_continuous() ~ "continuous"),
          statistic = list(gtsummary::all_continuous() ~ "{mean} ({sd})"),
          digits = list(gtsummary::all_continuous() ~ c(2,2))
        )|>
        gtsummary::modify_spanning_header(c("stat_1","stat_2") ~ "**Mean (SD)**") |>
        gtsummary::modify_post_fmt_fun(
          fmt_fun = ~ strip_stat_suffix(.),
          columns = "label"
        )|>
        gtsummary::modify_table_body(
          ~ .x |>
            dplyr::mutate(
              is_label = .data$row_type == "label",
              estimate = ifelse(.data$is_label, diff_text, NA_character_),
              tstatistic = ifelse(.data$is_label, sprintf(tstat_format, tstat, tdf), NA_character_),
              p.value = ifelse(.data$is_label, p_text, NA_character_)
            )|>
            dplyr::select(-"is_label") |>
            dplyr::relocate("stat_2", .before = "stat_1")
        )|>
        gtsummary::modify_header(
          label = "**Variable**",
          stat_1 = "**{level}** \n\n_n_ = {n}",
          stat_2 = "**{level}** \n\n_n_ = {n}",
          estimate = "**Mean   \ndifference   \n(****95%  CI****)**",
          tstatistic = "**_t_-statistic  \n(df)**",
          p.value = "_P_**-value**"
        )|>
        gtsummary::modify_caption(mjms_caption(table_caption))

      footnote_text <- ifelse(equal_var, "Independent _t_-test.", "Welch's _t_-test.")

      final_ttest <- ttest_tbl |>
        gtsummary::remove_footnote_header()|>
        gtsummary::modify_footnote_header(
          footnote = footnote_text,
          columns = "p.value"
        )

      final_ttest <- final_ttest|>
        gtsummary::as_gt()|>
        gt::opt_footnote_marks(marks = "letters") |>
        add_abbreviation_note(abbreviation)

      return(final_ttest)
    }
  )
}

# paired t-test ----

#' Paired t-test
#'
#' @description A Paired t-test output table
#' @param data Data frame
#' @param id_var ID variable or unique identifier
#' @param pre_var Pre variable continuous
#' @param post_var Post variable continuous
#' @param variable_label New label for outcome variable
#' @param table_caption Caption for the table in string
#' @param abbreviation Full name of abbreviated variables
#' @return A Paired t-test output table
#' @importFrom rlang .data as_label enquo
#' @importFrom stats t.test
#' @examples
#' paired_ttest_tbl(
#'   data = mjms_data,
#'   id_var = "PatientID",
#'   pre_var = "SBP_Left_Arm",
#'   post_var = "SBP_Right_Arm",
#'   variable_label = "Systolic Blood Pressure (mmHg)",
#'   table_caption = "Comparison of SBP between Left and Right Arms"
#' )
#'
#' @export
paired_ttest_tbl <- function(data, id_var, pre_var, post_var, variable_label = NULL,
                             table_caption = "Comparison between paired group",
                             abbreviation = NULL) {

  if (!all(c(id_var, pre_var, post_var) %in% names(data))) {
    stop("ID, Pre, or Post variables missing from dataset.", call. = FALSE)
  }

  col1_name <- pre_var
  col2_name <- post_var

  if(is.null(variable_label)){
    variable_label <- col1_name
  }

  vec1 <- data[[pre_var]]
  vec2 <- data[[post_var]]

  # Pre is shown first; the mean difference and t are post - pre
  ttest_result <- stats::t.test(vec2, vec1, paired = TRUE)
  pstat <- unname(ttest_result$statistic)
  pDf <- unname(ttest_result$parameter)
  diff_text <- sprintf("%.2f (%.2f, %.2f)", unname(ttest_result$estimate),
                       ttest_result$conf.int[1], ttest_result$conf.int[2])
  p_text <- mjms_pvalue(ttest_result$p.value)

  temp_long <- data|>
    dplyr::select(id = dplyr::all_of(id_var), pre = dplyr::all_of(pre_var), post = dplyr::all_of(post_var))|>
    tidyr::pivot_longer(cols = c("pre", "post"),
                        names_to = "Group_Temp",
                        values_to = "Value_Temp")|>
    dplyr::mutate(Group_Temp = factor(.data$Group_Temp, levels = c("pre", "post")))

  gtsummary::with_gtsummary_theme(
    gtsummary::theme_gtsummary_journal("jama"),
    {
      paired_tbl <- temp_long |>
        gtsummary::tbl_summary(
          by = "Group_Temp",
          include = "Value_Temp",
          label = list("Value_Temp" ~ variable_label),
          statistic = "Value_Temp" ~ "{mean} ({sd})",
          digits = "Value_Temp" ~ c(2,2)
        )|>
        gtsummary::modify_post_fmt_fun(
          fmt_fun = ~ strip_stat_suffix(.),
          columns = "label"
        )|>
        gtsummary::modify_spanning_header(
          c("stat_1","stat_2") ~ "**Mean (SD)**    \n_n_ = {n}"
        )|>
        gtsummary::modify_header(
          label = "**Variable**",
          # Group_Temp levels are c("pre", "post"): stat_1 = pre, stat_2 = post
          stat_1 = paste0("**", col1_name, "**"),
          stat_2 = paste0("**", col2_name, "**")
        )|>
        gtsummary::modify_caption(mjms_caption(table_caption))

      paired_tbl <- paired_tbl |>
        gtsummary::modify_table_body(
          ~ .x |>
            dplyr::mutate(
              is_label = .data$row_type == "label",
              estimate = ifelse(.data$is_label, diff_text, NA_character_),
              pairedstat = ifelse(.data$is_label, sprintf("%.2f (%.0f)", pstat, pDf), NA_character_),
              p.value = ifelse(.data$is_label, p_text, NA_character_)
            )|>
            dplyr::select(-"is_label")
        )|>
        gtsummary::modify_header(
          estimate = "**Mean  \ndifference  \n(****95% CI****)**",
          pairedstat = "**_t_-statistic  \n(df)**",
          p.value = "_P_**-value**"
        )

      paired_final <- paired_tbl |>
        gtsummary::remove_footnote_header()

      paired_final <- paired_final |>
        gtsummary::modify_footnote_header(
          footnote = "Paired _t_-test.",
          columns = "p.value"
        )|>
        gtsummary::as_gt()|>
        gt::opt_footnote_marks(marks = "letters") |>
        add_abbreviation_note(abbreviation)

      return(paired_final)
    }
  )
}

# one-way ANOVA----

#' One-way ANOVA analysis
#'
#' @description A One-Way ANOVA output table with post-hoc adjustment
#' @param data Data frame
#' @param outcome_var Continuous outcome variable
#' @param group_var Grouping variable with more than 2 groups
#' @param var_equal TRUE(ANOVA) FALSE(Welch ANOVA)
#' @param outcome_label New label for outcome variable
#' @param group_label Header for the column listing the groups
#' @param table_caption Caption for the table in string
#' @param posthoc_method P-value adjustment method for the post-hoc pairwise
#'   comparisons, passed to \code{p.adjust.method} of \code{\link[stats]{pairwise.t.test}}.
#'   One of \code{\link[stats]{p.adjust.methods}}: "bonferroni" (default),
#'   "holm", "hochberg", "hommel", "BH", "BY", "fdr" or "none". See
#'   \code{\link[stats]{p.adjust}} for details.
#' @param posthoc_table TRUE to also return a table of the detailed post-hoc
#'   results, i.e. the mean difference with its 95\% confidence interval (CI)
#'   and the adjusted P-value for every pair of groups. FALSE (default) returns
#'   the ANOVA table only.
#' @param posthoc_caption Caption for the post-hoc table in string, used when
#'   \code{posthoc_table = TRUE}
#' @param abbreviation Full name of abbreviated variables
#' @details In the post-hoc table, the mean difference is the first group minus
#'   the second group of each comparison. The pairwise comparisons use the
#'   pooled SD of all groups when \code{var_equal = TRUE}, or separate variances
#'   (Welch's t-tests) when \code{var_equal = FALSE}, as in
#'   \code{\link[stats]{pairwise.t.test}}. The P-values are adjusted by \code{posthoc_method}.
#'   The 95\% CIs are adjusted by Bonferroni correction for any adjusted
#'   method, because step-wise methods such as Holm's have no corresponding
#'   CIs; they are not adjusted when \code{posthoc_method = "none"}.
#' @return A One-Way ANOVA output table. When \code{posthoc_table = TRUE}, a list
#'   containing the ANOVA table (\code{$table}) and the post-hoc table (\code{$posthoc}).
#' @importFrom stats oneway.test as.formula pairwise.t.test sd p.adjust qt pt t.test
#' @importFrom rlang := .data
#' @examples
#' anova_tbl(
#'   data = mjms_data,
#'   outcome_var = "Cholesterol",
#'   group_var = "Treatment_Group",
#'   outcome_label = "Serum Cholesterol"
#' )
#'
#' # With the detailed post-hoc table
#' anova_out <- anova_tbl(
#'   data = mjms_data,
#'   outcome_var = "Cholesterol",
#'   group_var = "Treatment_Group",
#'   outcome_label = "Cholesterol (mg/dL)",
#'   group_label = "Treatment group",
#'   table_caption = "Comparison of mean cholesterol level between the treatment groups",
#'   posthoc_table = TRUE,
#'   posthoc_caption = "Pairwise comparisons of mean cholesterol level between the treatment groups"
#' )
#' anova_out$table
#' anova_out$posthoc
#'
#' @export
anova_tbl <- function(
    data, outcome_var, group_var, var_equal = TRUE, outcome_label = NULL,
    group_label = "Groups",
    table_caption = "Comparison of means between groups",
    posthoc_method = "bonferroni", posthoc_table = FALSE,
    posthoc_caption = "Post-hoc pairwise comparisons between groups",
    abbreviation = NULL){

  posthoc_method <- match.arg(posthoc_method, stats::p.adjust.methods)

  out_name <- outcome_var
  grp_name <- group_var

  if (is.null(outcome_label)) {
    outcome_label <- out_name
  }

  data <- data|>
    dplyr::mutate(!!grp_name := as.factor(.data[[grp_name]]))

  gtsummary::with_gtsummary_theme(
    gtsummary::theme_gtsummary_journal("jama"),
    {
      tbl_left <- data |>
        gtsummary::tbl_continuous(
          variable = dplyr::all_of(out_name),
          include = dplyr::all_of(grp_name),
          statistic = ~ "{mean} ({sd})",
          digits = ~ c(2,2)
        )

      tbl_right <- data |>
        gtsummary::tbl_summary(include = dplyr::all_of(grp_name), statistic = ~ "{n}")|>
        gtsummary::modify_header(stat_0 = "**_n_**",label = "")

      # F, df and P all come from the same test, so var_equal is honoured
      # (var_equal = FALSE gives Welch's ANOVA with non-integer df2)
      ow_fit <- stats::oneway.test(
        stats::as.formula(paste(bt(out_name), "~", bt(grp_name))),
        data = data, var.equal = var_equal
      )
      f_val <- unname(ow_fit$statistic)
      df1 <- unname(ow_fit$parameter[1])
      df2 <- unname(ow_fit$parameter[2])
      p_val <- ow_fit$p.value
      df2_fmt <- if (var_equal) "%.0f" else "%.2f"

      ph_test <- stats::pairwise.t.test(data[[out_name]], data[[grp_name]],
                                        p.adjust.method = posthoc_method,
                                        pool.sd = var_equal)
      ph_tidy <- broom::tidy(ph_test)|>
        dplyr::filter(.data$p.value < 0.05)

      method_text <- switch(
        posthoc_method,
        bonferroni = "Bonferroni correction",
        holm = "Holm correction",
        hochberg = "Hochberg correction",
        hommel = "Hommel correction",
        BH = , fdr = "Benjamini-Hochberg correction",
        BY = "Benjamini-Yekutieli correction",
        none = "no correction",
        paste(posthoc_method, "correction")
      )

      ph_text <- if (nrow(ph_tidy) > 0) {
        grp_levels <- levels(data[[grp_name]])
        pairs <- vapply(seq_len(nrow(ph_tidy)), function(i) {
          g <- c(ph_tidy$group1[i], ph_tidy$group2[i])
          g <- g[order(match(g, grp_levels))]
          p_i <- mjms_pvalue(ph_tidy$p.value[i])
          p_i <- if (startsWith(p_i, "<")) paste("_P_", p_i) else paste("_P_ =", p_i)
          paste0(g[1], " and ", g[2], " (", p_i, ")")
        }, character(1))
        paste0("Post-hoc analysis with ", method_text,
               " shows significant difference between ",
               paste(pairs, collapse = ", and between "), ".")
      } else {
        paste0("Post-hoc analysis with ", method_text,
               " shows no significant difference between groups.")
      }

      final_merge <- gtsummary::tbl_merge(
        tbls = list(tbl_left, tbl_right),
        tab_spanner = FALSE
      )|>
        gtsummary::modify_table_body(
          ~ .x|>
            # list the groups directly under the group header (no variable
            # label row); F and P go on the first group row
            dplyr::filter(.data$row_type != "label") |>
            dplyr::mutate(
              row_type = "label",
              Fstatistic = sprintf(paste0("%.2f  \n(%.0f, ", df2_fmt, ")"), f_val, df1, df2),
              Fstatistic = ifelse(dplyr::row_number() == 1, .data$Fstatistic, ""),
              p.value_1 = ifelse(dplyr::row_number() == 1, mjms_pvalue(p_val), "")
            )|>
            dplyr::relocate("stat_0_2", .before = "stat_0_1") |>
            dplyr::relocate("Fstatistic", .before = "p.value_1")
        )|>
        gtsummary::modify_header(
          label = paste0("**", group_label, "**"),
          stat_0_1 = paste0("**", outcome_label, "**    \n**Mean (SD)**"),
          Fstatistic = "_F_**-statistic** \n(df1,df2)",
          p.value_1 = "_P_**-value**"
        )|>
        gtsummary::remove_footnote_header()|>
        gtsummary::modify_post_fmt_fun(
          fmt_fun = ~ strip_stat_suffix(.),
          columns = "label"
        )|>
        gtsummary::modify_caption(mjms_caption(table_caption))|>
        gtsummary::modify_footnote_header(
          footnote = if (var_equal) "One-way ANOVA." else "Welch's ANOVA.",
          columns = c("Fstatistic", "p.value_1")
        )

      final_merge <- final_merge|>
        gtsummary::as_gt()|>
        gt::tab_footnote(footnote = gt::md(ph_text),
                         locations = gt::cells_body(columns = "p.value_1", rows = 1)
        )|>
        gt::opt_footnote_marks(marks = "letters") |>
        add_abbreviation_note(abbreviation)

      if (!posthoc_table) {
        return(final_merge)
      }

      posthoc_gt <- posthoc_detail_tbl(
        y = data[[out_name]], g = data[[grp_name]],
        var_equal = var_equal, posthoc_method = posthoc_method,
        method_text = method_text, table_caption = posthoc_caption,
        abbreviation = abbreviation
      )

      return(list(table = final_merge, posthoc = posthoc_gt))
    }
  )
}

#' Detailed post-hoc table for anova_tbl()
#'
#' @description Mean difference (95% CI) and adjusted P-value for every pair
#'   of groups, consistent with stats::pairwise.t.test().
#' @param y Numeric outcome
#' @param g Factor of groups
#' @param var_equal TRUE for pooled SD, FALSE for Welch's t-tests
#' @param posthoc_method P-value adjustment method, see stats::p.adjust()
#' @param method_text Name of the adjustment method for the footnote
#' @param table_caption Caption for the table
#' @param abbreviation Full name of abbreviated variables
#' @return A gt table
#' @noRd
posthoc_detail_tbl <- function(y, g, var_equal, posthoc_method, method_text,
                               table_caption, abbreviation = NULL) {
  ok <- !is.na(y) & !is.na(g)
  y <- y[ok]
  g <- droplevels(as.factor(g[ok]))
  lv <- levels(g)
  n_i <- tapply(y, g, length)
  m_i <- tapply(y, g, mean)
  # all pairs (i < j), ordered as in stats::pairwise.t.test()
  pairs <- do.call(cbind, lapply(seq_len(length(lv) - 1), function(i)
    rbind(i, (i + 1):length(lv))))
  pairs <- pairs[, order(pairs[1, ], pairs[2, ]), drop = FALSE]
  n_comp <- ncol(pairs)
  # CI level: Bonferroni-adjusted unless no adjustment is requested
  alpha_ci <- if (posthoc_method == "none") 0.05 else 0.05 / n_comp

  if (var_equal) {
    df_e <- length(y) - length(lv)
    sp <- sqrt(sum(tapply(y, g, function(x) sum((x - mean(x))^2))) / df_e)
  }

  res <- lapply(seq_len(n_comp), function(k) {
    i <- pairs[1, k]   # earlier level
    j <- pairs[2, k]   # later level, shown first: later - earlier
    diff <- unname(m_i[j] - m_i[i])
    if (var_equal) {
      se <- sp * sqrt(1 / n_i[i] + 1 / n_i[j])
      p_raw <- 2 * stats::pt(-abs(diff / se), df_e)
      half <- stats::qt(1 - alpha_ci / 2, df_e) * se
      ci <- c(diff - half, diff + half)
    } else {
      tt <- stats::t.test(y[g == lv[j]], y[g == lv[i]], var.equal = FALSE,
                          conf.level = 1 - alpha_ci)
      p_raw <- tt$p.value
      ci <- as.numeric(tt$conf.int)
    }
    data.frame(comparison = paste(lv[j], "vs", lv[i]), diff = diff,
               lower = ci[1], upper = ci[2], p_raw = unname(p_raw))
  })
  res <- do.call(rbind, res)
  res$p_adj <- stats::p.adjust(res$p_raw, method = posthoc_method)

  out <- data.frame(
    Comparison = res$comparison,
    estimate = sprintf("%.2f (%.2f, %.2f)", res$diff, res$lower, res$upper),
    p.value = mjms_pvalue(res$p_adj)
  )

  test_text <- if (var_equal) "Pairwise _t_-tests" else "Pairwise Welch's _t_-tests"
  p_note <- if (posthoc_method == "none") {
    paste0(test_text, " without adjustment for multiple comparisons.")
  } else {
    paste0(test_text, " with ", method_text, ".")
  }
  ci_note <- if (posthoc_method == "none") {
    "Mean difference = first group minus second group; 95% CI not adjusted for multiple comparisons."
  } else if (posthoc_method == "bonferroni") {
    "Mean difference = first group minus second group; 95% CI adjusted by Bonferroni correction."
  } else {
    "Mean difference = first group minus second group; 95% CI adjusted by Bonferroni correction (conservative)."
  }

  out |>
    gt::gt() |>
    gt::tab_caption(caption = gt::md(mjms_caption(table_caption))) |>
    gt::cols_label(
      Comparison = gt::md("**Comparison**"),
      estimate = gt::md("**Mean difference  \n(95% CI)**"),
      p.value = gt::md("_P_**-value**")
    ) |>
    gt::cols_align(align = "left", columns = "Comparison") |>
    gt::cols_align(align = "center", columns = c("estimate", "p.value")) |>
    gt::tab_footnote(footnote = gt::md(ci_note),
                     locations = gt::cells_column_labels(columns = "estimate")) |>
    gt::tab_footnote(footnote = gt::md(p_note),
                     locations = gt::cells_column_labels(columns = "p.value")) |>
    gt::opt_footnote_marks(marks = "letters") |>
    add_abbreviation_note(abbreviation)
}

# linear regression ----

#' Linear regression test
#'
#' @description A Linear regression output table for SLR or MLR
#' @param data Data frame
#' @param outcome_var Outcome variable as a string
#' @param predictor_vars Predictor variables as a character vector. Interaction
#' terms can be included using standard R formula syntax, e.g. "Age * BMI"
#' or "Age:BMI"
#' @param var_labels New labels for variables in string
#' @param table_caption Caption for the table in string
#' @param abbreviation Full name of abbreviated variables
#' @return A linear regression output table
#' @importFrom stats lm as.formula
#' @importFrom rlang .data
#' @examples
#' lm_tbl(
#'   data = mjms_data,
#'   outcome_var = "Cholesterol",
#'   predictor_vars = c("Age * BMI", "Smoker"), # "Age * BMI" adds an interaction term
#'   var_labels = list(Age ~ "Age (Years)", BMI ~ "Body Mass Index"),
#'   table_caption = "Multiple Linear Regression for Cholesterol"
#' )
#'
#' @export
lm_tbl <- function(data, outcome_var, predictor_vars, var_labels = NULL,
                   table_caption = "Factors associated with outcome",
                   abbreviation = NULL){

  out_name <- outcome_var
  pred_names <- predictor_vars

  frmla <- stats::as.formula(paste(bt(out_name), "~", paste(bt(pred_names), collapse =  " + ")))
  model <- stats::lm(frmla, data = data)

  t_tbl <- broom::tidy(model) |>
    dplyr::select("term", "statistic") |>
    dplyr::mutate(tstat = sprintf("%.2f", .data$statistic)) |>
    dplyr::select("term", "tstat")

  r_squared <- summary(model)$r.squared

  gtsummary::with_gtsummary_theme(
    gtsummary::theme_gtsummary_journal("jama"),
    {
      linear_tbl <- model |>
        gtsummary::tbl_regression(
          label = var_labels,
          pvalue_fun = mjms_pvalue
        )|>
        gtsummary::modify_header(
          label = "**Factors**",
          estimate = "**Adjusted** _b_**(95% CI)**",
          p.value = "_P_**-value**"
        )|>
        gtsummary::modify_post_fmt_fun(
          fmt_fun = ~ gsub(" to ", ", ", .),
          columns = "estimate"
        )|>
        gtsummary::modify_table_body(
          ~ .x |>
            dplyr::left_join(t_tbl, by = "term") |>
            # reference category: "-" for the t-statistic; variable label rows
            # of categorical variables are left blank
            dplyr::mutate(tstat = ifelse(is.na(.data$tstat) & .data$reference_row %in% TRUE,
                                         "-", .data$tstat)) |>
            dplyr::relocate("tstat", .before = "p.value")
        )|>
        # reference category: regression coefficient written as 0
        gtsummary::modify_missing_symbol(
          symbol = "0", columns = "estimate",
          rows = .data$reference_row %in% TRUE
        )|>
        gtsummary::modify_column_unhide("tstat")|>
        gtsummary::modify_header(tstat = "**_t_-statistic**")|>
        gtsummary::modify_caption(mjms_caption(table_caption, n = "{N}"))

      linear_final <- linear_tbl |>
        gtsummary::remove_abbreviation("CI = Confidence Interval")|>
        gtsummary::modify_footnote_header(
          footnote = "Adjusted regression coefficients.",
          columns = "estimate"
        )|>
        gtsummary::modify_footnote_header(
          footnote = paste0("Multiple linear regression (*R*\u00b2 = ",
                            sprintf("%.3f", r_squared), ")."),
          columns = "p.value"
        )|>
        gtsummary::modify_footnote_body(
          footnote = "Reference category.",
          columns = "label",
          rows = .data$reference_row %in% TRUE
        )|>
        gtsummary::as_gt()|>
        gt::opt_footnote_marks(marks = "letters") |>
        add_abbreviation_note(abbreviation)

      return(linear_final)
    }
  )
}

# logistic regression ----

#' Logistic regression test
#'
#' @description A logistic regression output table
#' @param data Data frame
#' @param outcome_var Binary output variable as a string
#' @param predictor_vars Predictor variables as a character vector. Interaction
#' terms can be included using standard R formula syntax, e.g. "Age * Sex"
#' or "Age:Sex"
#' @param ref_levels List name of reference levels (optional)
#' @param cat_vars Categorical variables that wish to see the reference variable
#' @param var_labels List name of variable labels
#' @param table_caption Caption for the table in string
#' @param abbreviation Full name of abbreviated variables
#' @return A logistic regression output table
#' @importFrom stats glm binomial as.formula relevel
#' @importFrom rlang .data
#' @examples
#' logistic_tbl(
#' data = mjms_data,
#' outcome_var = "Heart_Disease",
#' predictor_vars = c("Age * Sex", "Smoker"), # "Age * Sex" adds an interaction term
#' ref_levels = list(Smoker = "No", Sex = "Female"),
#' cat_vars = c("Sex", "Smoker"),
#' table_caption = "Risk Factors for Heart Disease"
#' )
#'
#' @export
logistic_tbl <- function(data, outcome_var, predictor_vars, ref_levels = NULL,
                         var_labels = NULL, cat_vars = NULL,
                         table_caption = "Associated factors", abbreviation = NULL){

  out_name <- outcome_var
  pred_names <- predictor_vars

  if(!is.null(ref_levels)){
    for (v in names(ref_levels)) {
      if(v %in% names(data)){
        data[[v]] <- stats::relevel(as.factor(data[[v]]), ref = ref_levels[[v]])
      }
    }
  }

  model_formula <- stats::as.formula(
    paste(bt(out_name), "~", paste(bt(pred_names), collapse = " + "))
  )

  model <- stats::glm(model_formula, data = data, family = stats::binomial(link = "logit"))

  beta_tbl <- broom::tidy(model)|>
    dplyr::select("term", "estimate", "statistic") |>
    dplyr::mutate(
      b = sprintf("%.2f", .data$estimate),
      zstat = sprintf("%.2f", .data$statistic)
    )|>
    dplyr::select("term", "b", "zstat")

  gtsummary::with_gtsummary_theme(
    gtsummary::theme_gtsummary_journal("jama"),
    {
      logit_tbl <- model|>
        gtsummary::tbl_regression(
          exponentiate = TRUE,
          tidy_fun = broom.helpers::tidy_parameters,
          type = if(!is.null(cat_vars)) list(dplyr::all_of(cat_vars) ~ "categorical") else NULL,
          label = var_labels,
          pvalue_fun = mjms_pvalue
        )|>
        gtsummary::modify_header(
          label = "**Factors**",
          estimate = "**Adjusted OR    \n(95% CI)**",
          p.value = "_P_**-value**"
        )|>
        gtsummary::modify_post_fmt_fun(
          fmt_fun = ~ gsub(" to ", ", ", .),
          columns = "estimate"
        )|>
        gtsummary::modify_table_body(
          ~ .x|>
            dplyr::left_join(beta_tbl, by = "term")|>
            # reference category: b = 0 and "-" for the Wald statistic;
            # variable label rows of categorical variables are left blank
            dplyr::mutate(
              b = ifelse(is.na(.data$b) & .data$reference_row %in% TRUE, "0", .data$b),
              zstat = ifelse(is.na(.data$zstat) & .data$reference_row %in% TRUE, "-", .data$zstat)
            )|>
            dplyr::relocate("b", .before = "estimate")|>
            dplyr::relocate("zstat", .before = "p.value")
        )|>
        # reference category: odds ratio written as 1
        gtsummary::modify_missing_symbol(
          symbol = "1", columns = "estimate",
          rows = .data$reference_row %in% TRUE
        )|>
        gtsummary::modify_column_unhide(c("b", "zstat"))|>
        gtsummary::modify_header(b = "**_b_**", zstat = "**Wald statistic**")|>
        gtsummary::modify_caption(mjms_caption(table_caption, n = "{N}"))

      final_logit <- logit_tbl|>
        gtsummary::modify_footnote_header(
          footnote = "Wald test.",
          columns = "p.value"
        )|>
        gtsummary::modify_footnote_body(
          footnote = "Reference category.",
          columns = "label",
          rows = .data$reference_row %in% TRUE
        )|>
        gtsummary::remove_abbreviation("CI = Confidence Interval")|>
        gtsummary::remove_abbreviation("OR = Odds Ratio")

      final_logit <- final_logit|>
        gtsummary::as_gt()|>
        gt::opt_footnote_marks(marks = "letters") |>
        add_abbreviation_note(abbreviation)

      return(final_logit)
    }
  )
}

# mc nemar ----

#' McNemar's test
#'
#' @description A McNemar's output table
#' @param data Data frame
#' @param pre_var Pre variable
#' @param post_var Post variable
#' @param table_caption Caption for the table in string
#' @param header_pre Header for row variable
#' @param header_post Header for column variable
#' @return A McNemar's output table
#' @importFrom stats mcnemar.test setNames
#' @importFrom rlang .data :=
#' @examples
#' mcnemar_tbl(
#' data = mjms_data,
#' pre_var = "Symptom_Pre",
#' post_var = "Symptom_Post",
#' table_caption = "Symptom status pre- and post-treatment.",
#' header_pre = "Pre Symptom",
#' header_post = "Post Symptom"
#' )
#'
#' @export
mcnemar_tbl <- function(
    data, pre_var, post_var, table_caption = "Association between pre and post",
    header_pre = "Pre", header_post = "Post"){

  pre_nm <- pre_var
  post_nm <- post_var

  levs <- sort(union(unique(data[[pre_nm]]), unique(data[[post_nm]])))

  data_fixed <- data|>
    dplyr::mutate(
      !!pre_nm := factor(.data[[pre_nm]], levels = levs),
      !!post_nm := factor(.data[[post_nm]], levels = levs)
    )

  mcnemar_out <- stats::mcnemar.test(table(data[[pre_nm]], data[[post_nm]]), correct = TRUE)

  chi_val <- mcnemar_out$statistic
  df_val <- mcnemar_out$parameter
  p_val <- mcnemar_out$p.value

  row_counts <- data_fixed|>
    dplyr::count(label = as.character(.data[[pre_nm]]))|>
    dplyr::rename(n_row_total = "n")

  gtsummary::with_gtsummary_theme(
    gtsummary::theme_gtsummary_journal("jama"),
    {
      mcn_tbl <- data |>
        dplyr::select(dplyr::all_of(c(pre_nm, post_nm)))|>
        gtsummary::tbl_summary(
          by = dplyr::all_of(post_nm),
          include = dplyr::all_of(pre_nm),
          label = stats::setNames(list(header_pre), pre_nm),
          type = stats::setNames(list("categorical"), pre_nm),
          percent = "cell",
          statistic = list(gtsummary::all_categorical() ~ "{n} ({p})"),
          digits = list(gtsummary::all_categorical() ~ c(0,1))
        )|>
        gtsummary::modify_table_body(
          ~ .x |>
            dplyr::left_join(row_counts, by = "label")|>
            dplyr::mutate(
              n_total = ifelse(.data$row_type == "level", as.character(.data$n_row_total), NA),
              chisq_stats = ifelse(.data$row_type == "label",
                                   sprintf("%.2f (%d)", chi_val, df_val), NA),
              p_final = ifelse(.data$row_type == "label", mjms_pvalue(p_val), NA)
            )|>
            dplyr::relocate("n_total", "chisq_stats", "p_final", .after = dplyr::last_col())
        )|>
        gtsummary::modify_column_unhide(columns = c("n_total", "chisq_stats", "p_final"))|>
        gtsummary::modify_header(
          gtsummary::all_stat_cols() ~ "**{level}**    \n_n_ (%)",
          label = paste0("**", header_pre, "**"),
          n_total = "**_n_**",
          chisq_stats = "\u03c7\u00b2 **-statistic** \n(df)",
          p_final = "_P_**-value**"
        )|>
        gtsummary::modify_spanning_header(gtsummary::all_stat_cols() ~ paste0("**",header_post,"**"))|>
        gtsummary::modify_caption(mjms_caption(table_caption))|>
        gtsummary::remove_footnote_header()|>
        gtsummary::modify_footnote_header(
          footnote = "McNemar's Chi-squared test with continuity correction.",
          columns = "p_final"
        )|>
        gtsummary::modify_post_fmt_fun(
          fmt_fun = ~ strip_stat_suffix(.),
          columns = "label"
        )|>
        gtsummary::as_gt()|>
        gt::opt_footnote_marks(marks = "letters")

      return(mcn_tbl)
    }
  )
}

# chi-square ----

#' Chi-square test
#'
#' @description A Chi-square output table
#' @param data Data frame
#' @param exposure_var Categorical exposure variable
#' @param outcome_var Categorical outcome variable
#' @param table_caption Caption for the table in string
#' @return A Chi-square output table
#' @importFrom stats chisq.test
#' @importFrom rlang .data
#' @examples
#' chisq_tbl(
#'   data = mjms_data,
#'   exposure_var = "Sex",
#'   outcome_var = "Smoker",
#'   table_caption = "Association of Gender vs. Smoking Status."
#' )
#'
#' @export
chisq_tbl <- function(
    data, exposure_var, outcome_var, table_caption = "Association between exposure and outcome"){

  exp_name <- exposure_var
  out_name <- outcome_var

  chi_out <- stats::chisq.test(table(data[[exp_name]], data[[out_name]]))
  chi_val <- chi_out$statistic
  df_val <- chi_out$parameter
  p_val <- chi_out$p.value

  row_counts <- data|>
    dplyr::count(.data[[exp_name]])|>
    dplyr::mutate(label = as.character(.data[[exp_name]]))|>
    dplyr::rename(n_row = "n")

  gtsummary::with_gtsummary_theme(
    gtsummary::theme_gtsummary_journal("jama"),
    {
      chi_tbl <- data |>
        gtsummary::tbl_summary(
          by = dplyr::all_of(out_name),
          include = dplyr::all_of(exp_name),
          percent = "row",
          statistic = gtsummary::all_categorical() ~ "{n} ({p})",
          digits = gtsummary::all_categorical() ~ c(0,1)
        )

      chi_tbl <- chi_tbl|>
        gtsummary::modify_table_body(
          ~ .x |>
            dplyr::left_join(row_counts, by = "label") |>
            dplyr::mutate(
              n_total = ifelse(.data$row_type == "label", NA, .data$n_row),
              chi_stat = ifelse(.data$row_type == "label",
                                sprintf("%.2f (%d)", chi_val, df_val), NA),
              p_val_custom = ifelse(.data$row_type == "label", mjms_pvalue(p_val), NA))|>
            dplyr::relocate("n_total", "chi_stat", "p_val_custom", .after = dplyr::last_col()))|>
        gtsummary::modify_column_unhide(columns = c("n_total", "chi_stat", "p_val_custom"))|>
        gtsummary::modify_header(
          label = "**Variable**",
          gtsummary::all_stat_cols() ~ "**{level}** \n_n_ (%)",
          n_total = "**_n_**",
          chi_stat = "\u03c7\u00b2 **-statistic** \n(df)",
          p_val_custom = "_P_**-value**"
        )|>
        gtsummary::modify_spanning_header(gtsummary::all_stat_cols() ~ paste0("**", out_name,"**"))|>
        gtsummary::modify_caption(mjms_caption(table_caption))|>
        gtsummary::remove_footnote_header()|>
        gtsummary::modify_footnote_header(
          footnote = "Chi-square test for independence.",
          columns = "p_val_custom"
        )|>
        gtsummary::modify_post_fmt_fun(
          fmt_fun = ~ strip_stat_suffix(.),
          columns = "label"
        )|>
        gtsummary::as_gt()|>
        gt::opt_footnote_marks(marks = "letters")

      return(chi_tbl)
    }
  )
}

# diagnostic test ----

#' Diagnostic test
#'
#' @description A diagnostic test output table with/without ROC Curve
#' @param data Data frame
#' @param status_var Target variable (Gold standard)
#' @param marker_map Define index tests/markers, friendly labels and cutoff points
#' @param show_plot TRUE(plot) FALSE(no plot)
#' @param plot_marker Specific test visualize in the ROC plot
#' @param table_caption Caption for the table in string
#' @param abbreviation Full name of abbreviated variables
#' @param seednum Random seed for the bootstrap confidence intervals of
#' sensitivity and specificity, so results are reproducible. NULL (default)
#' does not set a seed.
#' @return A diagnostic table with/without ROC plot
#' @importFrom pROC roc coords ci.auc ci.coords
#' @importFrom ggplot2 ggplot aes geom_abline geom_step scale_x_continuous scale_y_continuous labs theme_minimal
#' @importFrom rlang .data
#' @examples
#' med_marker <- list(
#' Cholesterol   = list(label = "Serum Cholesterol (Cutoff: 200 mg/dL)", cutoff = 200),
#' BMI           = list(label = "Body Mass Index (Cutoff: 25 kg/m2)", cutoff = 25),
#' SBP_Left_Arm  = list(label = "Systolic BP - Left (Cutoff: 140 mmHg)", cutoff = 140)
#' )
#' diagnostic_tbl(
#'  data = mjms_data,
#'  status_var = "Gold_Standard",
#'  marker_map = med_marker, # list of all index markers
#'  show_plot = TRUE,
#'  plot_marker = "Cholesterol", # show plot for Cholesterol
#'  table_caption = "Diagnostic Accuracy of Cardiovascular Markers.",
#'  abbreviation = c("AUC = Area Under Curve", "SBP = Systolic Blood Pressure"),
#'  seednum = 123
#' )
#'
#' @export
diagnostic_tbl <- function(
    data, status_var, marker_map, show_plot = FALSE, plot_marker = NULL,
    table_caption = "Diagnostic performance", abbreviation = NULL,
    seednum = NULL){

  if (!is.null(seednum) && !(is.numeric(seednum) && length(seednum) == 1)) {
    stop("`seednum` must be a single number or NULL.", call. = FALSE)
  }

  marker_cols <- names(marker_map)
  marker_labels <- stats::setNames(lapply(marker_map, function(x) x$label), marker_cols)

  diag_stats <- function(data_sub, variable, type){
    if (!status_var %in% names(data_sub)) return(tibble::tibble(complex = "Error: No Status"))

    status_data <- data_sub[[status_var]]
    marker_data <- data_sub[[variable]]
    cutoff <- marker_map[[variable]]$cutoff

    status_f <- factor(status_data)
    lvls <- rev(levels(status_f))

    roc_val <- pROC::roc(status_f, marker_data, quiet = TRUE, levels = lvls)

    val <- "NA"
    if (type == "sens"){
      res <- pROC::coords(roc_val, x = cutoff, input = "threshold", ret = "sensitivity", transpose = FALSE)
      # seed set right before each bootstrap so every CI is reproducible
      if (!is.null(seednum)) set.seed(seednum)
      ci_val <- suppressMessages(pROC::ci.coords(roc_val, x = cutoff, input = "threshold", ret = "sensitivity"))
      val <- sprintf("%.1f (%.1f, %.1f)", res$sensitivity * 100,
                     ci_val[[1]][1] * 100, ci_val[[1]][3] * 100)
    }

    if (type == "spec"){
      res <- pROC::coords(roc_val, x = cutoff, input = "threshold", ret = "specificity", transpose = FALSE)
      if (!is.null(seednum)) set.seed(seednum)
      ci_val <- suppressMessages(pROC::ci.coords(roc_val, x = cutoff, input = "threshold", ret = "specificity"))
      val <- sprintf("%.1f (%.1f, %.1f)", res$specificity * 100,
                     ci_val[[1]][1] * 100, ci_val[[1]][3] * 100)
    }

    if (type == "auc"){
      ci_val <- as.numeric(pROC::ci.auc(roc_val))
      val <- sprintf("%.2f (%.2f, %.2f)", ci_val[2], ci_val[1], ci_val[3])
    }
    return(tibble::tibble(complex = val))
  }

  gtsummary::with_gtsummary_theme(
    gtsummary::theme_gtsummary_journal("jama"),
    {
      t_sens <- data |>
        dplyr::select(dplyr::all_of(c(status_var, marker_cols))) |>
        gtsummary::tbl_custom_summary(
          include = dplyr::all_of(marker_cols), label = marker_labels,
          stat_fns = ~ function(data, variable, ...) diag_stats(data, variable, "sens"),
          statistic = ~ "{complex}")|>
        gtsummary::modify_header(stat_0 = "**Sensitivity (%)   \n(95% CI)**")

      t_spec <- data |>
        dplyr::select(dplyr::all_of(c(status_var, marker_cols))) |>
        gtsummary::tbl_custom_summary(
          include = dplyr::all_of(marker_cols), label = marker_labels,
          stat_fns = ~ function(data, variable, ...) diag_stats(data, variable, "spec"),
          statistic = ~ "{complex}") |>
        gtsummary::modify_header(stat_0 = "**Specificity (%)   \n(95% CI)**")

      t_auc <- data |>
        dplyr::select(dplyr::all_of(c(status_var, marker_cols))) |>
        gtsummary::tbl_custom_summary(
          include = dplyr::all_of(marker_cols), label = marker_labels,
          stat_fns = ~ function(data, variable, ...) diag_stats(data, variable, "auc"),
          statistic = ~ "{complex}") |>
        gtsummary::modify_header(stat_0 = "**AUC (95% CI)**")

      t_pval <- data |>
        dplyr::select(dplyr::all_of(c(status_var, marker_cols)))|>
        gtsummary::tbl_summary(by = dplyr::all_of(status_var), label = marker_labels)|>
        gtsummary::add_p(test= list(gtsummary::all_continuous() ~ "wilcox.test"),
                         pvalue_fun = mjms_pvalue)|>
        gtsummary::modify_column_hide(dplyr::all_of(c("stat_1", "stat_2")))|>
        gtsummary::modify_header(p.value = "_P_**-value**")

      final_diag <- gtsummary::tbl_merge(
        tbls = list(t_sens, t_spec, t_auc, t_pval),
        tab_spanner = FALSE
      )|>
        gtsummary::modify_header(label = "**Variable (cutoff)**")

      final_diag <- final_diag |>
        gtsummary::remove_footnote_header()|>
        gtsummary::modify_footnote_header(footnote = "Null hypothesis: true area = 0.5.",
                                          columns = "p.value_4")|>
        gtsummary::modify_post_fmt_fun(
          fmt_fun = ~ strip_stat_suffix(.),
          columns = "label"
        )|>
        gtsummary::as_gt()|>
        gt::opt_footnote_marks(marks = "letters")|>
        add_abbreviation_note(abbreviation)|>
        gt::tab_caption(caption = gt::md(mjms_caption(table_caption, n = nrow(data))))

      plot_diag <- NULL
      if (show_plot){
        target_marker <- if (is.null(plot_marker)) marker_cols[1] else plot_marker
        roc_objs <- pROC::roc(data[[status_var]], data[[target_marker]], ci = TRUE, quiet = TRUE)
        plot_df <- data.frame(sen = roc_objs$sensitivities, one_spec = 1 - roc_objs$specificities)

        plot_diag <- ggplot2::ggplot(plot_df, ggplot2::aes(x = .data$one_spec, y = .data$sen)) +
          ggplot2::geom_abline(intercept = 0, slope = 1, color = "darkgrey", linetype = "dashed") +
          ggplot2::geom_step(color = "turquoise", linewidth = 1.2) +
          ggplot2::scale_x_continuous(expand = c(0,0), limits = c(0,1)) +
          ggplot2::scale_y_continuous(expand = c(0,0), limits = c(0,1)) +
          ggplot2::labs(
            title = paste("ROC Curve:", marker_map[[target_marker]]$label),
            x = "1 - Specificity", y = "Sensitivity"
          ) +
          ggplot2::theme_minimal()
        return(list(table = final_diag, plot = plot_diag))
      }

      return(final_diag)
    }
  )
}

# Pearson correlation ----

#' Pearson's correlation
#'
#' @description A Pearson's correlation output table
#' @param data Data frame
#' @param included_var Variable to be included from the data frame
#' @param abbreviation Full name of abbreviated variables
#' @param table_caption Caption for the table in string
#' @return A Pearson's Correlation output table
#' @importFrom stats sd cor cor.test
#' @importFrom rlang .data
#' @examples
#' pearson_tbl(
#'   data = mjms_data,
#'   included_var = c("Age", "BMI", "SBP_Left_Arm", "SBP_Right_Arm"),
#'   abbreviation = "BMI = body mass index, SBP = systolic blood pressure",
#'   table_caption = "Correlation between variables."
#' )
#'
#' @export
pearson_tbl <- function(
    data, included_var = NULL, abbreviation = NULL,
    table_caption = "Correlation between variables"){

  if (is.null(included_var)){
    corr_subset <- data |> dplyr::select(dplyr::where(is.numeric))
  } else {
    corr_subset <- data |> dplyr::select(dplyr::all_of(included_var)) |> dplyr::select(dplyr::where(is.numeric))
  }

  var_names <- colnames(corr_subset)
  n_var <- ncol(corr_subset)

  sd_vals <- apply(corr_subset, 2, stats::sd, na.rm = TRUE)
  r_mat <- stats::cor(corr_subset, method = "pearson", use = "complete.obs")
  p_mat <- matrix(NA, n_var, n_var)

  for (i in seq_len(n_var)) {
    for (j in seq_len(n_var)) {
      p_mat[i, j] <- stats::cor.test(corr_subset[[i]], corr_subset[[j]])$p.value
    }
  }

  tabs <- matrix("", ncol = n_var, nrow = n_var)
  colnames(tabs) <- var_names
  rownames(tabs) <- var_names

  for (i in seq_len(n_var)) {
    for (j in seq_len(n_var)) {
      if(i == j){
        tabs[i, j] <- sprintf("%.2f", sd_vals[i])
      } else if(i < j){
        p_val <- p_mat[i, j]
        tabs[i, j] <- mjms_pvalue(p_val)
      } else {
        tabs[i, j] <- sprintf("%.2f", r_mat[i, j])
      }
    }
  }

  gt_table <- as.data.frame(tabs)|>
    tibble::rownames_to_column(var = "Variables")|>
    gt::gt(rowname_col = "Variables")|>
    gt::tab_caption(caption = gt::md(mjms_caption(table_caption, n = nrow(data))))|>
    gt::tab_stubhead(label = "Variables")|>
    gt::cols_align(align = "center", gt::everything())

  for (i in seq_len(n_var)) {
    for (j in seq_len(n_var)) {
      target_col <- var_names[j]
      if (i == j) {
        gt_table <- gt_table|>
          gt::tab_footnote(footnote = "Standard Deviation (SD)",
                           locations = gt::cells_body(columns = dplyr::all_of(target_col), rows = i))
      } else if (i < j){
        gt_table <- gt_table|>
          gt::tab_footnote(footnote = "P-value",
                           locations = gt::cells_body(columns = dplyr::all_of(target_col), rows = i))
      } else {
        gt_table <- gt_table|>
          gt::tab_footnote(footnote = "Pearson correlation coefficient (r)",
                           locations = gt::cells_body(columns = dplyr::all_of(target_col), rows = i))
      }
    }
  }

  gt_table <- add_abbreviation_note(gt_table, abbreviation)

  gt_table |>
    gt::opt_footnote_marks(marks = "letters")|>
    gt::tab_style(style = gt::cell_text(weight = "bold"), locations = gt::cells_stub())|>
    gt::tab_options(
      table.font.size = gt::px(14), column_labels.font.weight = "bold",
      heading.title.font.size = gt::px(16), table.border.top.style = "none",
      table.border.bottom.color = "black", column_labels.border.top.color = "black",
      column_labels.border.bottom.color = "black", table.width = gt::pct(90)
    )|>
    gt::opt_row_striping()
}
