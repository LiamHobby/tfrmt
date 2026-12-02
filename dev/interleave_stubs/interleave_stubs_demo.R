# Prototype: text columns between result columns (see dev/interleave-stubs-mock)
#
#   Test | Group 1: [Group 1 | N | n | Estimate | 95 % CI: LL UL]
#        | Group 2: [Group 2 | N | n | Estimate | 95 % CI: LL UL]
#        | Difference G1 vs. G2: [Value | 95 % CI: LL UL]
#
# "Test" is the only stub column. The "Group 1" / "Group 2" text columns are
# ordinary result columns whose values are text, formatted with `frmt_text()`.
# Run from the tfrmt package root.

devtools::load_all()
library(dplyr)

# One row per test, comparing two treatment groups. The groups being compared
# differ per row, so the group names are data, not headers.
comparisons <- tibble::tribble(
  ~Test,                 ~g1,            ~g2,            ~N1, ~n1, ~N2, ~n2,
  "Response at Week 12", "Drug A 10 mg", "Placebo",       86,  41,  84,  22,
  "Response at Week 24", "Drug A 20 mg", "Placebo",       85,  52,  84,  25,
  "Remission",           "Drug A 20 mg", "Drug A 10 mg",  85,  30,  86,  21
)

# Wald CI for a proportion / difference in proportions, in %
ci <- function(p, se) round(100 * c(p, p - 1.96 * se, p + 1.96 * se), 1)

ard <- comparisons |>
  rowwise() |>
  reframe(
    Test = Test,
    span = rep(c("Group 1", "Group 2", "Difference G1 vs. G2"), c(6, 6, 3)),
    ci_span = c(
      rep(c(NA, NA, NA, NA, "95 % CI", "95 % CI"), 2),
      NA, "95 % CI", "95 % CI"
    ),
    col = c(
      "Group 1", "N", "n", "Estimate", "LL", "UL",
      "Group 2", "N", "n", "Estimate", "LL", "UL",
      "Value", "LL", "UL"
    ),
    param = c(
      rep(c("grp", "N", "n", "est", "ll", "ul"), 2),
      "est", "ll", "ul"
    ),
    # value is character so the group names can sit alongside the numbers
    value = c(
      g1, N1, n1, ci(n1 / N1, sqrt((n1 / N1) * (1 - n1 / N1) / N1)),
      g2, N2, n2, ci(n2 / N2, sqrt((n2 / N2) * (1 - n2 / N2) / N2)),
      ci(
        n1 / N1 - n2 / N2,
        sqrt((n1 / N1) * (1 - n1 / N1) / N1 + (n2 / N2) * (1 - n2 / N2) / N2)
      )
    ) |>
      as.character()
  )

interleave_spec <- tfrmt(
  label = Test,
  column = c(span, ci_span, col),
  param = param,
  value = value,
  body_plan = body_plan(
    frmt_structure(group_val = ".default", label_val = ".default", frmt("xx.x")),
    frmt_structure(group_val = ".default", label_val = ".default", grp = frmt_text()),
    frmt_structure(group_val = ".default", label_val = ".default", N = frmt("xxx")),
    frmt_structure(group_val = ".default", label_val = ".default", n = frmt("xxx"))
  ),
  col_style_plan = col_style_plan(
    col_style_structure(col = c("Group 1", "Group 2"), align = "left", width = 14),
    col_style_structure(col = c(N, n), align = "right"),
    col_style_structure(col = c(Estimate, LL, UL, Value), align = ".", type = "char")
  ),
  col_plan = col_plan(
    Test,
    span_structure(
      span = "Group 1",
      col = c(`Group 1`, N, n, Estimate)
    ),
    span_structure(span = "Group 1", ci_span = "95 % CI", col = c(LL, UL)),
    span_structure(
      span = "Group 2",
      col = c(`Group 2`, N, n, Estimate)
    ),
    span_structure(span = "Group 2", ci_span = "95 % CI", col = c(LL, UL)),
    span_structure(span = "Difference G1 vs. G2", col = Value),
    span_structure(span = "Difference G1 vs. G2", ci_span = "95 % CI", col = c(LL, UL))
  )
)

interleave_gt <- print_to_gt(interleave_spec, ard)
interleave_gt

# Render to PDF via docorator (LaTeX engine, needs TinyTeX: tinytex::install_tinytex())
library(docorator)

interleave_doc <- as_docorator(
  interleave_gt,
  display_name = "interleave_stubs_demo",
  display_loc = "dev/interleave_stubs",
  header = fancyhead(
    fancyrow(left = "Protocol: DEMO-001", right = doc_pagenum()),
    fancyrow(center = "Table 14.2.1 Response Rates: Pairwise Treatment Comparisons"),
    fancyrow(center = "Full Analysis Set")
  ),
  footer = fancyfoot(
    fancyrow(left = "Group text columns are result columns formatted with frmt_text() (prototype)"),
    fancyrow(left = doc_path(), right = doc_datetime())
  ),
  tbl_scale = FALSE, # keep the col_style_plan widths
  geometry = geom_set(left = "0.6in", right = "0.6in"),
  save_object = FALSE
)

render_pdf(interleave_doc)
