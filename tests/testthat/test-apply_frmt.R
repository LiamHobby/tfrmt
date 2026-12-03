test_that("applying frmt", {
    sample_df <- data.frame(
        x = c(1234.5678, 345.6789, 56.7891, 4567.8910, 8.9101)
    )

    sample_frmt_no_dec <- frmt("xxx")
    sample_frmt_single_dec <- frmt("xxx.x")
    sample_frmt_double_dec <- frmt("xxx.xx")

    sample_df_no_dec_frmted <- apply_frmt.frmt(
        frmt_def = sample_frmt_no_dec,
        .data = sample_df,
        value = rlang::quo(x)
    )

    sample_df_single_dec_frmted <- apply_frmt.frmt(
        frmt_def = sample_frmt_single_dec,
        .data = sample_df,
        value = rlang::quo(x)
    )

    sample_df_double_dec_frmted <- apply_frmt.frmt(
        frmt_def = sample_frmt_double_dec,
        .data = sample_df,
        value = rlang::quo(x)
    )

    expect_identical(
        sample_df_no_dec_frmted$x,
        c("1235", "346", " 57", "4568", "  9")
    )

    expect_identical(
        sample_df_single_dec_frmted$x,
        c("1234.6", "345.7", " 56.8", "4567.9", "  8.9")
    )

    expect_identical(
        sample_df_double_dec_frmted$x,
        c("1234.57", "345.68", " 56.79", "4567.89", "  8.91")
    )
})

test_that("applying frmt - scientific", {
    sample_df <- data.frame(
        x = c(1234.5678, 345.6789, 56.7891, 4567.8910, 8.9101, 0.0678)
    )

    sample_frmt_10x <- frmt(expression = "xxx.x", scientific = " x10^x")
    sample_frmt_10xx <- frmt(expression = "xxx.x", scientific = " x10^xx")
    sample_frmt_ex <- frmt(expression = "xxx.x", scientific = "e^x")
    sample_frmt_exxxx <- frmt(expression = "xxx.x", scientific = "e^xxxx")

    sample_df_frmted_10x <- apply_frmt.frmt(
        .data = sample_df,
        value = rlang::sym("x"),
        frmt_def = sample_frmt_10x
    )

    sample_df_frmted_10xx <- apply_frmt.frmt(
        .data = sample_df,
        value = rlang::sym("x"),
        frmt_def = sample_frmt_10xx
    )

    sample_df_frmted_ex <- apply_frmt.frmt(
        .data = sample_df,
        value = rlang::sym("x"),
        frmt_def = sample_frmt_ex
    )

    sample_df_frmted_exxxx <- apply_frmt.frmt(
        .data = sample_df,
        value = rlang::sym("x"),
        frmt_def = sample_frmt_exxxx
    )

    expect_identical(
        sample_df_frmted_10x$x,
        c(
            "  1.2 x10^3",
            "  3.5 x10^2",
            "  5.7 x10^1",
            "  4.6 x10^3",
            "  8.9 x10^0",
            "  6.8 x10^-2"
        )
    )

    expect_identical(
        sample_df_frmted_10xx$x,
        c(
            "  1.2 x10^ 3",
            "  3.5 x10^ 2",
            "  5.7 x10^ 1",
            "  4.6 x10^ 3",
            "  8.9 x10^ 0",
            "  6.8 x10^-2"
        )
    )

    expect_identical(
        sample_df_frmted_ex$x,
        c(
            "  1.2e^3",
            "  3.5e^2",
            "  5.7e^1",
            "  4.6e^3",
            "  8.9e^0",
            "  6.8e^-2"
        )
    )
    expect_identical(
        sample_df_frmted_exxxx$x,
        c(
            "  1.2e^   3",
            "  3.5e^   2",
            "  5.7e^   1",
            "  4.6e^   3",
            "  8.9e^   0",
            "  6.8e^  -2"
        )
    )
})


test_that("applying frmt - transform", {
    sample_df <- data.frame(
        x = c(1234.5678, 345.6789, 56.7891, 4567.8910, 8.9101)
    )

    formula_transform <- frmt("xxx", transform = ~ . * 100)
    fx_transform <- frmt("xxx.x", transform = function(x) {
        x^2
    })

    formula_result <- apply_frmt.frmt(
        frmt_def = formula_transform,
        .data = sample_df,
        value = rlang::quo(x)
    ) %>%
        dplyr::pull(x)

    expect_identical(
        formula_result,
        c("123457", "34568", "5679", "456789", "891")
    )

    fx_result <- apply_frmt.frmt(
        frmt_def = fx_transform,
        .data = sample_df,
        value = rlang::quo(x)
    ) %>%
        dplyr::pull(x)

    expect_identical(
        fx_result,
        c("1524157.7", "119493.9", "3225.0", "20865628.2", " 79.4")
    )
})


test_that("applying frmt - preserves decimal places after rounding", {
    sample_df <- data.frame(
        x = c(10, 12.3647, 3, 100, 167.299)
    )

    sample_frmt_1dec <- frmt(expression = "xxx.x")
    sample_frmt_2dec <- frmt(expression = "xxx.xx")
    sample_frmt_10x <- frmt(expression = "xxx.x", scientific = " x10^x")

    sample_df_frmted_1dec <- apply_frmt.frmt(
        .data = sample_df,
        value = rlang::sym("x"),
        frmt_def = sample_frmt_1dec
    )

    sample_df_frmted_2dec <- apply_frmt.frmt(
        .data = sample_df,
        value = rlang::sym("x"),
        frmt_def = sample_frmt_2dec
    )

    sample_df_frmted_10x <- apply_frmt.frmt(
        .data = sample_df,
        value = rlang::sym("x"),
        frmt_def = sample_frmt_10x
    )

    expect_identical(
        sample_df_frmted_1dec$x,
        c(" 10.0", " 12.4", "  3.0", "100.0", "167.3")
    )

    expect_identical(
        sample_df_frmted_2dec$x,
        c(" 10.00", " 12.36", "  3.00", "100.00", "167.30")
    )

    expect_identical(
        sample_df_frmted_10x$x,
        c(
            "  1.0 x10^1",
            "  1.2 x10^1",
            "  3.0 x10^0",
            "  1.0 x10^2",
            "  1.7 x10^2"
        )
    )
})

test_that("applying frmt_combine - 2x", {
    sample_df <- tibble::tibble(
        group = "group",
        lab = rep(paste("lab", 1:5), 2),
        col = "col",
        y = rep(c("A", "B"), each = 5),
        # fmt: skip
        x = c(
            1234.5678, 2345.6789, 3456.7891, 4567.8910, 5678.9101,
            1.2345678, 2.3456789, 3.4567891, 4.5678910, 5.6789101
        )
    )

    sample_frmt <- frmt_combine(
        "{A} {B}",
        A = frmt("xxx.x"),
        B = frmt("(X.X%)")
    )

    sample_df_frmted <- apply_frmt.frmt_combine(
        frmt_def = sample_frmt,
        .data = sample_df,
        value = rlang::quo(x),
        param = rlang::quo(y),
        column = vars(col),
        label = rlang::quo(lab),
        group = vars(group)
    )

    expect_identical(
        sample_df_frmted,
        tibble::tibble(
            group = "group",
            lab = paste("lab", 1:5),
            col = "col",
            y = "A",
            x = c(
                "1234.6 (1.2%)",
                "2345.7 (2.3%)",
                "3456.8 (3.5%)",
                "4567.9 (4.6%)",
                "5678.9 (5.7%)"
            )
        )
    )
})

test_that("applying frmt_combine missing", {
    # Both missing
    sample_df <- tibble::tibble(
        group = "group",
        lab = rep(paste("lab", 1:5), 2),
        col = "col",
        y = rep(c("A", "B"), each = 5),
        # fmt: skip
        x = c(
            1234.5678, 2345.6789, 3456.7891, 4567.8910, NA,
            1.2345678, 2.3456789, 3.4567891, 4.5678910, NA
        )
    )

    sample_frmt <- frmt_combine(
        "{A} {B}",
        A = frmt("xxx.x"),
        B = frmt("(X.X%)"),
        missing = "Missing"
    )

    sample_df_frmted <- apply_frmt.frmt_combine(
        frmt_def = sample_frmt,
        .data = sample_df,
        value = rlang::quo(x),
        param = rlang::quo(y),
        column = vars(col),
        label = rlang::quo(lab),
        group = vars(group)
    )

    expect_identical(
        sample_df_frmted,
        tibble::tibble(
            group = "group",
            lab = paste("lab", 1:5),
            col = "col",
            y = "A",
            x = c(
                "1234.6 (1.2%)",
                "2345.7 (2.3%)",
                "3456.8 (3.5%)",
                "4567.9 (4.6%)",
                "Missing"
            )
        )
    )
    #One Missing
    sample_df <- tibble::tibble(
        group = "group",
        lab = rep(paste("lab", 1:5), 2),
        col = "col",
        y = rep(c("A", "B"), each = 5),
        # fmt: skip
        x = c(
            1234.5678, 2345.6789, 3456.7891, 4567.8910, NA,
            1.2345678, 2.3456789, 3.4567891, 4.5678910, 5.6789101
        )
    )

    sample_frmt <- frmt_combine(
        "{A} {B}",
        A = frmt("xxx.x"),
        B = frmt("(X.X%)"),
        missing = "Missing"
    )

    sample_df_frmted <- apply_frmt.frmt_combine(
        frmt_def = sample_frmt,
        .data = sample_df,
        value = rlang::quo(x),
        param = rlang::quo(y),
        column = vars(col),
        label = rlang::quo(lab),
        group = vars(group)
    )

    expect_identical(
        sample_df_frmted,
        tibble::tibble(
            group = "group",
            lab = paste("lab", 1:5),
            col = "col",
            y = "A",
            x = c(
                "1234.6 (1.2%)",
                "2345.7 (2.3%)",
                "3456.8 (3.5%)",
                "4567.9 (4.6%)",
                "NA (5.7%)"
            )
        )
    )
})

test_that("applying frmt_combine - 3x", {
    sample_df <- tibble::tibble(
        group = "group",
        lab = rep(paste("lab", 1:5), 3),
        col = "col",
        y = rep(c("A", "B", "C"), each = 5),
        # fmt: skip
        x = c(
            1234.5678, 2345.6789, 3456.7891, 4567.8910, 5678.9101,
            1.2345678, 2.3456789, 3.4567891, 4.5678910, 5.6789101,
            10, 111, 1112, 13, 114
        )
    )

    sample_frmt <- frmt_combine(
        "{A} {B} - {C}",
        A = frmt("xxx.x"),
        B = frmt("(X.X%)"),
        C = frmt("*XXXX.X")
    )

    sample_df_frmted <- apply_frmt.frmt_combine(
        frmt_def = sample_frmt,
        .data = sample_df,
        value = rlang::quo(x),
        param = rlang::quo(y),
        column = vars(col),
        label = rlang::quo(lab),
        group = vars(group)
    )

    expect_identical(
        sample_df_frmted,
        tibble::tibble(
            group = "group",
            lab = paste("lab", 1:5),
            col = "col",
            y = "A",
            x = c(
                "1234.6 (1.2%) - *  10.0",
                "2345.7 (2.3%) - * 111.0",
                "3456.8 (3.5%) - *1112.0",
                "4567.9 (4.6%) - *  13.0",
                "5678.9 (5.7%) - * 114.0"
            )
        )
    )
})

test_that("applying frmt_combine - no unique labels, so unable to frmt_combine", {
    sample_df <- tibble::tibble(
        group = "group",
        lab = paste("lab", 1:15),
        col = "col",
        y = rep(c("A", "B", "C"), each = 5),
        # fmt: skip
        x = c(
            1234.5678, 2345.6789, 3456.7891, 4567.8910, 5678.9101,
            1.2345678, 2.3456789, 3.4567891, 4.5678910, 5.6789101,
            10, 111, 1112, 13, 114
        )
    )

    sample_frmt <- frmt_combine(
        "{A} {B} - {C}",
        A = frmt("xxx.x"),
        B = frmt("(X.X%)"),
        C = frmt("*XXXX.X")
    )

    expect_warning(
        sample_df_frmted <- apply_frmt.frmt_combine(
            frmt_def = sample_frmt,
            .data = sample_df,
            value = rlang::quo(x),
            param = rlang::quo(y),
            column = vars(col),
            label = rlang::quo(lab),
            group = vars(group)
        ),
        "Unable to apply `frmt_combine` due to uniqueness of column/row identifiers. Params that are to be combined need to have matching values across: "
    )

    expect_identical(
        sample_df_frmted,
        tibble::tibble(
            group = "group",
            # fmt: skip
            lab = c(
                "lab 1", "lab 10", "lab 11", "lab 12", "lab 13",
                "lab 14", "lab 15", "lab 2", "lab 3", "lab 4",
                "lab 5", "lab 6", "lab 7", "lab 8", "lab 9"
            ),
            col = "col",
            # fmt: skip
            y = c(
                "A", "B", "C", "C", "C",
                "C", "C", "A", "A", "A",
                "A", "B", "B", "B", "B"
            ),
            x = c(
                "1234.6 NA - NA",
                "NA (5.7%) - NA",
                "NA NA - *  10.0",
                "NA NA - * 111.0",
                "NA NA - *1112.0",
                "NA NA - *  13.0",
                "NA NA - * 114.0",
                "2345.7 NA - NA",
                "3456.8 NA - NA",
                "4567.9 NA - NA",
                "5678.9 NA - NA",
                "NA (1.2%) - NA",
                "NA (2.3%) - NA",
                "NA (3.5%) - NA",
                "NA (4.6%) - NA"
            )
        )
    )
})


test_that("applying frmt_when", {
    #Test frmt_when alone
    sample_df <- tibble::tibble(
        group = "group",
        lab = rep(paste("lab", 1:5), 2),
        col = "col",
        y = rep(c("A", "B"), each = 5),
        x = c(
            1234.5678,
            2345.6789,
            3456.7891,
            4567.8910,
            5678.9101,
            1.2345678,
            2.3456789,
            3.4567891,
            4.5678910,
            5.6789101
        )
    )

    sample_frmt <- frmt_when(
        ">1000" ~ frmt("XXX.X"),
        "TRUE" ~ "Undectable"
    )

    sample_df_frmted <- apply_frmt(
        frmt_def = sample_frmt,
        .data = sample_df,
        value = rlang::quo(x),
        param = "y",
        column = vars(col),
        label = rlang::quo(lab),
        group = vars(group)
    )

    # nolint start: commas_linter
    man_df <- tibble::tribble(
        ~group  , ~lab    , ~col  , ~y  , ~x           ,
        "group" , "lab 1" , "col" , "A" , "1234.6"     ,
        "group" , "lab 2" , "col" , "A" , "2345.7"     ,
        "group" , "lab 3" , "col" , "A" , "3456.8"     ,
        "group" , "lab 4" , "col" , "A" , "4567.9"     ,
        "group" , "lab 5" , "col" , "A" , "5678.9"     ,
        "group" , "lab 1" , "col" , "B" , "Undectable" ,
        "group" , "lab 2" , "col" , "B" , "Undectable" ,
        "group" , "lab 3" , "col" , "B" , "Undectable" ,
        "group" , "lab 4" , "col" , "B" , "Undectable" ,
        "group" , "lab 5" , "col" , "B" , "Undectable" ,
    )
    # nolint end

    expect_identical(sample_df_frmted, man_df)

    #Test in combination
    sample_frmt_combo <- frmt_combine(
        "{A} {B}",
        A = frmt("xxx.x"),
        B = frmt_when(
            ">3" ~ frmt("(X.X%)"),
            "<=3" ~ frmt("Undetectable")
        )
    )

    sample_df_frmted <- apply_frmt.frmt_combine(
        frmt_def = sample_frmt_combo,
        .data = sample_df,
        value = rlang::quo(x),
        param = rlang::quo(y),
        column = vars(col),
        label = rlang::quo(lab),
        group = vars(group)
    )

    # nolint start: commas_linter
    man_df_combo <- tibble::tribble(
        ~group  , ~lab    , ~col  , ~y  , ~x                    ,
        "group" , "lab 1" , "col" , "A" , "1234.6 Undetectable" ,
        "group" , "lab 2" , "col" , "A" , "2345.7 Undetectable" ,
        "group" , "lab 3" , "col" , "A" , "3456.8 (3.5%)"       ,
        "group" , "lab 4" , "col" , "A" , "4567.9 (4.6%)"       ,
        "group" , "lab 5" , "col" , "A" , "5678.9 (5.7%)"       ,
    )
    # nolint end
    expect_identical(sample_df_frmted, man_df_combo)
})


test_that("mocks return correctly", {
    #frmt
    frmt_mock <- apply_frmt.frmt(
        frmt_def = frmt("xxx.x"),
        .data = iris,
        value = rlang::quo(mock),
        mock = TRUE
    ) %>%
        dplyr::pull(mock)
    expect_identical(frmt_mock, rep("xxx.x", nrow(iris)))

    # frmt_when
    frmt_when_true <- apply_frmt.frmt_when(
        frmt_when("==100" ~ frmt(""), "==0" ~ "", "TRUE" ~ frmt("(XXX.X%)")),
        .data = iris,
        rlang::sym("value"),
        mock = TRUE
    ) %>%
        dplyr::pull(value)
    expect_identical(frmt_when_true, rep("(XXX.X%)", nrow(iris)))

    frmt_when_no_true <- apply_frmt.frmt_when(
        frmt_when("==100" ~ frmt("Hello"), "==0" ~ ""),
        .data = iris,
        rlang::sym("value"),
        mock = TRUE
    ) %>%
        dplyr::pull(value)
    expect_identical(frmt_when_no_true, rep("Hello", nrow(iris)))

    #frmt_combine
    sample_df <- tibble::tibble(
        group = "group",
        lab = rep(paste("lab", 1:5), 2),
        col = "col",
        y = rep(c("A", "B"), each = 5)
    )

    sample_frmt <- frmt_combine(
        "{A} {B}",
        A = frmt("xxx.x"),
        B = frmt("(X.X%)"),
        missing = "Missing"
    )

    sample_df_frmted <- apply_frmt.frmt_combine(
        frmt_def = sample_frmt,
        .data = sample_df,
        value = rlang::quo(x),
        param = rlang::quo(y),
        column = vars(col),
        label = rlang::quo(lab),
        group = vars(group),
        mock = TRUE
    ) %>%
        dplyr::pull(x)

    expect_identical(sample_df_frmted, rep("xxx.x (X.X%)", 5))
})


test_that("Space in Param", {
    no_ten <- frmt_combine(
        "{LM mean} ({LM stderr})",
        `LM mean` = frmt("xx.x"),
        `LM stderr` = frmt("xx.xx")
    )

    expect_identical(no_ten$expression, "{`LM mean`} ({`LM stderr`})")

    mixed <- frmt_combine(
        "{mean} ({CV %})",
        mean = frmt("xx.x"),
        `CV %` = frmt("xx.xx")
    )

    expect_identical(mixed$expression, "{mean} ({`CV %`})")

    # nolint start: commas_linter
    data <- tibble::tribble(
        ~group             , ~type            , ~label             , ~column     , ~param      , ~value ,
        "baseline"         , "description"    , "Week 12 analysis" , "Placebo"   , "LM mean"   , 79.0   ,
        "baseline"         , "description"    , "Week 12 analysis" , "Placebo"   , "LM stderr" ,  5.0   ,
        "Primary analysis" , "trt comparison" , "Week 12 analysis" , "TRT - PBO" , "LM mean"   , -0.3   ,
        "Primary analysis" , "trt comparison" , "Week 12 analysis" , "TRT - PBO" , "LM stderr" ,  0.4
    )
    # nolint end

    space_combo <- frmt_combine(
        "{`LM mean`} ({`LM stderr`})",
        `LM mean` = frmt("xx.x"),
        `LM stderr` = frmt("xx.xx")
    )

    expect_identical(space_combo$expression, "{`LM mean`} ({`LM stderr`})")

    sample_df_frmted <- apply_frmt.frmt_combine(
        frmt_def = space_combo,
        .data = data,
        value = rlang::quo(value),
        param = rlang::quo(param),
        column = vars(column),
        label = rlang::quo(label),
        group = vars(group, type),
        mock = FALSE
    ) %>%
        dplyr::pull(value)

    expect_identical(sample_df_frmted, c("79.0 ( 5.00)", "-0.3 ( 0.40)"))
})


test_that("frmt_combine only applies when all parameters are in the data", {
    data <- tibble::tibble(
        Group = rep(c("Age (y)", "Sex", "Age (y)", "Sex"), c(3, 3, 6, 12)),
        Label = rep(c("n", "Mean (SD)", "Male", "Female"), c(6, 6, 6, 6)),
        Column = rep(c("Placebo", "Treatment", "Total"), times = 8),
        Param = rep(
            c("n", "mean", "sd", "n", "pct", "n", "pct"),
            c(6, 3, 3, 3, 3, 3, 3)
        ),
        # fmt: skip
        Value = c(
            15, 13, 28, 14, 13, 27, 73.56, 74.231, 71.84, 9.347, 7.234, 8.293,
            8, 7, 15, 8 / 14, 7 / 13, 15 / 27, 6, 6, 12, 6 / 14, 6 / 13, 12 / 27
        )
    ) %>%
        # Note because tfrmt only does rounding we will need to have the
        # percentages multiplied by 100
        dplyr::mutate(
            Value = dplyr::case_when(
                Param == "pct" ~ Value * 100,
                TRUE ~ Value
            ),
            ord1 = dplyr::if_else(Group == "Age (y)", 1, 2),
            ord2 = dplyr::if_else(Label == "n", 1, 2),
            TEMP_row = dplyr::row_number()
        )

    test_combo <- frmt_structure(
        frmt_combine(
            "{n} ({pct}%)",
            n = frmt("XX"),
            pct = frmt("x.x")
        )
    )

    rows_to_use <- fmt_test_data(
        test_combo,
        data,
        group = vars(Group),
        label = rlang::quo(Label),
        param = rlang::quo(Param)
    )
    expected <- data %>%
        dplyr::filter(Label %in% c("Male", "Female")) %>%
        dplyr::pull(TEMP_row)

    expect_identical(rows_to_use, expected)
})

test_that("frmt_combine fills with partially missing values where a column is missing the value", {
    data <- tibble::tibble(
        Group = rep("Age (y)", 6),
        Label = rep("Mean (SD)", 6),
        Column = rep(c("Placebo", "Treatment", "Total"), each = 2),
        Param = rep(c("mean", "sd"), times = 3),
        Value = c(1, 2, 3, 4, 5, 6)
    ) %>%
        .[-1, ] # remove first row - where a "mean" is, but is otherwise complete

    test_combo <- frmt_combine(
        "{mean} {sd}",
        mean = frmt("XX", missing = " -"),
        sd = frmt("(xx)")
    )

    sample_df_frmted <- apply_frmt.frmt_combine(
        frmt_def = test_combo,
        .data = data,
        value = rlang::quo(Value),
        param = rlang::quo(Param),
        column = vars(Column),
        label = rlang::quo(Label),
        group = vars(Group),
        mock = FALSE
    )

    expect_identical(
        sample_df_frmted,
        tibble::tibble(
            Group = rep("Age (y)", 3),
            Label = rep("Mean (SD)", 3),
            Column = c("Placebo", "Total", "Treatment"),
            Param = c("sd", "mean", "mean"),
            Value = c(" - ( 2)", " 5 ( 6)", " 3 ( 4)")
        )
    )
    # Test the NA still comes through when missing isn't provided
    test_combo_na <- frmt_combine(
        "{mean} {sd}",
        mean = frmt("XX"),
        sd = frmt("(xx)")
    )

    sample_df_frmted <- apply_frmt.frmt_combine(
        frmt_def = test_combo_na,
        .data = data,
        value = rlang::quo(Value),
        param = rlang::quo(Param),
        column = vars(Column),
        label = rlang::quo(Label),
        group = vars(Group),
        mock = FALSE
    )

    expect_identical(
        sample_df_frmted,
        tibble::tibble(
            Group = rep("Age (y)", 3),
            Label = rep("Mean (SD)", 3),
            Column = c("Placebo", "Total", "Treatment"),
            Param = c("sd", "mean", "mean"),
            Value = c("NA ( 2)", " 5 ( 6)", " 3 ( 4)")
        )
    )
})

test_that("apply_tfrmt drops ..tfrmt_post_space_row and inserts post space rows", {
    # nolint start: commas_linter
    dat <- tibble::tribble(
        ~grp , ~lbl , ~param , ~column , ~val ,
        "A"  , "n"  , "n"    , "trt1"  ,    1 ,
        "A"  , "n"  , "n"    , "trt2"  ,    2 ,
        "B"  , "n"  , "n"    , "trt1"  ,    3 ,
        "B"  , "n"  , "n"    , "trt2"  ,    4
    )
    # nolint end

    tfrmt_spec <- tfrmt(
        group = grp,
        label = lbl,
        column = column,
        param = param,
        value = val,
        body_plan = body_plan(
            frmt_structure(
                frmt("x")
            )
        ),
        row_grp_plan = row_grp_plan(
            row_grp_structure(
                group_val = ".default",
                element_block = element_block(
                    post_space = " "
                )
            ),
            label_loc = element_row_grp_loc(
                location = "indented"
            )
        ),
        col_plan = col_plan(grp, lbl, trt1, trt2)
    )

    result <- apply_tfrmt(dat, tfrmt_spec, mock = FALSE)

    # ..tfrmt_post_space_row should not appear in final output
    expect_false("..tfrmt_post_space_row" %in% names(result))

    # post-space rows should be present (more rows than input groups x labels)
    expect_gt(nrow(result), 2L)
})

test_that("applying frmt_text", {
    sample_df <- tibble::tibble(x = c("Drug A 10 mg", NA, "Placebo"))

    expect_true(is_frmt(frmt_text()))

    # values pass through unchanged, missing values stay missing by default
    expect_identical(
        apply_frmt(
            frmt_def = frmt_text(),
            .data = sample_df,
            value = rlang::quo(x)
        )$x,
        c("Drug A 10 mg", NA, "Placebo")
    )

    # missing values are replaced
    expect_identical(
        apply_frmt(
            frmt_def = frmt_text(missing = "--"),
            .data = sample_df,
            value = rlang::quo(x)
        )$x,
        c("Drug A 10 mg", "--", "Placebo")
    )

    # numbers are converted to text
    expect_identical(
        apply_frmt(
            frmt_def = frmt_text(),
            .data = tibble::tibble(x = c(1, 2.5)),
            value = rlang::quo(x)
        )$x,
        c("1", "2.5")
    )

    # mocks show the mock text
    expect_identical(
        apply_frmt(
            frmt_def = frmt_text(mock_text = "Treatment"),
            .data = sample_df,
            value = rlang::quo(x),
            mock = TRUE
        )$x,
        rep("Treatment", 3)
    )
})

test_that("numeric frmts format a character value column", {
    sample_df <- tibble::tibble(x = c("1234.5678", "8.9101", NA))

    expect_identical(
        apply_frmt(
            frmt_def = frmt("xxx.x"),
            .data = sample_df,
            value = rlang::quo(x)
        )$x,
        c("1234.6", "  8.9", NA)
    )

    expect_identical(
        apply_frmt(
            frmt_def = frmt_when(">1000" ~ frmt("XXX"), "TRUE" ~ "Low"),
            .data = sample_df[1:2, ],
            value = rlang::quo(x)
        )$x,
        c("1235", "Low")
    )

    # frmt_when compares numerically, not as strings ("9" > "10" as strings)
    expect_identical(
        apply_frmt(
            frmt_def = frmt_when(">5" ~ "High", "TRUE" ~ "Low"),
            .data = tibble::tibble(x = c("9", "10", "2")),
            value = rlang::quo(x)
        )$x,
        c("High", "High", "Low")
    )
})

test_that("numeric frmts warn about text values they can't format", {
    sample_df <- tibble::tibble(x = c("12.34", "Placebo"))

    expect_warning(
        out <- apply_frmt(
            frmt_def = frmt("xx.x", missing = "NE"),
            .data = sample_df,
            value = rlang::quo(x)
        ),
        "Non-numeric values could not be formatted as numbers.*Placebo.*frmt_text"
    )
    expect_identical(out$x, c("12.3", "NE"))
})

test_that("frmt_text and numeric frmts mix in one table", {
    # nolint start: commas_linter
    sample_df <- tibble::tribble(
        ~lbl     , ~col      , ~param , ~value         ,
        "Test 1" , "Group 1" , "grp"  , "Drug A 10 mg" ,
        "Test 1" , "N"       , "N"    , "86"           ,
        "Test 1" , "Est"     , "est"  , "47.6744"      ,
        "Test 2" , "Group 1" , "grp"  , "Placebo"      ,
        "Test 2" , "N"       , "N"    , "84"           ,
        "Test 2" , "Est"     , "est"  , "26.1905"
    )
    # nolint end

    sample_tfrmt <- tfrmt(
        label = lbl,
        column = col,
        param = param,
        value = value,
        body_plan = body_plan(
            frmt_structure(
                group_val = ".default",
                label_val = ".default",
                frmt("xx.x")
            ),
            frmt_structure(
                group_val = ".default",
                label_val = ".default",
                grp = frmt_text()
            ),
            frmt_structure(
                group_val = ".default",
                label_val = ".default",
                N = frmt("xxx")
            )
        )
    )

    result <- apply_tfrmt(sample_df, sample_tfrmt)

    expect_identical(result$`Group 1`, c("Drug A 10 mg", "Placebo"))
    expect_identical(result$N, c(" 86", " 84"))
    expect_identical(result$Est, c("47.7", "26.2"))

    # frmt_text inside frmt_combine
    combine_tfrmt <- tfrmt(
        label = lbl,
        column = col,
        param = param,
        value = value,
        body_plan = body_plan(
            frmt_structure(
                group_val = ".default",
                label_val = ".default",
                frmt_combine(
                    "{grp} (N={N})",
                    grp = frmt_text(),
                    N = frmt("xx")
                )
            )
        )
    )

    combine_result <- sample_df %>%
        dplyr::filter(.data$param != "est") %>%
        dplyr::mutate(col = "Group 1") %>%
        apply_tfrmt(combine_tfrmt)

    expect_identical(
        combine_result$`Group 1`,
        c("Drug A 10 mg (N=86)", "Placebo (N=84)")
    )
})

test_that("frmt_when evaluates string conditions on the text values", {
    # regression: a character value column with string conditions
    expect_identical(
        apply_frmt(
            frmt_def = frmt_when("=='Y'" ~ "Yes", "TRUE" ~ "No"),
            .data = tibble::tibble(x = c("Y", "N", NA)),
            value = rlang::quo(x)
        )$x,
        c("Yes", "No", "No")
    )

    # text and numbers in one column, each handled by its own condition
    expect_no_warning(
        out <- apply_frmt(
            frmt_def = frmt_when(
                "=='NE'" ~ "Not estimable",
                "TRUE" ~ frmt("xx.x")
            ),
            .data = tibble::tibble(x = c("NE", "1.25")),
            value = rlang::quo(x)
        )
    )
    expect_identical(out$x, c("Not estimable", " 1.2"))

    # numeric conditions skip text values without warning
    expect_identical(
        apply_frmt(
            frmt_def = frmt_when(
                "=='NE'" ~ "NE",
                ">=10" ~ frmt("xx"),
                "TRUE" ~ frmt("x.x")
            ),
            .data = tibble::tibble(x = c("NE", "12.3", "1.23")),
            value = rlang::quo(x)
        )$x,
        c("NE", "12", "1.2")
    )
})

test_that("frmt_when passes text values to frmt_text", {
    sample_df <- tibble::tibble(x = c("Drug A", "Placebo", NA))

    expect_identical(
        apply_frmt(
            frmt_def = frmt_when("TRUE" ~ frmt_text(missing = "--")),
            .data = sample_df,
            value = rlang::quo(x)
        )$x,
        c("Drug A", "Placebo", "--")
    )

    expect_identical(
        apply_frmt(
            frmt_def = frmt_when("=='Placebo'" ~ "PBO", "TRUE" ~ frmt_text()),
            .data = sample_df[1:2, ],
            value = rlang::quo(x)
        )$x,
        c("Drug A", "PBO")
    )

    # numeric format still warns about text it is applied to
    expect_warning(
        apply_frmt(
            frmt_def = frmt_when("TRUE" ~ frmt("xx.x")),
            .data = sample_df,
            value = rlang::quo(x)
        ),
        "Non-numeric values could not be formatted as numbers.*Drug A, Placebo"
    )
})

test_that("frmt_text prints and converts to character", {
    expect_identical(format(frmt_text()), "< frmt_text | Mock text: `Text` >")
    expect_output(
        print(frmt_text("--", "Group")),
        "frmt_text | Mock text: `Group`",
        fixed = TRUE
    )

    expect_identical(as.character(frmt_text()), "frmt_text(mock_text = 'Text')")
    expect_identical(
        as.character(frmt_text(missing = "--", mock_text = "Group")),
        "frmt_text(missing = '--', mock_text = 'Group')"
    )
    expect_equal(
        eval(parse(text = as.character(frmt_text(missing = "--")))),
        frmt_text(missing = "--")
    )
})
