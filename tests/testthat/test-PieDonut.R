capture_warning_messages <- function(expr) {
  msgs <- character()
  withCallingHandlers(
    expr,
    warning = function(w) {
      msgs <<- c(msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  msgs
}

test_that("PieDonut does not emit guides(fill = FALSE) deprecation warning", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  old_opt <- options(lifecycle_verbosity = "warning")
  on.exit(options(old_opt), add = TRUE)

  titanic_df <- as.data.frame(Titanic)
  pd <- dplyr::summarise(
    dplyr::group_by(titanic_df, Class, Survived),
    n = sum(Freq),
    .groups = "drop"
  )

  donut_warnings <- capture_warning_messages(
    PieDonut(
      pd,
      ggplot2::aes(Survived, Class, count = n),
      title = "Titanic: Survival by Class"
    )
  )
  expect_false(any(grepl("guides\\(\\).*FALSE", donut_warnings)))

  pie_plot <- NULL
  pie_warnings <- capture_warning_messages({
    pie_plot <- PieDonut(pd, ggplot2::aes(Survived, count = n))
    print(pie_plot)
  })
  expect_s3_class(pie_plot, "ggplot")
  expect_false(any(grepl("guides\\(\\).*FALSE", pie_warnings)))
})
