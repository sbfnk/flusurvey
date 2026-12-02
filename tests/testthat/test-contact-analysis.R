test_that("contact plots use the saved contact population", {
  path <- test_path("..", "..", "analysis", "contacts.R")
  if (!file.exists(path)) skip("Contact analysis is not included")
  expressions <- parse(path)
  saved <- which(vapply(expressions, function(x) {
    is.call(x) && identical(x[[1]], as.name("saveRDS"))
  }, logical(1)))
  expect_length(saved, 1)
  expect_identical(expressions[[saved]][[2]], as.name("contacts"))
  plot_symbols <- all.names(as.call(c(list(as.name("{")),
                                      as.list(expressions[-seq_len(saved)]))))
  expect_true("contacts" %in% plot_symbols)
  expect_false(any(c("dt_contacts", "dt_back_contacts") %in% plot_symbols))
})

test_that("contact extraction retains reports outside the influenza season", {
  path <- test_path("..", "..", "analysis", "contacts.R")
  if (!file.exists(path)) skip("Contact analysis is not included")
  expressions <- parse(path)
  assignment <- expressions[[which(vapply(expressions, function(x) {
    is.call(x) && identical(x[[1]], as.name("<-")) &&
      identical(x[[2]], as.name("dt_back_contacts"))
  }, logical(1)))]]
  call <- assignment[[3]]
  data <- lapply(simulated_data[["2013"]], data.table::copy)
  report <- data[["contact"]][1]
  data[["contact"]] <- data.table::rbindlist(list(report, report, report))
  data[["contact"]][, date := as.Date(c("2013-10-31", "2014-01-15", "2014-04-02"))]
  data[["background"]] <- data[["background"]][global_id == report$global_id]
  data[["background"]][, date := as.Date("2013-10-01")]
  call[[2]] <- quote(list(`2013` = data))
  call[["years"]] <- 2013L
  result <- eval(call)
  expect_equal(sort(result$date), as.Date(c("2013-10-31", "2014-01-15", "2014-04-02")))
})

analysis_extraction <- function(name) {
  path <- test_path("..", "..", "analysis", "contacts.R")
  if (!file.exists(path)) skip("Contact analysis is not included")
  expressions <- parse(path)
  assignment <- expressions[[which(vapply(expressions, function(x) {
    is.call(x) && identical(x[[1]], as.name("<-")) &&
      identical(x[[2]], as.name(name))
  }, logical(1)))]]
  call <- assignment[[3]]
  data <- lapply(simulated_data[["2013"]], data.table::copy)
  call[[2]] <- quote(list(`2013` = data))
  call[["years"]] <- 2013L
  eval(call)
}

test_that("contact and symptom data keep who filled in the report", {
  contacts <- analysis_extraction("dt_back_contacts")
  symptoms <- analysis_extraction("dt_symptoms")
  expect_true("self" %in% colnames(contacts))
  expect_true("self" %in% colnames(symptoms))
  expect_true(any(symptoms$self != "self", na.rm = TRUE))
  ## nothing is filtered on it
  symptom_only <- extract_data(
    list(`2013` = simulated_data[["2013"]]), years = 2013L,
    surveys = "symptom",
    clean = c("unsuccessful.join", "remove.bad.symptom.dates")
  )
  expect_equal(nrow(symptoms), nrow(symptom_only))
})
