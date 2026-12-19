library(survival)

test_that("requesting IBS and IPA together preserves scores without copy warnings", {
    d <- data.frame(time = c(1, 2, 3, 4, 5, 6), event = c(1, 0, 1, 1, 0, 1))
    for (times in list(2, c(2, 4))) {
        for (method in c("left", "trapezoidal")) {
            for (se.fit in c(FALSE, TRUE)) {
                score <- function(summary) {
                    Score(list(model = matrix(0.2, nrow(d), length(times))),
                          formula = Surv(time, event) ~ 1, data = d,
                          times = times, metrics = "brier", plots = "none",
                          summary = summary, ibs.method = method,
                          se.fit = se.fit, verbose = FALSE)
                }
                expect_warning(both <- score(c("ibs", "IPA")), NA)
                ibs <- score("ibs")
                ipa <- score("IPA")
                expect_equal(both$Brier$score$IBS, ibs$Brier$score$IBS)
                expect_equal(both$Brier$score$Brier, ibs$Brier$score$Brier)
                expect_equal(both$Brier$score$IPA, ipa$Brier$score$IPA)
                expect_equal(both$IPA$score, ipa$IPA$score)
                expect_false("IBS" %in% names(both$IPA$score))
            }
        }
    }
})
