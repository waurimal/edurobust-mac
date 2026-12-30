# 방금 만든 모듈로 분석 9개를 모두 돌려 Windows(jamovi 2.7)에서 얻은 값과 견준다 (인자: 모듈 라이브러리, 데이터 폴더, jamovi Contents 폴더 [, dump])
a <- commandArgs(TRUE); app <- a[3]
.libPaths(c(a[1], file.path(app, "Resources/modules/base/R"), file.path(app, "Resources/modules/jmv/R"), .libPaths()))
library(edurobust)
rd <- function(f) read.csv(file.path(a[2], f), fileEncoding = "UTF-8-BOM")
run <- function(cls, d = data.frame(), ...) { x <- get(paste0(cls, "Class"))$new(options = get(paste0(cls, "Options"))$new(...), data = d); x$run(); x$results }
kids <- function(r) if (inherits(r, "Array")) r$items else lapply(r$itemNames, function(n) r$get(n))
vals <- function(r) { o <- NULL; for (it in kids(r)) if (inherits(it, "Table")) o <- c(o, unlist(it$asDF)) else if (inherits(it, c("Group", "Array"))) o <- c(o, vals(it)); o }
B <- rd("reading_program.csv"); S2 <- rd("second_study.csv"); L <- rd("lottery.csv"); N <- rd("coin_program.csv"); CV <- c("pretest", "ses", "motivation", "books", "female")
R <- list(
  chance = function() run("chance"),
  freedom = function() run("freedom"),
  samplesize = function() run("samplesize", delta = .25, ptreat = 40, r2w = .5),
  equiv = function() run("equiv", N, dep = "reading", group = "coin", low = -3, high = 3),
  assume = function() run("assume", B, dep = "reading", z = "program", covs = CV, rel = "pretest"),
  sens = function() run("sens", B, dep = "reading", z = "program", covs = CV, bench = CV[1:3]),
  overturn = function() run("overturn", B, dep = "reading", z = "program", covs = CV),
  ivsens = function() run("ivsens", L, dep = "reading", z = "program", inst = "win", covs = c("pretest", "ses", "female"), bench = c("pretest", "ses")),
  multiverse = function() run("multiverse", S2, deps = "reading", xs = "program", fixed = CV[1:3], covs = CV[4:5], cluster = "school", o_sd3 = TRUE, o_wins = TRUE, m_mi = TRUE, c_ri = TRUE, c_fe = TRUE, joint = TRUE, reps = 1000))
if ("dump" %in% a) { for (n in names(R)) { v <- suppressWarnings(as.numeric(vals(R[[n]]()))); v <- unique(signif(v[is.finite(v) & v != round(v)], 7)); cat(n, ":", paste(v, collapse = " "), "\n") }; quit() }
near <- function(n, y, tol = .0005) {
  t0 <- Sys.time(); v <- tryCatch(suppressMessages(suppressWarnings(as.numeric(vals(R[[n]]())))), error = function(e) { cat("ERR", n, conditionMessage(e), "\n"); NA })
  ok <- all(vapply(y, function(k) any(abs(v - k) < tol, na.rm = TRUE), TRUE))
  cat(n, ok, round(as.numeric(difftime(Sys.time(), t0, units = "secs"))), "s\n"); ok
}
ok <- c(
  chance = near("chance", c(20.78518, 64.04929, 18.33333, .6877602)),
  freedom = near("freedom", c(4.46, 9.22, 23.12)),
  samplesize = near("samplesize", c(.8006538, .08883363)),
  equiv = near("equiv", c(-1.074218, -2.633522, .4850853, .007776252)),
  assume = near("assume", c(3.339049, 2.766409, 2.964719, 3.843919)),
  sens = near("sens", c(3.339049, .6172304, 17.80261, 11.74823)),
  overturn = near("overturn", c(5.409729, 6.604641, .5471507)),
  ivsens = near("ivsens", c(3.434697, 1.459921, 5.386041, 11.2366)),
  multiverse = near("multiverse", c(2.687474, 2.957687, 2.583603, 21.06336)))
cat("SMOKE", paste(names(ok), ok, collapse = " "), if (all(ok)) "SMOKE_OK" else "SMOKE_FAILED", "\n")
