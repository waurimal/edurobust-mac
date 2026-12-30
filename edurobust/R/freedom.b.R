# 연구자의 자유도: 선택지를 늘릴 때 '하나라도 유의'의 비율(두 집단 비교, 열 = 모의 연구 한 편)
.fr_p <- function(Y, G, X = NULL, W = NULL) {
    if (is.null(W)) W <- matrix(1, nrow(Y), ncol(Y)); n <- colSums(W); ce <- function(A) A - rep(colSums(A * W) / n, each = nrow(A)); y <- ce(Y); g <- ce(matrix(G, nrow(Y), ncol(Y))); k <- 2
    if (!is.null(X)) { x <- ce(X); xx <- colSums(W * x^2); y <- y - x * rep(colSums(W * x * y) / xx, each = nrow(y)); g <- g - x * rep(colSums(W * x * g) / xx, each = nrow(g)); k <- 3 }
    gg <- colSums(W * g^2); b <- colSums(W * g * y) / gg; r <- colSums(W * (y - g * rep(b, each = nrow(y)))^2); df <- n - k; 2 * stats::pt(-abs(b / sqrt(r / df / gg)), df)
}
.fr_sim <- function(reps, n, add, d, rho, use) {
    N <- n + add; G <- rep(0:1, each = N); first <- rep(c(rep(TRUE, n), rep(FALSE, add)), 2); f <- matrix(stats::rnorm(2 * N * reps), 2 * N); e <- function() sqrt(rho) * f + sqrt(1 - rho) * matrix(stats::rnorm(2 * N * reps), 2 * N) + d * G; Y <- list(e(), e()); Y[[3]] <- (Y[[1]] + Y[[2]]) / 2; X <- matrix(stats::rbinom(2 * N * reps, 1, .5), 2 * N)
    S <- expand.grid(y = if (use[["y"]]) 1:3 else 1, s = if (use[["s"]]) 0:1 else 0, x = if (use[["x"]]) 0:1 else 0, w = if (use[["w"]]) 0:1 else 0)
    P <- vapply(seq_len(nrow(S)), function(i) { q <- if (S$s[i]) rep(TRUE, 2 * N) else first; y <- Y[[S$y[i]]][q, , drop = FALSE]; W <- NULL; if (S$w[i]) { m <- rep(colMeans(y), each = nrow(y)); s <- sqrt(colSums((y - m)^2) / (nrow(y) - 1)); W <- (abs(y - m) <= 2 * rep(s, each = nrow(y))) + 0 }; .fr_p(y, G[q], if (S$x[i]) X[q, , drop = FALSE], W) }, numeric(reps))
    list(S = S, P = matrix(P, reps))
}
freedomClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class("freedomClass", inherit = freedomBase, private = list(
    .run = function() {
        o <- self$options; R <- self$results; use <- c(y = o$u_y, s = o$u_s, x = o$u_x, w = o$u_w); nm <- c(y = "결과 변수 둘 가운데 고르기(평균 포함)", s = paste0("집단마다 ", o$add, "명 더 모아 보기"), x = "성별을 통제해 보기", w = "평균 ± 2 표준편차 밖을 빼 보기"); set.seed(o$seed)
        L <- lapply(seq_len(ceiling(o$reps / 500)), function(i) .fr_sim(min(500, o$reps - 500 * (i - 1)), o$n, o$add, o$d, o$rho, use)); S <- L[[1]]$S; P <- do.call(rbind, lapply(L, `[[`, "P")); base <- c(y = 1, s = 0, x = 0, w = 0)
        rate <- function(on) { q <- rep(TRUE, nrow(S)); for (v in names(use)) if (!v %in% on) q <- q & S[[v]] == base[[v]]; m <- do.call(pmin, as.data.frame(P[, q, drop = FALSE])); c(sum(q), 100 * mean(m < .05), 100 * mean(m < .01)) }
        add <- function(T, k, nm, r) T$addRow(k, list(name = nm, k = r[1], r5 = r[2], r1 = r[3])); r0 <- rate(character()); add(R$one, 0, "정한 대로 한 번만", r0); add(R$cum, 0, "정한 대로 한 번만", r0); on <- character(); Z <- data.frame(name = "한 번만", r = r0[2])
        for (v in names(use)[use]) { add(R$one, v, nm[[v]], rate(v)); on <- c(on, v); r <- rate(on); add(R$cum, v, paste0("+ ", nm[[v]]), r); Z <- rbind(Z, data.frame(name = paste0("+ ", c(y = "결과 변수", s = "더 모으기", x = "성별 통제", w = "이상치")[[v]]), r = r[2])) }
        R$one$setNote("n", paste0("집단마다 ", o$n, "명, 참 효과크기 ", o$d, ", 모의 연구 ", o$reps, "편. 분석을 모두 해 보고 하나라도 유의하면 ‘유의하다’고 보고한 비율(%)이다.")); se <- 100 * sqrt(.25 / o$reps); R$cum$setNote("e", paste0("모의실험의 오차(표준오차)는 많아야 ", .f(se), "%p이다.")); if (o$d != 0) R$cum$setNote("d", "참 효과가 0이 아니므로 이 비율은 1종 오류율이 아니라 검정력이다."); R$cplot$setState(list(Z = Z, d = o$d))
        r <- Z$r[nrow(Z)]; .apa(self, list(list(tab = R$cum, title = "선택지를 더할 때 유의한 결과가 나온 비율")), paste0("참 효과크기가 ", .f(o$d), "인 연구 ", o$reps, "편을 모의로 하였다. 분석을 한 번만 하면 ", .f(r0[2], 1), "%가 유의하였고, 선택지를 모두 써서 ", ncol(P), "가지 분석 가운데 하나라도 유의한 것을 고르면 ", .f(r, 1), "%가 유의하였다."))
    },
    .cplot = function(image, ggtheme, theme, ...) { s <- image$state; if (is.null(s)) return(FALSE); d <- s$Z; d$name <- factor(d$name, levels = d$name)
        p <- ggplot2::ggplot(d, ggplot2::aes(name, r)) + ggplot2::geom_col(fill = "grey45", width = .6) + ggplot2::scale_y_continuous(limits = c(0, max(d$r) * 1.15 + 1), expand = c(0, 0)) + ggplot2::labs(x = "차례로 더한 선택지", y = "하나라도 유의한 비율(%)") + .thm(ggtheme); if (s$d == 0) p <- p + ggplot2::geom_hline(yintercept = 5, linetype = 2); p <- p + ggplot2::geom_label(ggplot2::aes(label = .f(r, 1)), vjust = -.15, fill = "white", label.size = 0, label.padding = ggplot2::unit(.12, "lines")); print(p); TRUE }))
