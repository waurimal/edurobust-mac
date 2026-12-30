# EduCausal의 aaa_est.R에서 가져옴
.covs <- function(data, covs) {
    if (!length(covs)) return(matrix(numeric(), nrow(data), 0))
    L <- lapply(covs, function(v) { x <- data[[v]]; n <- .num(x)
        if (!is.null(n)) return(matrix(n, ncol = 1, dimnames = list(NULL, v)))
        lv <- levels(factor(x)); m <- sapply(lv[-1], function(l) as.numeric(as.character(x) == l)); m <- matrix(m, ncol = length(lv) - 1); colnames(m) <- paste0(v, " (", lv[-1], ")"); m })
    do.call(cbind, L)
}
# 첫 열이 관심 변수. kind: OLS, HC2, CR1, CR2(Satterthwaite 자유도)
.rob <- function(y, X, cl = NULL, w = NULL, kind = "HC2", cl2 = NULL) {
    n <- length(y); w0 <- if (is.null(w)) rep(1, n) else w; sw <- sqrt(w0)
    X1 <- cbind(X[, 1], 1, X[, -1, drop = FALSE]); Q <- qr(X1 * sw); keep <- sort(Q$pivot[seq_len(Q$rank)])
    if (!1 %in% keep || Q$rank < 2) stop("처치의 효과를 추정할 수 없습니다. 통제변수가 처치와 완전히 겹치는지 확인하세요.", call. = FALSE)
    Z <- X1[, keep, drop = FALSE] * sw; ys <- y * sw; k <- ncol(Z); M <- solve(crossprod(Z)); b <- drop(M %*% crossprod(Z, ys)); e <- drop(ys - Z %*% b); a <- drop(Z %*% M[, 1]); df <- n - k
    if (kind == "OLS") v <- sum(e^2) / df * M[1, 1]
    if (kind == "HC2") v <- sum(a^2 * e^2 / pmax(1 - rowSums((Z %*% M) * Z), 1e-8))
    if (kind == "CR1") { s <- rowsum(a * e, as.character(cl)); G <- nrow(s); v <- sum(s^2) * G / (G - 1) * (n - 1) / (n - k); df <- G - 1 }
    if (kind == "CR1" && !is.null(cl2)) { # 짝과 학교를 함께 고려한 이중 군집(V1 + V2 - V12)
        h <- function(g) { s <- rowsum(a * e, g); G <- nrow(s); c(sum(s^2) * G / (G - 1) * (n - 1) / (n - k), G) }; v1 <- h(as.character(cl)); v2 <- h(as.character(cl2)); v12 <- h(paste(cl, cl2, sep = "|"))
        v <- v1[1] + v2[1] - v12[1]; if (v <= 0) v <- max(v1[1], v2[1]); df <- min(v1[2], v2[2]) - 1
    }
    if (kind == "CR2") {
        id <- split(seq_len(n), as.character(cl)); G <- length(id)
        A <- lapply(id, function(i) { Zi <- Z[i, , drop = FALSE]; E <- eigen(diag(length(i)) - Zi %*% M %*% t(Zi), symmetric = TRUE); r <- ifelse(E$values > 1e-8, 1 / sqrt(pmax(E$values, 1e-12)), 0); drop(E$vectors %*% (r * crossprod(E$vectors, a[i]))) })
        s <- mapply(function(i, g) sum(g * e[i]), id, A); v <- sum(s^2)
        ZA <- mapply(function(i, g) drop(crossprod(Z[i, , drop = FALSE], g)), id, A); ZA <- matrix(ZA, nrow = k)
        P <- diag(sapply(A, function(g) sum(g^2)), G) - t(ZA) %*% M %*% ZA; df <- sum(diag(P))^2 / sum(P^2)
    }
    .ci(b[[1]], sqrt(v), df, n)
}
.ci <- function(est, se, df = Inf, n = NULL) { q <- stats::qt(.975, df); t <- est / se; list(est = est, se = se, lo = est - q * se, hi = est + q * se, t = t, df = df, p = 2 * stats::pt(-abs(t), df), n = n) }
.wm <- function(x, w) sum(w * x) / sum(w)
.wv <- function(x, w) { m <- .wm(x, w); sum(w * (x - m)^2) / (sum(w) - sum(w^2) / sum(w)) }
# 균형: 표준화 평균차(분모는 가중 전 두 집단의 합동 표준편차), 분산비
.bal <- function(X, z, w = NULL) {
    w <- if (is.null(w)) rep(1, length(z)) else w; a <- z == 1; b <- z == 0
    do.call(rbind, lapply(seq_len(ncol(X)), function(j) { x <- X[, j]; s <- sqrt((stats::var(x[a]) + stats::var(x[b])) / 2); bin <- all(x %in% 0:1)
        m1 <- .wm(x[a], w[a]); m0 <- .wm(x[b], w[b]); data.frame(var = colnames(X)[j], m1, m0, smd = if (s > 0) (m1 - m0) / s else 0, vr = if (bin) NA else .wv(x[a], w[a]) / .wv(x[b], w[b])) }))
}
.ps <- function(X, z) { f <- suppressWarnings(stats::glm.fit(cbind(1, X), z, family = stats::binomial())); if (!f$converged || any(f$fitted.values > 1 - 1e-8 | f$fitted.values < 1e-8)) attr(f$fitted.values, "sep") <- TRUE; f }
# 되풀이 표집: 처치 집단과 비교 집단 안에서 따로 뽑는다
.boot <- function(f, z, reps, seed) { set.seed(seed); a <- which(z == 1); b <- which(z == 0)
    B <- vapply(seq_len(reps), function(i) { r <- tryCatch(f(c(a[sample.int(length(a), replace = TRUE)], b[sample.int(length(b), replace = TRUE)])), error = function(e) NULL); if (is.null(r)) rep(NA_real_, length(f0)) else r }, f0 <- f(seq_along(z)))
    matrix(B, nrow = length(f0)) }
.bootci <- function(est, b, n = NULL) { b <- b[is.finite(b)]; q <- stats::quantile(b, c(.025, .975), names = FALSE); list(est = est, se = stats::sd(b), lo = q[1], hi = q[2], n = n) }
.cc <- function(...) stats::complete.cases(data.frame(..., check.names = FALSE))
.lost <- function(R, ok) if (any(!ok)) .msg(R, paste0("<p>결측이 있는 ", sum(!ok), "명을 빼고 ", sum(ok), "명으로 분석하였다.</p>"))
.msg <- function(R, h) { R$msg$setContent(h); R$msg$setVisible(TRUE) }
.love <- function(B, ggtheme, before = "조정 전", after = "조정 후") {
    B$var <- factor(B$var, levels = B$var[order(abs(B$b))]); d <- rbind(data.frame(var = B$var, s = abs(B$b), k = before), data.frame(var = B$var, s = abs(B$a), k = after)); d$k <- factor(d$k, levels = c(before, after))
    ggplot2::ggplot(d, ggplot2::aes(s, var, shape = k)) + ggplot2::geom_vline(xintercept = .1, linetype = 2, colour = "grey50") + ggplot2::geom_vline(xintercept = 0, colour = "grey70") +
        ggplot2::geom_point(size = 3) + ggplot2::scale_shape_manual(values = c(1, 16)) + ggplot2::labs(x = "표준화 평균차의 절댓값 (점선 = 0.1)", y = NULL, shape = NULL) + .thm(ggtheme) + ggplot2::theme(legend.position = "top")
}
.psplot <- function(ps, z, lab, ggtheme, x = "성향점수") {
    d <- data.frame(ps, g = factor(ifelse(z == 1, lab[2], lab[1]), levels = lab)); h <- graphics::hist(ps, breaks = 24, plot = FALSE)$breaks
    ggplot2::ggplot(d, ggplot2::aes(ps)) + ggplot2::geom_histogram(breaks = h, fill = "grey75", colour = "grey30", linewidth = .3) + ggplot2::facet_wrap(~g, ncol = 1, scales = "free_y") + ggplot2::labs(x = x, y = "인원") + .thm(ggtheme)
}
