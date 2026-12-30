# 멀티버스 계산. 자료를 단위(학생 또는 군집)별 교차곱 M으로 요약한 뒤, 모든 명세와 붓스트랩을 M으로만 푼다.
# 열의 순서: 1 = 절편, 2 = 관심 변수, 3.. = 통제변수(범주형은 가변수), 마지막 = 결과 변수
.mv_ix <- function(k) { m <- matrix(0L, k, k); m[upper.tri(m, TRUE)] <- seq_len(k * (k + 1) / 2); m[lower.tri(m)] <- t(m)[lower.tri(m)]; m }
.mv_cross <- function(A, u = NULL) {
    k <- ncol(A); ix <- which(upper.tri(diag(k), TRUE), arr.ind = TRUE); M <- A[, ix[, 1], drop = FALSE] * A[, ix[, 2], drop = FALSE]
    if (is.null(u)) M else rowsum(M, u, reorder = TRUE)
}
# 군집 평균을 kap만큼 뺀다. kap = 1이면 고정효과, 0과 1 사이면 무선절편 모형
.mv_shrink <- function(M, k, kap) { ix <- which(upper.tri(diag(k), TRUE), arr.ind = TRUE); p <- .mv_ix(k); s <- M[, p[1, ], drop = FALSE]; M - kap * s[, ix[, 1], drop = FALSE] * s[, ix[, 2], drop = FALSE] / M[, 1] }
.mv_solve <- function(tot, p, v, k) {
    X <- matrix(tot[p[v, v]], length(v)); d <- sqrt(diag(X)); if (any(!is.finite(d)) || any(d <= 0)) return(NULL)
    R <- X / outer(d, d); C <- tryCatch(chol(R), error = function(e) NULL); if (is.null(C) || min(diag(C)) < 1e-5) return(NULL)
    I <- chol2inv(C) / outer(d, d); xy <- tot[p[v, k]]; b <- drop(I %*% xy); list(I = I, b = b, rss = max(0, tot[p[k, k]] - sum(b * xy)), ld = 2 * sum(log(diag(C))) + 2 * sum(log(d)))
}
# 한 명세의 추정. type: ols, hc(이분산 강건), cr(군집 강건), ri(무선절편), fe(고정효과)
.mv_fit <- function(M, k, v, type, theta = NULL) {
    p <- .mv_ix(k); n <- sum(M[, 1]); G <- nrow(M)
    if (type == "fe") { M <- .mv_shrink(M, k, 1); v <- setdiff(v, 1); if (sum(M[, p[2, 2]]) < 1e-8 * n) return(NULL)
        v <- v[colSums(M[, diag(p)[v], drop = FALSE]) > 1e-8 * n] }
    if (type == "ri") {
        nj <- M[, 1]; np <- length(v); f <- function(s) { th <- s^2; r <- .mv_solve(colSums(.mv_shrink(M, k, nj * th / (1 + nj * th))), p, v, k); if (is.null(r)) return(1e300); (n - np) * log(r$rss) + sum(log(1 + nj * th)) + r$ld }
        if (is.null(theta)) { s <- stats::optimize(f, c(0, 1.5), tol = 1e-7); if (s$minimum > 1.45) s <- stats::optimize(f, c(1, 20), tol = 1e-7); theta <- if (f(0) <= s$objective) 0 else s$minimum^2 }
        win <- sum(.mv_shrink(M, k, 1)[, p[2, 2]]) > 1e-8 * n; M <- .mv_shrink(M, k, nj * theta / (1 + nj * theta))
    }
    r <- .mv_solve(colSums(M), p, v, k); if (is.null(r)) return(NULL); np <- length(v); j <- match(2, v)
    df <- switch(type, ols = n - np, hc = n - np, cr = G - 1, fe = n - G - np, ri = if (win) n - G - np + 1 else G - np)
    if (df < 1) return(NULL)
    if (type %in% c("hc", "cr")) { u <- .mv_score(M, p, v, k, r$I[j, ], r$b); adj <- if (type == "hc") n / (n - np) else G / (G - 1) * (n - 1) / (n - np); se <- sqrt(adj * sum(u^2)) }
    else se <- sqrt(r$I[j, j] * r$rss / (if (type == "fe") df else n - np))
    list(est = r$b[j], se = se, df = df, n = n, theta = theta, v = v, M = M, type = type)
}
.mv_coef <- function(p, v, k, a, b) { cf <- numeric(k * (k + 1) / 2); ab <- rowsum(as.vector(outer(a, b)), as.vector(p[v, v])); i <- as.integer(rownames(ab)); cf[i] <- -ab[, 1]; cf[p[v, k]] <- cf[p[v, k]] + a; cf }
.mv_score <- function(M, p, v, k, a, b) drop(M %*% .mv_coef(p, v, k, a, b))
# 단위를 다시 뽑은 붓스트랩. W = 되풀이 × 단위의 뽑힌 횟수. 무선절편 분산비는 원자료의 값으로 고정한다
# 스윕 연산을 되풀이 전체에 한꺼번에 하여 빠르게 푼다(원소마다 길이 B인 벡터)
.mv_boot <- function(fit, k, W) {
    M <- fit$M; p <- .mv_ix(k); v <- fit$v; j <- match(2, v); np <- length(v); r <- np + 1; TT <- W %*% M; B <- nrow(W); id <- p[c(v, k), c(v, k)]; bad <- logical(B)
    A <- array(TT[, id], c(B, r, r)); dg <- vapply(seq_len(np), function(i) A[, i, i], numeric(B)); dim(dg) <- c(B, np)
    for (q in seq_len(np)) { d <- A[, q, q]; bad <- bad | !is.finite(d) | d <= 1e-10 * dg[, q]; d[bad] <- 1; cq <- matrix(A[, , q], B, r); rq <- matrix(A[, q, ], B, r) / d
        for (m in seq_len(r)) if (m != q) A[, , m] <- A[, , m] - cq * rq[, m]
        A[, q, ] <- rq; A[, , q] <- cq / d * -1; A[, q, q] <- 1 / d; for (m in seq_len(r)) if (m != q) A[, q, m] <- rq[, m] }
    b <- matrix(A[, seq_len(np), r], B, np); a <- matrix(A[, j, seq_len(np)], B, np); rss <- pmax(0, A[, r, r]); est <- b[, j]
    N <- if (fit$type %in% c("ri", "fe")) drop(W %*% fit$nj) else TT[, 1]; G <- rowSums(W)
    if (fit$type %in% c("hc", "cr")) { CF <- matrix(0, B, ncol(M)); for (x in seq_len(np)) { for (y in seq_len(np)) { h <- p[v[x], v[y]]; CF[, h] <- CF[, h] - a[, x] * b[, y] }; h <- p[v[x], k]; CF[, h] <- CF[, h] + a[, x] }
        U <- tcrossprod(M, CF); se <- sqrt((if (fit$type == "hc") N / (N - np) else G / (G - 1) * (N - 1) / (N - np)) * colSums(t(W) * U^2)) }
    else se <- sqrt(a[, j] * rss / (N - np - if (fit$type == "fe") G else 0))
    est[bad] <- se[bad] <- NA; list(est = est, se = se)
}
# 다중대체: 예측평균 맞추기(PMM)를 변수마다 차례로 되풀이한다. L = 변수별 행렬(범주형은 가변수 묶음)
.mv_mi <- function(L, m = 20, iter = 5, donors = 5) {
    mis <- lapply(L, function(x) which(!stats::complete.cases(x))); todo <- names(L)[lengths(mis) > 0]; todo <- todo[order(lengths(mis[todo]))]
    lapply(seq_len(m), function(z) {
        D <- L; for (v in todo) { o <- setdiff(seq_len(nrow(L[[v]])), mis[[v]]); D[[v]][mis[[v]], ] <- L[[v]][o[sample.int(length(o), length(mis[[v]]), TRUE)], ] }
        for (it in seq_len(iter)) for (v in todo) {
            X <- cbind(1, do.call(cbind, D[names(D) != v])); q <- qr(X); X <- X[, q$pivot[seq_len(q$rank)], drop = FALSE]; r <- mis[[v]]; o <- setdiff(seq_len(nrow(X)), r); Y <- L[[v]][o, , drop = FALSE]
            XX <- crossprod(X[o, , drop = FALSE]); I <- chol2inv(chol(XX + diag(diag(XX) * 1e-6, ncol(X)))); bh <- I %*% crossprod(X[o, , drop = FALSE], Y); df <- max(1, length(o) - ncol(X))
            s <- sqrt(colSums((Y - X[o, , drop = FALSE] %*% bh)^2) / stats::rchisq(1, df)); bs <- bh + t(chol(I)) %*% matrix(stats::rnorm(length(bh)), nrow(bh)) %*% diag(s, length(s))
            po <- X[o, , drop = FALSE] %*% bh; pm <- X[r, , drop = FALSE] %*% bs
            D[[v]][r, ] <- Y[vapply(seq_along(r), function(i) { d <- 0; for (c in seq_len(ncol(po))) d <- d + (po[, c] - pm[i, c])^2; t <- order(d)[seq_len(min(donors, length(d)))]; t[sample.int(length(t), 1)] }, 1L), ]
        }
        D
    })
}
.mv_pool <- function(F) {
    q <- vapply(F, `[[`, 0, "est"); u <- vapply(F, function(f) f$se^2, 0); m <- length(q); b <- stats::var(q); T <- mean(u) + (1 + 1 / m) * b; dc <- F[[1]]$df; r <- (1 + 1 / m) * b / T
    df <- if (r < 1e-12) dc else { a <- (m - 1) / r^2; ob <- (dc + 1) / (dc + 3) * dc * (1 - r); a * ob / (a + ob) }; list(est = mean(q), se = sqrt(T), df = df)
}
.mv_keep <- function(y, rule) {
    s <- y[is.finite(y)]; z <- function(c) list(lim = mean(s) + c(-1, 1) * c * stats::sd(s), w = FALSE); q <- stats::quantile(s, c(.25, .75), names = FALSE)
    switch(rule, none = list(lim = c(-Inf, Inf), w = FALSE), sd3 = z(3), sd25 = z(2.5), iqr = list(lim = q + c(-1.5, 1.5) * diff(q), w = FALSE), wins = list(lim = stats::quantile(s, c(.01, .99), names = FALSE), w = TRUE))
}
# 통제변수의 조합. excl = 함께 넣지 않을 묶음
.mv_sets <- function(cv, mode, excl = list()) {
    k <- length(cv); if (!k) return(list(character()))
    S <- switch(mode, all = lapply(0:(2^k - 1), function(i) cv[bitwAnd(i, 2^(0:(k - 1))) > 0]), drop1 = c(list(cv), lapply(seq_along(cv), function(i) cv[-i])), step = lapply(0:k, function(i) cv[seq_len(i)]), two = list(character(), cv))
    S <- Filter(function(s) !any(vapply(excl, function(e) all(e %in% s), NA)), S); S[!duplicated(lapply(S, sort))]
}
# spec: data.frame(dep, x, set, out, mis, cl), sets = 통제변수 조합의 목록, Y·X·C = 변수 목록(행렬), u = 군집
.mv_run <- function(Y, X, C, fixed, sets, spec, u = NULL, hc = FALSE, m = 20, B = 0, seed = 1234) {
    set.seed(seed); K <- nrow(spec); res <- data.frame(est = rep(NA_real_, K), se = NA_real_, df = NA_real_, n = NA_integer_); eb <- tb <- if (B) matrix(NA_real_, B, K); nr <- nrow(Y[[1]])
    U <- if (is.null(u)) seq_len(nr) else match(u, unique(u)); nu <- max(U); if (B) { set.seed(seed + 1); W <- t(stats::rmultinom(B, nu, rep(1, nu))) }
    MI <- list(); mi <- function(x) { if (is.null(MI[[x]])) { ok <- rowSums(!is.na(do.call(cbind, Y))) > 0; L <- c(Y, X[x], C); names(L) <- c(paste0("y", seq_along(Y)), "x", if (length(C)) paste0("c", seq_along(C))); L <- lapply(L, function(a) a[ok, , drop = FALSE]); set.seed(seed); MI[[x]] <<- list(ok = which(ok), D = .mv_mi(L, m)) }; MI[[x]] }
    at <- list(); i <- 2; for (v in names(C)) { at[[v]] <- i + seq_len(ncol(C[[v]])); i <- i + ncol(C[[v]]) }; k <- i + 1
    full <- do.call(cbind, C); na <- matrix(vapply(C, function(a) !stats::complete.cases(a), logical(nr)), nr, length(C), dimnames = list(NULL, names(C)))
    allv <- unique(unlist(sets)); cell <- paste(spec$dep, spec$x, spec$out, spec$mis, sep = "\r")
    for (ce in unique(cell)) { q <- which(cell == ce); s1 <- spec[q[1], ]; kp <- .mv_keep(Y[[s1$dep]][, 1], s1$out); y <- Y[[s1$dep]][, 1]; out <- !is.finite(y) | (!kp$w & (y < kp$lim[1] | y > kp$lim[2])); if (kp$w) y <- pmin(pmax(y, kp$lim[1]), kp$lim[2])
        if (s1$mis == "mi") { z <- mi(s1$x); r <- !out[z$ok]; Ms <- lapply(z$D, function(D) { A <- unname(cbind(1, D$x, if (length(C)) do.call(cbind, D[paste0("c", seq_along(C))]), y[z$ok])[r, , drop = FALSE]); .mv_cross(A, U[z$ok][r]) }); grp <- list(list(q = q, Ms = Ms)) }
        else { bx <- out | is.na(X[[s1$x]][, 1]); key <- lapply(q, function(i) { b <- bx; for (a in c(fixed, if (s1$mis == "same") allv else sets[[spec$set[i]]])) b <- b | na[, a]; b }); h <- match(key, unique(key))
            grp <- lapply(unique(h), function(g) { b <- !key[[match(g, h)]]; A <- unname(cbind(1, X[[s1$x]], full, y)[b, , drop = FALSE]); A[is.na(A)] <- 0; list(q = q[h == g], Ms = list(.mv_cross(A, U[b]))) }) }
        for (g in grp) { Mb <- Reduce(`+`, g$Ms) / length(g$Ms); id <- as.integer(rownames(Mb))
            for (i in g$q) { v <- c(1, 2, unlist(at[c(fixed, sets[[spec$set[i]]])], use.names = FALSE)); ty <- if (is.null(u)) if (hc) "hc" else "ols" else spec$cl[i]
                F <- lapply(g$Ms, .mv_fit, k = k, v = v, type = ty); if (any(vapply(F, is.null, NA))) next; f <- if (length(F) > 1) .mv_pool(F) else F[[1]]
                res$est[i] <- f$est; res$se[i] <- f$se; res$df[i] <- f$df; res$n[i] <- as.integer(round(F[[1]]$n))
                if (B) { fb <- if (length(F) > 1) .mv_fit(Mb, k, v, ty, theta = if (ty == "ri") mean(vapply(F, `[[`, 0, "theta"))) else F[[1]]; fb$nj <- Mb[, 1]; bt <- .mv_boot(fb, k, W[, id, drop = FALSE]); eb[, i] <- bt$est - fb$est; tb[, i] <- eb[, i] / (bt$se * f$se / fb$se) } } } }
    res$t <- res$est / res$se; res$p <- 2 * stats::pt(-abs(res$t), res$df); c <- stats::qt(.975, res$df); res$lo <- res$est - c * res$se; res$hi <- res$est + c * res$se
    list(res = res, eb = eb, tb = tb)
}
# 곡선 전체의 검정: 효과가 없다고 놓은 붓스트랩 자료에서 같은 통계량이 관찰값만큼 큰 비율
.mv_joint <- function(res, eb, tb) {
    ok <- is.finite(res$est); e <- res$est[ok]; df <- res$df[ok]; eb <- eb[, ok, drop = FALSE]; tb <- tb[, ok, drop = FALSE]; g <- rowSums(!is.finite(tb)) == 0; eb <- eb[g, , drop = FALSE]; tb <- tb[g, , drop = FALSE]; if (nrow(eb) < 50) return(NULL)
    cr <- stats::qt(.975, df); sg <- function(t) { s <- abs(t) > cr; max(sum(s & t > 0), sum(s & t < 0)) }; zz <- function(t) { z <- stats::qnorm(stats::pt(-abs(t), df, log.p = TRUE), log.p = TRUE); abs(sum(-sign(t) * z)) / sqrt(length(t)) }
    ob <- c(abs(stats::median(e)), sg(res$t[ok]), zz(res$t[ok])); nb <- cbind(apply(eb, 1, function(x) abs(stats::median(x))), apply(tb, 1, sg), apply(tb, 1, zz))
    list(obs = ob, nul = apply(nb, 2, stats::quantile, .95, names = FALSE), p = (1 + colSums(nb >= matrix(ob, nrow(nb), 3, TRUE) - 1e-12)) / (nrow(nb) + 1), B = nrow(nb), band = apply(matrix(apply(eb, 1, sort), ncol(eb)), 1, stats::quantile, c(.025, .5, .975)))
}
