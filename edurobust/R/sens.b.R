# 누락변수 민감도 (Cinelli & Hazlett, 2020)와 E-값 (VanderWeele & Ding, 2017)
.sens_adj <- function(e, se, df, rd, ry) { b <- se * sqrt(df) * sqrt(ry * rd / (1 - rd)); est <- sign(e) * (abs(e) - b); s <- se * sqrt((1 - ry) / (1 - rd)) * sqrt(df / (df - 1)); list(est = est, se = s, t = est / s) }
.sens_rv <- function(t, df, q = 1, alpha = NULL) { f <- q * abs(t) / sqrt(df); if (is.null(alpha)) return(.5 * (sqrt(f^4 + 4 * f^2) - f^2)); fc <- abs(stats::qt(alpha / 2, df - 1)) / sqrt(df - 1); g <- f - fc; if (g < 0) return(0); if (f > 1 / fc) return((f^2 - fc^2) / (1 + f^2)); .5 * (sqrt(g^4 + 4 * g^2) - g^2) }
sensClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class("sensClass", inherit = sensBase, private = list(
    .run = function() {
        o <- self$options; R <- self$results; if (is.null(o$dep) || is.null(o$z)) return()
        y <- .num(self$data[[o$dep]]); tz <- .trt(self$data[[o$z]]); z <- tz$z; X <- .covs(self$data, o$covs); ok <- .cc(y, z, X); .lost(R, ok); y <- y[ok]; z <- z[ok]; X <- X[ok, , drop = FALSE]
        r <- .rob(y, cbind(z, X), kind = "OLS"); df <- r$df; pr <- r$t^2 / (r$t^2 + df); rv <- .sens_rv(r$t, df); rva <- .sens_rv(r$t, df, alpha = .05)
        R$main$addRow(1, c(list(name = o$z), r[c("est", "se", "lo", "hi", "t", "df")], list(r2 = 100 * pr, rv = 100 * rv, rva = 100 * rva)))
        R$main$setNote("r", paste0("강건성 값 RV: 재지 못한 혼재변수가 처치와 결과의 남은 분산을 각각 ", .f(100 * rv, 1), "%씩 설명하면 효과가 0이 될 수 있다. 어느 쪽도 이만큼 설명하지 못하는 변수로는 0으로 만들 수 없다. RV(α = .05): 각각 ", .f(100 * rva, 1), "%씩이면 95% 신뢰구간이 0을 포함할 수 있다."))
        ss <- function(M, v) sum(stats::lm.fit(M, v)$residuals^2); pts <- NULL; k <- 0; over <- character()
        for (b in intersect(o$bench, o$covs)) { q <- which(colnames(X) == b | startsWith(colnames(X), paste0(b, " ("))); W <- cbind(1, X[, -q, drop = FALSE]); full <- cbind(1, X)
            rd <- 1 - ss(full, z) / ss(W, z); ry <- 1 - ss(cbind(full, z), y) / ss(cbind(W, z), y); fd <- rd / (1 - rd); fy <- ry / (1 - ry)
            for (m in seq_len(o$kmax)) { a <- m * fd; rz <- m * rd^2 / ((1 - m * rd) * (1 - rd)); if (a >= 1 || rz >= 1 || m * rd >= 1) next; c2 <- ((sqrt(m) + sqrt(rz)) / sqrt(1 - rz))^2 * fy; if (c2 >= 1) { over <- c(over, paste0(b, "의 ", m, "배")); next }; s <- .sens_adj(r$est, r$se, df, a, c2); ci <- .ci(s$est, s$se, df - 1)
                R$bound$addRow(k <- k + 1, list(name = paste0(b, "의 ", m, "배"), rd = 100 * a, ry = 100 * c2, est = ci$est, lo = ci$lo, hi = ci$hi)); pts <- rbind(pts, data.frame(lab = paste0(b, " ", m, "배"), rd = a, ry = c2)) } }
        R$bound$setNote("b", "재지 못한 혼재변수가 기준 변수보다 몇 배 강하다고 할 때의 추정값이다. 다른 통제변수를 뺀 나머지 설명력을 견준다.")
        if (length(over)) R$bound$setNote("o", paste0("결과의 남은 분산을 100% 넘게 설명해야 하므로 있을 수 없어 뺀 경우: ", .join(over), "."))
        sy <- sqrt((stats::var(y[z == 1]) * (sum(z) - 1) + stats::var(y[z == 0]) * (sum(1 - z) - 1)) / (length(y) - 2)); ev <- function(x) { rr <- exp(.91 * abs(x) / sy); rr + sqrt(rr * (rr - 1)) }; near <- if (r$lo > 0) r$lo else if (r$hi < 0) r$hi else NA
        R$eval$addRow(1, list(name = "추정값", d = r$est / sy, e = ev(r$est))); R$eval$addRow(2, list(name = "0에 가까운 신뢰한계", d = if (is.na(near)) 0 else near / sy, e = if (is.na(near)) 1 else ev(near))); R$eval$setNote("e", "연속형 결과의 효과크기 d를 위험비 exp(0.91d)로 바꾼 근사값이다. 혼재변수가 처치와 결과에 모두 이만한 위험비로 관련되어야 효과를 설명해 없앨 수 있다.")
        R$cplot$setState(list(e = r$est, se = r$se, df = df, pts = pts))
        bt <- if (!is.null(pts)) { d <- R$bound$asDF; paste0(" 재지 못한 혼재변수가 ", d$name[nrow(d)], "만큼 강하다면 추정값은 ", .f(d$est[nrow(d)]), "(95% CI [", .f(d$lo[nrow(d)]), ", ", .f(d$hi[nrow(d)]), "])이 된다.") } else ""
        .apa(self, c(list(list(tab = R$main, title = "처치효과와 강건성 값", note = "부분 R²와 RV는 % 단위이다.")), if (!is.null(pts)) list(list(tab = R$bound, title = "기준 변수로 가늠한 누락변수의 영향"))),
            paste0(if (length(o$covs)) paste0(paste(o$covs, collapse = ", "), "을(를) 통제한 "), "처치효과의 추정값은 ", .f(r$est), "이었다(", .cit(r), "). 강건성 값은 ", .f(100 * rv, 1), "%로, 처치와 결과의 남은 분산을 어느 쪽도 이만큼 설명하지 못하는 혼재변수로는 추정값을 0으로 만들 수 없다. 신뢰구간을 기준으로 한 값은 ", .f(100 * rva, 1), "%였다.", bt))
    },
    .cplot = function(image, ggtheme, theme, ...) {
        s <- image$state; if (is.null(s)) return(FALSE); m <- max(.3, if (!is.null(s$pts)) 1.25 * unlist(s$pts[, c("rd", "ry")]) , 1.3 * .sens_rv(s$e / s$se, s$df)); m <- min(m, .95); g <- expand.grid(rd = seq(0, m, length.out = 90), ry = seq(0, m, length.out = 90)); g$v <- .sens_adj(s$e, s$se, s$df, g$rd, g$ry)$est
        br <- pretty(c(-1.2, 1.2) * abs(s$e), 8); br <- br[br != 0]; lb <- do.call(rbind, lapply(c(0, br), function(v) { B <- (abs(s$e) - sign(s$e) * v) / (s$se * sqrt(s$df)); if (B <= 0) return(NULL); u <- (B^2 / 2) * (sqrt(1 + 4 / B^2) - 1); if (u < m) data.frame(rd = u, ry = u, v = v) }))
        p <- ggplot2::ggplot(g, ggplot2::aes(rd, ry)) + ggplot2::geom_contour(ggplot2::aes(z = v), breaks = br, colour = "grey55", linewidth = .4) + ggplot2::geom_contour(ggplot2::aes(z = v), breaks = 0, colour = "black", linewidth = 1.1)
        if (!is.null(lb)) p <- p + ggplot2::geom_label(data = lb, ggplot2::aes(label = .f(v, 1)), size = 3, label.size = 0, label.padding = ggplot2::unit(.1, "lines"))
        if (!is.null(s$pts)) { D <- s$pts; D$v <- sub(" [^ ]*$", "", D$lab); D$v <- factor(D$v, unique(D$v)); D$k <- sub("^.* ", "", D$lab); ff <- tryCatch(.thm(ggtheme)$text$family, error = function(e) NULL)
            p <- p + ggplot2::geom_point(data = D, ggplot2::aes(shape = v), size = 2.8) + ggplot2::scale_shape_manual(values = rep(c(17, 16, 15, 1, 2, 0, 5, 6), length.out = nlevels(D$v)), name = NULL) + ggplot2::geom_text(data = D, ggplot2::aes(label = k), nudge_y = .03 * m, size = 3.4, family = if (is.character(ff) && length(ff) == 1) ff else "") }
        print(p + ggplot2::scale_x_continuous(labels = function(x) paste0(round(100 * x), "%"), limits = c(0, m)) + ggplot2::scale_y_continuous(labels = function(x) paste0(round(100 * x), "%"), limits = c(0, m)) + ggplot2::labs(x = "처치의 남은 분산 가운데 혼재변수가 설명하는 비율", y = "결과의 남은 분산 가운데\n혼재변수가 설명하는 비율") + .thm(ggtheme) + ggplot2::theme(legend.position = "top")); TRUE
    }))
