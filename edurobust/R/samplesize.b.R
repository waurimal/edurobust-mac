samplesizeClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class("samplesizeClass", inherit = samplesizeBase, private = list(
    .run = function() {
        o <- self$options; R <- self$results; cr <- o$design == "cluster"; P <- o$ptreat / 100; m <- if (cr) o$m else 1
        se <- function(N) if (cr) sqrt((o$icc * (1 - o$r2b) + (1 - o$icc) * (1 - o$r2w) / m) / (P * (1 - P) * N)) else sqrt((1 - o$r2w) / (P * (1 - P) * N))
        pw <- function(N, d) { df <- N - 2; if (df < 1) return(0); q <- stats::qt(1 - o$alpha / 2, df); nc <- d / se(N); suppressWarnings(stats::pt(q, df, nc, lower.tail = FALSE) + stats::pt(-q, df, nc)) }
        d <- o$delta; N <- o$n; u <- if (cr) "군집" else "명"; need <- function(dd) { N <- 4; if (dd == 0) return(NA); while (pw(N, dd) < o$power && N < 2e6) N <- if (N < 5000) N + 1 else ceiling(N * 1.002); N }
        k <- 0; put <- function(q, v) R$tab$addRow(k <<- k + 1, list(q = q, val = v)); mdes <- function(N) stats::uniroot(function(x) pw(N, x) - o$power, c(1e-6, 50))$root
        if (o$solve == "n") { N <- need(d); put(if (cr) "필요한 군집 수(전체)" else "필요한 인원(전체)", N); if (cr) put("필요한 학생 수(전체)", N * m); put("이때의 검정력", pw(N, d)) }
        if (o$solve == "power") put("검정력", pw(N, d)); if (o$solve == "mdes") put("검출할 수 있는 가장 작은 효과크기", d <- mdes(N))
        if (cr) put("설계 효과", 1 + (m - 1) * o$icc); put("효과크기의 표준오차", se(N))
        R$tab$setNote("a", paste0("양측 유의수준 ", o$alpha, ", 처치 비율 ", o$ptreat, "%, ", if (cr) paste0("군집 크기 ", m, ", ICC ", o$icc, ", 공변량의 설명력 R² = 군집 사이 ", o$r2b, "·군집 안 ", o$r2w) else paste0("공변량의 설명력 R² = ", o$r2w), "."))
        i <- 0; for (dd in sort(unique(c(.1, .2, .3, .5, round(d, 3))))) R$grid$addRow(i <- i + 1, list(d = dd, n = need(dd), tot = need(dd) * m))
        hi <- max(1.6 * N, 20); g <- unique(round(seq(4, hi, length.out = 80))); R$pplot$setState(list(D = data.frame(n = g, p = vapply(g, pw, 0, d = d)), N = N, pw = pw(N, d), d = d, x = if (cr) "군집 수(전체)" else "인원(전체)", target = o$power))
        .apa(self, list(list(tab = R$tab, title = "검정력 분석")), if (o$solve == "mdes") paste0(if (cr) paste0("군집 ", N, "개(군집마다 ", m, "명)") else paste0(N, "명"), "으로 검정력 ", o$power, "에서 검출할 수 있는 가장 작은 효과크기는 ", .f(d), "이었다.") else
            paste0("효과크기 ", .f(d), "을 양측 유의수준 ", o$alpha, "에서 검출하는 데 ", if (o$solve == "n") paste0("검정력 ", o$power, "을 얻으려면 ", if (cr) paste0("군집 ", N, "개(학생 ", N * m, "명)") else paste0(N, "명"), "이 필요하였다.") else paste0("필요한 검정력은 ", if (cr) "군집 " else "", N, if (cr) "개" else "명", "일 때 ", .f(pw(N, d)), "이었다."), if (cr) paste0(" 급내상관은 ", o$icc, "로 가정하였다.")))
    },
    .pplot = function(image, ggtheme, theme, ...) {
        s <- image$state; if (is.null(s)) return(FALSE)
        print(ggplot2::ggplot(s$D, ggplot2::aes(n, p)) + ggplot2::geom_hline(yintercept = s$target, linetype = 2, colour = "grey50") + ggplot2::geom_line(linewidth = .9) + ggplot2::annotate("point", x = s$N, y = s$pw, size = 3.2) + ggplot2::scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, .2)) +
            ggplot2::labs(x = s$x, y = "검정력", subtitle = paste0("효과크기 ", .f(s$d))) + .thm(ggtheme)); TRUE
    }))
