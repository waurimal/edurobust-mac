multiverseClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class("multiverseClass", inherit = multiverseBase, private = list(
    .run = function() {
        o <- self$options; R <- self$results; if (!length(o$deps) || !length(o$xs)) return(); msg <- character()
        say <- function(...) stop(paste0(...), call. = FALSE)
        du <- unlist(lapply(list(o$deps, o$xs, o$fixed, o$covs, o$cluster), unique)); if (anyDuplicated(du)) say("같은 변수를 두 자리에 넣을 수 없습니다: ", .join(unique(du[duplicated(du)])))
        Y <- lapply(o$deps, function(v) matrix(.num(self$data[[v]]), ncol = 1)); names(Y) <- o$deps
        xl <- list(); X <- lapply(o$xs, function(v) { x <- self$data[[v]]; if (is.factor(x)) { t <- .trt(x, "관심 변수"); xl[[v]] <<- t$levels; matrix(t$z, ncol = 1) } else matrix(as.numeric(x), ncol = 1) }); names(X) <- o$xs
        cv <- c(o$fixed, o$covs); C <- lapply(cv, function(v) { x <- self$data[[v]]; if (is.character(x)) x <- factor(x); if (is.factor(x)) x <- droplevels(x); n <- .num(x); if (is.null(n)) unname(stats::model.matrix(~x, stats::model.frame(~x, na.action = stats::na.pass))[, -1, drop = FALSE]) else matrix(n, ncol = 1) }); names(C) <- cv
        for (v in o$deps) if (!isTRUE(stats::sd(Y[[v]], na.rm = TRUE) > 0)) say("결과 변수의 값이 모두 같습니다: ", v)
        for (v in o$xs) if (!isTRUE(stats::sd(X[[v]], na.rm = TRUE) > 0)) say("관심 변수의 값이 모두 같습니다: ", v)
        cl <- if (is.null(o$cluster)) NULL else as.character(self$data[[o$cluster]])
        if (!is.null(cl)) { b <- is.na(cl); if (any(b)) { msg <- c(msg, paste0("군집 번호가 없는 ", sum(b), "명은 모든 분석에서 뺐다.")); f <- function(a) a[!b, , drop = FALSE]; Y <- lapply(Y, f); X <- lapply(X, f); C <- lapply(C, f); cl <- cl[!b] }; if (length(unique(cl)) < 5) say("군집이 다섯 개 이상 있어야 합니다.") }
        sc <- vapply(names(Y), function(v) if (o$std == "raw") 1 else stats::sd(Y[[v]], na.rm = TRUE), 0); sx <- vapply(names(X), function(v) if (o$std == "both") stats::sd(X[[v]], na.rm = TRUE) else 1, 0)
        if (length(Y) > 1 && o$std == "raw") msg <- c(msg, "결과 변수의 단위가 서로 다르면 추정값을 표준화해야 한 곡선에서 비교할 수 있다.")
        # 갈림길
        OUT <- c(none = "그대로", sd3 = "±3SD 밖 제외", sd25 = "±2.5SD 밖 제외", iqr = "1.5 IQR 밖 제외", wins = "1% 윈저화"); MIS <- c(cc = "모형별 완전 사례", same = "공통 완전 사례", mi = "다중대체"); CL <- c(cr = "군집 강건", ri = "무선절편", fe = "고정효과")
        out <- names(OUT)[c(o$o_none, o$o_sd3, o$o_sd25, o$o_iqr, o$o_wins)]; if (!length(out)) out <- "none"; mis <- names(MIS)[c(o$m_cc, o$m_same, o$m_mi)]; if (!length(mis)) mis <- "cc"; cm <- if (is.null(cl)) "-" else names(CL)[c(o$c_cr, o$c_ri, o$c_fe)]; if (!length(cm)) cm <- "cr"
        if (!anyNA(unlist(c(X, C))) && !identical(mis, "cc")) { mis <- "cc"; msg <- c(msg, "관심 변수와 통제변수에 결측이 없어 결측 처리는 갈림길에서 뺐다.") }
        same <- vapply(out, function(r) all(vapply(Y, function(y) { k <- .mv_keep(y[, 1], r); !any(y[, 1] < k$lim[1] | y[, 1] > k$lim[2], na.rm = TRUE) }, NA)), NA); dup <- setdiff(out[same], if ("none" %in% out) "none" else out[same][1])
        if (length(dup)) { out <- setdiff(out, dup); msg <- c(msg, paste0("해당하는 사람이 없는 이상치 기준은 뺐다: ", .join(OUT[dup]), ".")) }
        ex <- lapply(.split(o$excl, ";"), .split, sep = "[+]"); bad <- setdiff(unlist(ex), o$covs); if (length(bad)) say("함께 넣지 않을 변수가 '넣거나 빼 볼 통제변수'에 없습니다: ", .join(bad))
        if (length(o$covs) > 12 && o$mode == "all") say("모든 조합은 통제변수 12개까지 만들 수 있습니다. 조합 방식을 바꾸거나 변수를 줄이세요.")
        sets <- .mv_sets(o$covs, o$mode, ex); if (!length(sets)) say("남은 통제변수 조합이 없습니다. '함께 넣지 않을 변수'를 확인하세요.")
        S <- expand.grid(set = seq_along(sets), cl = cm, mis = mis, out = out, x = names(X), dep = names(Y), stringsAsFactors = FALSE); tot <- nrow(S)
        big <- which.max(lengths(sets)); main <- which(S$set == big & S$cl == cm[1] & S$mis == mis[1] & S$out == out[1] & S$x == names(X)[1] & S$dep == names(Y)[1])
        if (tot > o$maxspec) { set.seed(o$seed); k <- sort(c(main, sample(setdiff(seq_len(tot), main), o$maxspec - 1))); S <- S[k, ]; main <- match(main, k); msg <- c(msg, paste0("조합이 ", tot, "개여서 ", nrow(S), "개를 무작위로 골라 분석하였다(주 분석은 늘 포함).")) }
        rownames(S) <- NULL; B <- if (o$joint) o$reps else 0
        r <- .mv_run(Y, X, C, o$fixed, sets, S, cl, o$hc, 20, B, o$seed); E <- r$res; k <- sx[S$x] / sc[S$dep]; for (n in c("est", "se", "lo", "hi")) E[[n]] <- E[[n]] * k
        fin <- is.finite(E$est) & is.finite(E$se); if (!any(fin)) say("추정할 수 있는 조합이 없습니다. 관심 변수가 통제변수나 군집과 완전히 겹치는지 확인하세요.")
        if (any(!fin)) msg <- c(msg, paste0("추정할 수 없는 조합 ", sum(!fin), "개는 뺐다(관심 변수나 통제변수가 다른 변수 또는 군집과 완전히 겹침).")); nd <- nrow(unique(signif(E[fin, c("est", "se")], 9)))
        if (nd < sum(fin)) msg <- c(msg, paste0("결과가 똑같은 조합이 있어 서로 다른 결과는 ", nd, "개이다."))
        if ("mi" %in% mis && !is.null(cl)) msg <- c(msg, "다중대체 모형에는 군집 구조를 넣지 않았다.")
        mainok <- fin[main]; if (!mainok) msg <- c(msg, "주 분석을 추정할 수 없어 표시하지 않았다."); S <- S[fin, ]; id <- which(fin); E <- E[fin, ]; mn <- match(main, id)
        sig <- E$p < .05; lab <- function(s) if (length(s)) .join(s) else "없음"
        # 갈림길 표
        Dn <- list(dep = names(Y), x = names(X), out = OUT[out], mis = MIS[mis], cl = if (!is.null(cl)) CL[cm]); Tn <- c(dep = "결과 변수", x = "관심 변수", out = "이상치", mis = "결측 처리", cl = "군집 처리"); a <- 0
        add <- function(nm, op, n) { a <<- a + 1; R$fork$addRow(a, list(d = nm, o = op, n = n)) }
        for (d in names(Dn)) if (length(Dn[[d]])) add(Tn[[d]], .join(Dn[[d]]), length(Dn[[d]])); add("통제변수", if (length(o$covs)) paste0(.join(o$covs), "의 조합") else "바꾸지 않음", length(sets))
        R$fork$addRow("tot", list(d = "모두 곱하면", o = "—", n = tot)); if (length(o$fixed)) R$fork$setNote("f", paste0("항상 넣은 통제변수: ", .join(o$fixed), "."))
        # 요약
        pos <- mean(E$est > 0); put <- function(q, v) { a <<- a + 1; R$summ$addRow(a, list(q = q, v = v)) }
        put("분석한 조합의 수", as.character(nrow(E))); put("추정값의 중앙값", .f(stats::median(E$est), 3)); put("가장 작은 값 ~ 가장 큰 값", paste0(.f(min(E$est), 3), " ~ ", .f(max(E$est), 3))); put("가운데 50%의 범위", paste0(.f(stats::quantile(E$est, .25), 3), " ~ ", .f(stats::quantile(E$est, .75), 3)))
        pc <- function(z) paste0(sum(z), "개 (", .f(100 * mean(z), 1), "%)"); put("양(+)의 추정값", pc(E$est > 0)); put("양(+)이고 p < .05", pc(E$est > 0 & sig)); put("음(−)이고 p < .05", pc(E$est < 0 & sig)); if (mainok) put("주 분석의 추정값", paste0(.f(E$est[mn], 3), " [", .f(E$lo[mn], 3), ", ", .f(E$hi[mn], 3), "]"))
        x1 <- names(X)[1]; un <- c(raw = "원래 단위", y = "결과 변수를 표준편차로 나눈 값", both = "두 변수를 모두 표준화한 값")[[o$std]]; R$summ$setNote("u", paste0("추정값의 단위: ", un, if (!is.null(xl[[x1]])) paste0(", ", xl[[x1]][2], " − ", xl[[x1]][1]), "."))
        if (mainok) R$summ$setNote("m", paste0("주 분석 = 갈림길마다 첫째 선택과 가장 많은 통제변수(", lab(sets[[S$set[mn]]]), ")."))
        R$summ$setNote("s", "조합들은 같은 자료를 쓰므로 서로 독립이 아니다. 유의한 비율을 증거의 세기로 읽지 않는다.")
        # 결정별 영향
        H <- list(); for (d in names(Dn)) if (length(Dn[[d]]) > 1) { lv <- switch(d, dep = names(Y), x = names(X), out = out, mis = mis, cl = cm); H[[Tn[[d]]]] <- factor(unname(Dn[[d]])[match(S[[d]], lv)], levels = unname(Dn[[d]])) }
        for (v in o$covs) { z <- vapply(sets[S$set], function(s) v %in% s, NA); if (any(z) && !all(z)) H[[paste0("통제: ", v)]] <- factor(ifelse(z, "넣음", "뺌"), levels = c("넣음", "뺌")) }
        if (length(H)) { DF <- as.data.frame(unname(H), col.names = paste0("h", seq_along(H))); names(DF) <- paste0("h", seq_along(H)); DF$e <- E$est; hs <- which(vapply(H, function(h) length(unique(h)) > 1, NA)); hn <- paste0("h", hs); tss <- sum((E$est - mean(E$est))^2)
            rss <- function(v) if (length(v)) sum(stats::lm(e ~ ., data = DF[c("e", v)])$residuals^2) else tss; full <- rss(hn); I <- data.frame(j = hs, r2 = vapply(hn, function(h) if (tss < 1e-20) 0 else (rss(setdiff(hn, h)) - full) / tss, 0)); I <- I[order(-I$r2), ]; b <- 0
            for (i in seq_len(nrow(I))) { h <- H[[I$j[i]]]; m <- tapply(E$est, h, mean); m <- m[is.finite(m)]; R$infl$addRow(i, list(d = names(H)[I$j[i]], r2 = 100 * I$r2[i], rng = diff(range(m)), big = names(m)[which.max(m)], small = names(m)[which.min(m)]))
                for (l in levels(h)) { z <- !is.na(h) & h == l; if (any(z)) { b <- b + 1; R$opts$addRow(b, list(d = names(H)[I$j[i]], o = l, n = sum(z), med = stats::median(E$est[z]), mn = min(E$est[z]), mx = max(E$est[z]), sg = 100 * mean(sig[z]))) } } }
            R$infl$setNote("r", "설명 비율 = 추정값의 변동 가운데 그 결정만이 설명하는 비율. 결정끼리 얽힌 몫이 있어 합이 100이 되지 않을 수 있다.") }
        # 조합 목록
        od <- order(E$est); if (o$showlist) { sh <- if (length(od) > o$nshow) unique(od[round(seq(1, length(od), length.out = o$nshow))]) else od
            for (i in seq_along(sh)) { j <- sh[i]; R$spec$addRow(i, list(k = match(j, od), dep = S$dep[j], x = S$x[j], cv = lab(sets[[S$set[j]]]), out = OUT[[S$out[j]]], mis = MIS[[S$mis[j]]], cl = if (is.null(cl)) "—" else CL[[S$cl[j]]], est = E$est[j], se = E$se[j], lo = E$lo[j], hi = E$hi[j], p = E$p[j], n = E$n[j])) }
            if (length(od) > length(sh)) R$spec$setNote("s", paste0("추정값 순서로 늘어놓은 ", length(od), "개 가운데 고른 간격으로 ", length(sh), "개를 보였다.")) }
        # 전체 검정
        J <- NULL; if (B) { J <- .mv_joint(E, sweep(r$eb[, fin, drop = FALSE], 2, k[fin], "*"), r$tb[, fin, drop = FALSE]); if (is.null(J)) msg <- c(msg, "붓스트랩을 계산할 수 없었다.") else {
            nm <- c("추정값의 중앙값(절댓값)", "더 많은 쪽 방향의 유의한 조합 수", "합친 z값(절댓값)"); for (i in 1:3) R$joint$addRow(i, list(s = nm[i], ob = J$obs[i], nu = J$nul[i], p = J$p[i]))
            R$joint$setNote("b", paste0("효과가 없다고 놓고 ", if (is.null(cl)) "사람" else "군집", "을 다시 뽑은 붓스트랩 ", J$B, "번. ‘효과가 없을 때의 95%’는 그때 나온 통계량의 95번째 백분위수이다.")) } }
        if (length(msg)) { R$msg$setContent(paste0("<ul style='max-width:640px;margin:4px 0;padding-left:20px'>", paste0("<li>", .esc(msg), "</li>", collapse = ""), "</ul>")); R$msg$setVisible(TRUE) }
        ax <- c(raw = "추정값", y = "추정값(결과의 표준편차 단위)", both = "표준화 추정값")[[o$std]]
        R$curve$setState(list(E = E[c("est", "lo", "hi", "p")], H = lapply(H, as.character), L = lapply(H, levels), mn = mn, band = J$band, ax = ax)); if (length(H)) R$curve$setSize(680, 330 + 17 * sum(vapply(H, function(h) if (identical(levels(h), c("넣음", "뺌"))) 1L else nlevels(h), 1L)))
        R$dist$setState(list(e = E$est, sig = sig, m = if (mainok) E$est[mn] else NA, ax = ax))
        .apa(self, c(list(list(tab = R$fork, title = "분석의 갈림길과 선택지")), if (length(H)) list(list(tab = R$infl, title = "결정별로 추정값이 달라진 정도")), if (!is.null(J)) list(list(tab = R$joint, title = "명세곡선 전체의 검정"))),
            paste0("정당하다고 본 선택지를 모두 조합하여 ", nrow(E), "개의 분석을 하였다. 추정값의 중앙값은 ", .f(stats::median(E$est)), "이었고 ", .f(min(E$est)), "에서 ", .f(max(E$est)), "까지 분포하였다. 양의 추정값은 ", .f(100 * pos, 1), "%, 5% 수준에서 유의한 양의 추정값은 ", .f(100 * mean(E$est > 0 & sig), 1), "%, 유의한 음의 추정값은 ", .f(100 * mean(E$est < 0 & sig), 1), "%였다.",
                if (length(H)) paste0(" 추정값을 가장 크게 바꾼 결정은 ‘", names(H)[I$j[1]], "’이다."), if (!is.null(J)) paste0(" 효과가 없다고 놓은 붓스트랩(", J$B, "번)과 견주었을 때 중앙값은 ", .pt(J$p[1]), ", 유의한 조합 수는 ", .pt(J$p[2]), "였다."), " 선택지마다 정당한 까닭을 본문이나 부록에 밝힌다."))
    },
    .curve = function(image, ggtheme, theme, ...) {
        s <- image$state; if (is.null(s)) return(FALSE); E <- s$E; od <- order(E$est); n <- nrow(E); d <- E[od, ]; d$i <- seq_len(n); d$s <- factor(ifelse(d$p < .05, "p < .05", "p ≥ .05"), levels = c("p < .05", "p ≥ .05")); sz <- if (n > 300) .7 else if (n > 80) 1.2 else 2
        th <- .thm(ggtheme) + ggplot2::theme(axis.title.x = ggplot2::element_blank(), axis.text.x = ggplot2::element_blank(), axis.ticks.x = ggplot2::element_blank(), axis.line.x = ggplot2::element_blank()); xs <- ggplot2::scale_x_continuous(limits = c(.2, n + .8), expand = c(.01, 0))
        p <- ggplot2::ggplot(d, ggplot2::aes(i, est)) + ggplot2::geom_linerange(ggplot2::aes(ymin = lo, ymax = hi), colour = "grey80", linewidth = if (n > 150) .3 else .6) + ggplot2::geom_hline(yintercept = 0, colour = "grey40", linewidth = .4)
        if (!is.null(s$band) && ncol(s$band) == n) for (j in 1:3) p <- p + ggplot2::geom_line(data = data.frame(i = d$i, est = s$band[j, ]), linetype = if (j == 2) 3 else 2, linewidth = .4)
        p <- p + ggplot2::geom_point(ggplot2::aes(colour = s), size = sz, show.legend = TRUE) + ggplot2::scale_colour_manual(values = c("p < .05" = "black", "p ≥ .05" = "grey58"), drop = FALSE, name = NULL)
        if (is.finite(s$mn)) p <- p + ggplot2::geom_point(data = d[match(s$mn, od), ], shape = 23, size = 4, fill = "white", stroke = 1.1)
        p <- p + xs + ggplot2::labs(y = s$ax) + th + ggplot2::theme(legend.position = "top", legend.margin = ggplot2::margin(0, 0, 0, 0)); if (!length(s$H)) { print(p); return(TRUE) }
        Q <- NULL; lv <- character(); for (h in names(s$H)) { v <- s$H[[h]]; L <- s$L[[h]]; g <- h; if (identical(L, c("넣음", "뺌"))) { L <- sub("^통제: ", "", h); v <- ifelse(v == "넣음", L, NA); g <- "통제변수" }; lv <- c(lv, L); v <- v[od]; Q <- rbind(Q, data.frame(i = d$i, g = g, k = v, s = d$s)[!is.na(v), ]) }
        Q$k <- factor(Q$k, levels = rev(unique(lv))); Q$g <- factor(Q$g, levels = unique(Q$g))
        b <- ggplot2::ggplot(Q, ggplot2::aes(i, k, fill = s)) + ggplot2::geom_tile(width = max(.12, n * .0016), height = .55, linewidth = 0) + ggplot2::scale_fill_manual(values = c("p < .05" = "black", "p ≥ .05" = "grey58"), guide = "none") + ggplot2::facet_grid(g ~ ., scales = "free_y", space = "free_y", switch = "y") + xs + ggplot2::labs(y = NULL) + th +
            ggplot2::theme(strip.placement = "outside", strip.background = ggplot2::element_blank(), strip.text.y.left = ggplot2::element_text(angle = 0, hjust = 1, size = 11), axis.text.y = ggplot2::element_text(size = 10), panel.spacing = grid::unit(4, "pt"), axis.line.y = ggplot2::element_blank(), axis.ticks.y = ggplot2::element_blank())
        # 두 그림의 가로 위치를 맞춘다: 왼쪽 여백은 아래 그림의 글자 폭만큼, 그림판은 같은 폭
        A <- ggplot2::ggplotGrob(p); G <- ggplot2::ggplotGrob(b); pa <- function(g) range(g$layout$l[grepl("^panel", g$layout$name)]); w <- function(g, side) { q <- pa(g); i <- if (side == "l") seq_len(q[1] - 1) else seq(q[2] + 1, length.out = ncol(g) - q[2]); sum(grid::convertWidth(g$widths[i], "in", valueOnly = TRUE)) }
        L <- max(w(A, "l"), w(G, "l")); r <- max(w(A, "r"), w(G, "r")); A <- gtable::gtable_add_cols(A, grid::unit(L - w(A, "l"), "in"), 0); G <- gtable::gtable_add_cols(G, grid::unit(L - w(G, "l"), "in"), 0); A <- gtable::gtable_add_cols(A, grid::unit(r - w(A, "r"), "in")); G <- gtable::gtable_add_cols(G, grid::unit(r - w(G, "r"), "in"))
        grid::grid.newpage(); hb <- 17 * nlevels(Q$k) + 10; grid::pushViewport(grid::viewport(layout = grid::grid.layout(2, 1, heights = grid::unit(c(310, hb), "null")))); for (i in 1:2) { grid::pushViewport(grid::viewport(layout.pos.row = i)); grid::grid.draw(if (i == 1) A else G); grid::popViewport() }; grid::popViewport(); TRUE
    },
    .dist = function(image, ggtheme, theme, ...) {
        s <- image$state; if (is.null(s)) return(FALSE); d <- data.frame(e = s$e, s = factor(ifelse(s$sig, "p < .05", "p ≥ .05"), levels = c("p ≥ .05", "p < .05")))
        p <- ggplot2::ggplot(d, ggplot2::aes(e, fill = s)) + ggplot2::geom_histogram(show.legend = TRUE, bins = max(8, min(40, ceiling(2 * sqrt(nrow(d))))), colour = "white", linewidth = .2) + ggplot2::scale_fill_manual(values = c("p < .05" = "grey25", "p ≥ .05" = "grey70"), drop = FALSE, name = NULL) + ggplot2::geom_vline(xintercept = 0, colour = "grey40")
        if (is.finite(s$m)) p <- p + ggplot2::geom_vline(xintercept = s$m, linetype = 2); print(p + ggplot2::labs(x = paste0(s$ax, if (is.finite(s$m)) " (점선 = 주 분석)"), y = "조합의 수") + .thm(ggtheme) + ggplot2::theme(legend.position = "top")); TRUE
    }))
