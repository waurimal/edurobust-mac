# 공통 도우미. jamovi 2.7은 문자열로 만든 식(as.formula)을 막으므로 회귀는 lm(y ~ ., data)로만 쓴다.
.num <- function(x) {
    if (is.character(x)) x <- factor(x)
    if (is.factor(x)) {
        v <- suppressWarnings(as.numeric(levels(x)))
        if (!anyNA(v)) return(v[as.integer(x)])
        if (nlevels(x) > 2 && !is.ordered(x)) return(NULL)
        return(as.integer(x) - 1)
    }
    as.numeric(x)
}
# 처치 변수를 0·1로. 앞의 수준이 비교 집단이다.
.trt <- function(x, name = "처치 변수") {
    lv <- if (is.factor(x)) levels(droplevels(x)) else sort(unique(x[!is.na(x)]))
    if (length(lv) != 2) stop(paste0(name, "에는 값이 두 가지여야 합니다(지금은 ", length(lv), "가지)."), call. = FALSE)
    list(z = as.integer(as.character(x) == as.character(lv[2])), levels = as.character(lv))
}
.esc <- function(x) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", x, fixed = TRUE), fixed = TRUE), fixed = TRUE)
.split <- function(s, sep = ",") { v <- trimws(strsplit(if (is.null(s)) "" else s, sep)[[1]]); v[nzchar(v)] }
.join <- function(v) if (length(v)) paste(v, collapse = ", ") else "없음"
# 첫 열이 관심 변수인 회귀. 추정값·표준오차·t·p·신뢰구간
.reg1 <- function(y, X) {
    d <- data.frame(.y = y, X, check.names = FALSE); names(d) <- c(".y", paste0("x", seq_len(ncol(X))))
    d <- d[stats::complete.cases(d), , drop = FALSE]
    f <- stats::lm(.y ~ ., data = d); s <- summary(f)$coefficients
    if (!"x1" %in% rownames(s)) stop("처치의 효과를 추정할 수 없습니다. 통제변수가 처치와 완전히 겹치는지 확인하세요.", call. = FALSE)
    e <- s["x1", ]; q <- stats::qt(.975, f$df.residual)
    list(est = e[[1]], se = e[[2]], lo = e[[1]] - q * e[[2]], hi = e[[1]] + q * e[[2]], t = e[[3]], p = e[[4]], n = nrow(d))
}
# jamovi는 ggtheme를 테마와 색 척도의 묶음(list)으로 준다. 척도가 회색 구분을 덮지 않도록 테마만 꺼낸다
.thm <- function(g) { if (inherits(g, "theme")) return(g); t <- Filter(function(e) inherits(e, "theme"), g); if (length(t)) Reduce(`+`, t) else ggplot2::theme_classic() }
