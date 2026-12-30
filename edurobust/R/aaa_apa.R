# 논문용 결과(APA). EduCausal의 aaa_est.R에서 가져옴
.f <- function(x, d = 2) ifelse(is.finite(x), sub("^-", "−", formatC(x + 0, format = "f", digits = d)), "—")
.fp <- function(p) ifelse(!is.finite(p), "—", ifelse(p < .001, "&lt; .001", sub("^0", "", formatC(p, format = "f", digits = 3))))
.pt <- function(p) if (p < .001) "<i>p</i> &lt; .001" else paste0("<i>p</i> = ", .fp(p))
.cit <- function(r, d = 2) paste0("95% CI [", .f(r$lo, d), ", ", .f(r$hi, d), "]")
.dir <- function(r, u = "") paste0(.f(abs(r$est)), u, if (r$est >= 0) " 높았다" else " 낮았다")
.lab <- function(lv) if (identical(lv, c("0", "1"))) c("비교", "처치") else lv
# 숫자 뒤의 조사를 끝소리에 맞춘다(2·4·5·9 = 받침 없음, 1·7·8 = ㄹ 받침)
.josa <- function(t) { t <- gsub("([2459])이었", "\\1였", t); t <- gsub("([2459178])으로", "\\1로", t); gsub("([2459])은 ", "\\1는 ", t) }
.apa <- function(self, tabs, text) {
    if (!isTRUE(self$options$apa)) return(invisible()); text <- .josa(text); td <- "padding:3px 10px;text-align:"; h <- ""
    for (i in seq_along(tabs)) { T <- tabs[[i]]; tb <- T$tab; d <- tb$asDF; cs <- if (is.null(T$cols)) setdiff(names(d), character()) else T$cols; cs <- cs[cs %in% names(d)]
        ci <- all(c("lo", "hi") %in% cs); hd <- character(); bd <- list()
        for (n in cs) { if (n == "hi" && ci) next; x <- d[[n]]; ti <- tb$getColumn(n)$title
            if (n == "lo" && ci) { ti <- "95% CI"; v <- paste0("[", .f(d$lo), ", ", .f(d$hi), "]"); v[!is.finite(d$lo)] <- "—" }
            else if (is.numeric(x)) v <- if (n %in% c("p", "padj")) .fp(x) else if (all(x == round(x), na.rm = TRUE) && !n %in% c("est", "se", "eff", "val", "df")) ifelse(is.na(x), "—", formatC(x, format = "d", big.mark = ",")) else .f(x)
            else { v <- .esc(as.character(x)); v[is.na(v)] <- "—" }; if (ti %in% c("t", "p", "n", "F", "df")) ti <- paste0("<i>", ti, "</i>"); hd <- c(hd, ti); bd[[length(bd) + 1]] <- v }
        al <- function(j) if (j == 1) "left" else "center"
        h <- paste0(h, "<p style='margin:14px 0 2px'><b>표 ", i, "</b></p><p style='margin:0 0 6px'><i>", T$title, "</i></p><table style='border-collapse:collapse;border-top:1.5px solid #000;border-bottom:1.5px solid #000'><tr>",
            paste0("<th style='font-weight:normal;border-bottom:1px solid #000;", td, vapply(seq_along(hd), al, ""), ifelse(nchar(hd) <= 6, ";white-space:nowrap", ";word-break:keep-all"), "'>", hd, "</th>", collapse = ""), "</tr>",
            paste0(vapply(seq_len(nrow(d)), function(r) paste0("<tr>", paste0("<td style='", td, vapply(seq_along(bd), al, ""), vapply(bd, function(v) if (nchar(gsub("&[a-z]+;", "x", v[r])) <= 18) ";white-space:nowrap" else ";word-break:keep-all", ""), "'>", vapply(bd, function(v) v[r], ""), "</td>", collapse = ""), "</tr>"), ""), collapse = ""), "</table>",
            if (!is.null(T$note)) paste0("<p style='margin:4px 0'><i>주.</i> ", T$note, "</p>")) }
    self$results$apaout$setContent(paste0(h, "<p style='margin:14px 0 2px'><b>결과 기술 초안</b></p><p style='max-width:640px;line-height:1.6'>", text, "</p><p style='color:#777'>초안이다. 연구의 맥락과 가정에 맞게 고쳐 쓴다.</p>"))
}
