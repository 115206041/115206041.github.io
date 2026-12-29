# 任務 B：用 R 重算獨立樣本 t 檢定
#
# 研究問題：支持政府嚴格管理 AI 的人，和支持寬鬆管理的人，對 AI 侵犯個人隱私或組織機密的擔心程度是否不同？
#   H0：兩組的平均擔心分數相等
#   H1：兩組的平均擔心分數不相等（雙尾檢定，顯著水準 0.05）
# 執行：在 R 輸入 source(file.choose())，先選這支程式，再選 JASP 匯出的 CSV。
# 輸出：只有人數、平均、檢定等彙整結果，不會列出任何一筆個別作答。

# 1. 設定 --------------------------------------------------------------------
var_rule  <- "q0046"        # 為了妥善管理 AI，最贊同哪種作法（選項都以「政府應該」開頭）
strict    <- c(3, 4)        # 嚴格：3 稍微嚴格、4 儘量嚴格
loose     <- c(1, 2)        # 寬鬆：1 儘量不管制、2 相對寬鬆
var_worry <- "q0040_0001"   # 侵犯個人隱私或組織機密：1 非常不擔心、2 不擔心、3 擔心、4 非常擔心
var_jasp  <- "reg_group"    # 在 JASP 重新編碼的分組欄，只用來核對分組是否相同

analyze <- function() {
  # 2. 讀取資料 --------------------------------------------------------------
  data_file <- if (interactive()) file.choose() else "survey.csv"
  raw <- read.csv(data_file, colClasses = "character", check.names = FALSE,
                  strip.white = TRUE, fileEncoding = "UTF-8-BOM", na.strings = "")
  if (!all(c(var_rule, var_worry) %in% names(raw))) {
    cat("\n資料裡找不到 ", var_rule, " 或 ", var_worry, "，請確認選到的是問卷的 CSV。\n", sep = "")
    return(invisible())
  }

  # 3. 重新編碼：由 q0046 分成兩組，兩題都有回答的人才納入 -------------------
  rule  <- raw[[var_rule]]
  group <- ifelse(rule %in% strict, "嚴格", ifelse(rule %in% loose, "寬鬆", NA))
  worry <- suppressWarnings(as.numeric(raw[[var_worry]]))
  valid <- !is.na(group) & !is.na(worry)
  g <- factor(group[valid], levels = c("嚴格", "寬鬆"))
  y <- worry[valid]
  if (min(table(g)) < 2) {
    cat("\n至少有一組的有效人數不到 2 人，請檢查 strict 和 loose 的代碼。", var_rule, " 的人數：\n", sep = "")
    print(table(rule, useNA = "ifany"))
    return(invisible())
  }

  # 4. 計算 ------------------------------------------------------------------
  n <- tapply(y, g, length)
  m <- tapply(y, g, mean)
  s <- tapply(y, g, sd)
  student <- t.test(y ~ g, var.equal = TRUE)    # 假設兩組變異數相等（JASP 預設）
  welch   <- t.test(y ~ g, var.equal = FALSE)   # 不假設變異數相等（R 預設）
  d_student <- (m[1] - m[2]) / sqrt(sum((n - 1) * s^2) / (sum(n) - 2))
  d_welch   <- (m[1] - m[2]) / sqrt(mean(s^2))
  # 變異數是否相等：Levene 用平均數，Brown-Forsythe 用中位數
  levene <- anova(lm(abs(y - ave(y, g, FUN = mean)) ~ g))
  bf     <- anova(lm(abs(y - ave(y, g, FUN = median)) ~ g))

  # 5. 輸出彙整結果，並存成 r_results.txt ------------------------------------
  num <- function(x) sprintf("%.3f", x)
  p   <- function(x) ifelse(x < 0.001, "< .001", num(x))
  report <- capture.output({
    cat(R.version.string, "\n\n")
    cat("全部受訪者 ", nrow(raw), " 人，納入分析 ", sum(valid), " 人，排除 ", sum(!valid), " 人\n", sep = "")
    if (var_jasp %in% names(raw)) {
      cat("\nR 的分組和 JASP 的 reg_group 核對（人數）\n")
      print(table("R 分組" = group, "JASP reg_group" = raw[[var_jasp]], useNA = "ifany"))
    }
    cat("\n")
    print(data.frame("組別" = names(n), "人數" = as.vector(n), "平均" = num(m), "標準差" = num(s),
                     "標準誤" = num(s / sqrt(n)), check.names = FALSE), row.names = FALSE)
    counts <- table("擔心分數" = y, "組別" = g)
    cat("\n各分數的人數\n");                  print(counts)
    cat("\n各分數的百分比（每組合計 100%）\n"); print(round(100 * prop.table(counts, 2), 1))

    cat("\n變異數相等檢定\n")
    for (name in c("Levene", "Brown-Forsythe")) {
      a <- if (name == "Levene") levene else bf
      cat(name, "：F(", a$Df[1], ", ", a$Df[2], ") = ", num(a$`F value`[1]),
          "，p ", if (a$`Pr(>F)`[1] < 0.001) "" else "= ", p(a$`Pr(>F)`[1]), "\n", sep = "")
    }
    column <- function(t, d) c(num(t$statistic), num(t$parameter), p(t$p.value), num(m[1] - m[2]),
                               num(t$conf.int[1]), num(t$conf.int[2]), num(d))
    cat("\n獨立樣本 t 檢定（雙尾）\n")
    print(data.frame("項目" = c("t 值", "自由度", "p 值", "平均差（嚴格 - 寬鬆）",
                                "95% 信賴區間下限", "95% 信賴區間上限", "Cohen's d"),
                     Student = column(student, d_student), Welch = column(welch, d_welch),
                     check.names = FALSE), row.names = FALSE, right = FALSE)
  })
  cat(report, sep = "\n")
  writeLines(report, file.path(dirname(data_file), "r_results.txt"))
  cat("\n結果已存成 r_results.txt，和資料檔在同一個資料夾。\n")
}

# 少數電腦的 R 不是用 UTF-8，先切換過來，中文才會正常顯示
if (!l10n_info()[["UTF-8"]])
  for (loc in c("zh_TW.UTF-8", "en_US.UTF-8", "C.UTF-8"))
    if (suppressWarnings(Sys.setlocale("LC_CTYPE", loc)) != "") break

analyze()
