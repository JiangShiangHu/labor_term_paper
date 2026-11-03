# =============================================================================
# 工作彈性、家庭衝突與幸福感：PSFD 2024 敘述統計與相關分析
# Group 3: EKI
#
# 研究問題：工作彈性（在家工作、可自己決定上下班時間等）跟「家庭衝突」
#           「幸福感」是正相關還是負相關？
#
# 資料：PSFD 2024（華人家庭動態資料庫，RR2024），只有一年，
#       所以本程式只做橫斷面的敘述統計與相關係數，結果都是「相關，不是因果」。
#       所有比例都是「未加權」的樣本比例。
#
# 使用方式：
#   1. 把 PSFD 資料檔放到 DATA_PATH 指定的位置（見「0. 設定」）。
#      資料向 SRDA 申請、有使用授權，請勿上傳到 GitHub（已寫在 .gitignore）。
#   2. 在 RStudio 打開本檔，按右上角 Source（或在 console 執行 source("psfd2024_descriptive.R")）。
#   3. 所有表格會印在 console，並依 section 存成 CSV 到 OUT_DIR（每個 section 一個檔，
#      Excel 可直接開，中文不會亂碼）。
#
# 程式結構（RStudio 右上角的大綱可以直接跳到各區）：
#   0. 設定
#   1. 工具函數
#   2. 讀取資料
#   3. 缺失碼
#   4. 變數建構
#   5. 樣本定義
#   6. 變數分布
#   7. 挑戰一：工作彈性與家庭衝突的資料只涵蓋部分工作者
#   8. 挑戰二：在家工作的人大多是自己做生意，不是遠距上班族
#   9. 挑戰三：不同的工作彈性指標量的是不同東西
#  10. Table 1：在家工作者 vs. 非在家工作者的敘述統計
#  11. Table 2：相關矩陣
#  12. Propensity score matching：在家工作 → 幸福感、家庭衝突（表格 + 圖）
# =============================================================================


# ---- 0. 設定 ----------------------------------------------------------------
# 只需要改這一區。

# 專案根目錄：預設是本檔所在的資料夾，會依序嘗試
#   (1) 用 Rscript 執行時，從命令列參數取得本檔路徑
#   (2) 在 RStudio 按 Source 時，取得目前編輯器中本檔的路徑
#   (3) 都不行就用目前的工作目錄
# 若都不對，直接改成絕對路徑，例如 PROJECT_DIR <- "~/Documents/labor-econ-project"
PROJECT_DIR <- tryCatch({
  file_arg <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if (length(file_arg) == 1) {
    # Rscript 會把路徑中的空白編成 "~+~"，要轉回來
    dirname(normalizePath(gsub("~+~", " ", file_arg, fixed = TRUE)))
  } else if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    p <- rstudioapi::getSourceEditorContext()$path
    if (nzchar(p)) dirname(p) else getwd()
  } else getwd()
}, error = function(e) getwd())

# 資料檔位置（本檔在 First_round/code/，資料在專案根目錄的 data/）
DATA_PATH <- file.path(PROJECT_DIR, "..", "..", "data", "2024_data", "psfd_rr2024_v202603_spss.sav")

# 輸出資料夾（First_round/output/），不存在會自動建立
OUT_DIR <- file.path(PROJECT_DIR, "..", "output")

# 是否把表格存成 CSV（FALSE 就只印在 console）
SAVE_OUTPUT <- TRUE

# 調查年度（民國年），用來算年齡與子女年齡：2024 年 = 民國 113 年
SURVEY_YEAR_ROC <- 113

# 必要套件：缺了會提示安裝指令
# - haven：讀 SPSS .sav，保留 value label（選項文字）
# - dplyr / tidyr：資料整理
# - Hmisc：只用 rcorr() 算相關係數與 p 值（不 library()，以免遮蔽 dplyr 的函數）
pkgs <- c("haven", "dplyr", "tidyr", "Hmisc")
missing_pkgs <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  stop("缺少套件，請先執行：install.packages(c(",
       paste0('"', missing_pkgs, '"', collapse = ", "), "))")
}
suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(tidyr)
})

if (SAVE_OUTPUT) dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)
options(width = 200)  # console 印寬表時不要折行


# ---- 1. 工具函數 ------------------------------------------------------------

# PSFD 的負數全部是特殊碼（見「3. 缺失碼」），一律轉成 NA
clean <- function(x) { x <- as.numeric(x); x[x < 0] <- NA; x }

# 比例 → "12.3%"
pct <- function(x) sprintf("%.1f%%", 100 * x)

# p 值 → 星號：* p<.1, ** p<.05, *** p<.01
stars <- function(p) ifelse(is.na(p), "", ifelse(p < .01, "***",
                     ifelse(p < .05, "**", ifelse(p < .1, "*", ""))))

# 輸出方式：每個 section 存成「一個」CSV。
# - save_table()：印出表格，並先暫存到目前 section 的清單
# - write_section()：在 section 結尾呼叫，把暫存的表格依序寫進同一個 CSV，
#   每張表上面一列是表名，表與表之間空一列；寫完清空清單
# CSV 開頭加 BOM，Excel（特別是 Mac 版）打開中文才不會亂碼。
.section_tables <- list()

save_table <- function(df, title) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  cat("\n==== ", title, " ====\n", sep = "")
  print(df, row.names = FALSE, right = FALSE)
  .section_tables[[length(.section_tables) + 1]] <<- list(title = title, df = df)
  invisible(df)
}

write_section <- function(file) {
  if (SAVE_OUTPUT && length(.section_tables) > 0) {
    lines <- unlist(lapply(.section_tables, function(t) {
      c(paste0('"', t$title, '"'),
        capture.output(write.csv(t$df, row.names = FALSE)),
        "")
    }))
    path <- file.path(OUT_DIR, paste0(file, ".csv"))
    con <- file(path, open = "wb")
    writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)   # UTF-8 BOM
    writeLines(enc2utf8(lines), con, useBytes = TRUE)
    close(con)
  }
  .section_tables <<- list()
}

# 矩陣（例如相關矩陣）轉成第一欄是列名的 data.frame，方便存 CSV
mat_to_df <- function(m, first_col = "變數") {
  out <- data.frame(rownames(m), as.data.frame(m, check.names = FALSE),
                    check.names = FALSE, stringsAsFactors = FALSE)
  names(out)[1] <- first_col
  out
}

# 單題次數表：用 SPSS 的 value label 當選項文字，比例以有效樣本為分母
freq_tab <- function(v) {
  x <- raw[[v]]; xn <- as.numeric(x)
  ok <- xn >= 0 & !is.na(xn)
  lab <- as.character(as_factor(x, levels = "labels"))[ok]
  tb <- table(factor(lab, levels = unique(lab[order(xn[ok])])))
  rbind(data.frame(選項 = names(tb), 人數 = as.integer(tb),
                   比例 = pct(as.numeric(tb) / sum(tb))),
        data.frame(選項 = "合計（有效）", 人數 = sum(tb), 比例 = "100%"))
}

# 多題 Likert 分布：每題一列，各選項的列百分比 + 平均
# vars：原始題號；labels：題目說明；lv：選項文字（依 1, 2, 3... 順序）
likert <- function(vars, labels, lv) {
  out <- lapply(seq_along(vars), function(i) {
    x <- clean(raw[[vars[i]]])
    tb <- table(factor(x, levels = seq_along(lv)))
    c(題目 = labels[i], N = sum(tb),
      setNames(pct(tb / sum(tb)), lv),
      平均 = sprintf("%.2f", mean(x, na.rm = TRUE)))
  })
  as.data.frame(do.call(rbind, out), check.names = FALSE)
}

# 類別變數 → 每個類別一個 0/1 虛擬變數，欄名為「前綴：類別」
add_dummies <- function(df, var, prefix) {
  for (lv in levels(df[[var]])) df[[paste0(prefix, "：", lv)]] <- as.integer(df[[var]] == lv)
  df
}

# 依 group（0/1）分組的敘述統計：
# - 連續變數：平均（標準差），Welch t-test
# - 二元變數（只有 0/1）：比例，卡方檢定
# 差異 = 組 1 − 組 0
desc_by <- function(df, vars, labels, group = "wfh") {
  rows <- lapply(seq_along(vars), function(i) {
    x <- df[[vars[i]]]; g <- df[[group]]
    ok <- !is.na(x) & !is.na(g); x <- x[ok]; g <- g[ok]
    bin <- all(x %in% c(0, 1))
    m1 <- mean(x[g == 1]); m0 <- mean(x[g == 0]); ma <- mean(x)
    if (bin) {
      p <- tryCatch(suppressWarnings(chisq.test(table(g, x))$p.value), error = function(e) NA)
      f <- function(m, s) pct(m)
      diff <- sprintf("%+.1f pp", 100 * (m1 - m0))
    } else {
      p <- tryCatch(t.test(x[g == 1], x[g == 0])$p.value, error = function(e) NA)
      f <- function(m, s) sprintf("%.2f (%.2f)", m, s)
      diff <- sprintf("%+.2f", m1 - m0)
    }
    c(變數 = labels[i],
      全體 = f(ma, sd(x)),
      在家工作 = f(m1, sd(x[g == 1])),
      非在家工作 = f(m0, sd(x[g == 0])),
      差異 = paste0(diff, stars(p)),
      p值 = ifelse(is.na(p), "", sprintf("%.3f", p)),
      `N(在家/非)` = paste0(sum(g == 1), " / ", sum(g == 0)))
  })
  as.data.frame(do.call(rbind, rows), check.names = FALSE)
}

# 相關係數矩陣（Pearson，pairwise deletion）+ 星號，另回傳每格樣本數
cor_star <- function(df, rows, cols, row_lab = rows, col_lab = cols) {
  rc <- Hmisc::rcorr(as.matrix(df[, unique(c(rows, cols))]))
  r <- rc$r[rows, cols, drop = FALSE]; p <- rc$P[rows, cols, drop = FALSE]
  tab <- matrix(paste0(sprintf("%.3f", r), ifelse(is.na(p), "", stars(p))),
                nrow = length(rows), dimnames = list(row_lab, col_lab))
  tab[outer(rows, cols, "==")] <- "1"   # 對角線
  n <- rc$n[rows, cols, drop = FALSE]; dimnames(n) <- list(row_lab, col_lab)
  list(table = tab, n = n)
}


# ---- 2. 讀取資料 ------------------------------------------------------------
# 用 SPSS 檔（.sav）而不是 CSV：.sav 保留每題的題目文字與選項文字（value label），
# 次數表才能直接顯示「1 在住處工作」而不是只有「1」。

if (!file.exists(DATA_PATH)) {
  stop("找不到資料檔：", DATA_PATH,
       "\n請把 psfd_rr2024_v202603_spss.sav 放到該位置，或修改「0. 設定」的 DATA_PATH。")
}
raw <- read_sav(DATA_PATH)
cat("讀入資料：", nrow(raw), "人，", ncol(raw), "個變數\n")


# ---- 3. 缺失碼 --------------------------------------------------------------
# PSFD 的負數都是特殊碼，分析時一律當缺失值（clean() 會處理）：
#   -10 跳答：這題不適用於此人，所以沒被問到（例如沒工作的人不會被問工作題）
#    -9 遺漏    -8 拒答    -6 不知道    -11 不合理值
#   收入題另有 -5、-2、-1
# 「跳答」很多代表這題只問特定的人。

miss_vars <- c(
  c14z01r1 = "在家工作（通勤方式）",
  c19br1   = "每週工時",
  c19d     = "上下班時間決定權",
  c19e     = "工作中離開處理私事的困難度",
  c19cr1   = "在工作場所以外工作的時數",
  c19i01   = "工作→家庭衝突 (1)：上班太累沒力氣照料家",
  c19i02   = "工作→家庭衝突 (2)：工作太多時間難盡家庭責任",
  c19i03   = "家庭→工作衝突 (3)：為照料家裡上班很疲倦",
  c19i04   = "家庭→工作衝突 (4)：家裡事務上班難專心",
  a06      = "快樂程度",
  a09      = "過去一年生活品質",
  c03      = "工作滿意度",
  f17      = "家庭生活滿意度")

lapply(names(miss_vars), function(v) {
  x <- as.numeric(raw[[v]])
  data.frame(變數意義 = miss_vars[[v]], 題號 = v,
             有效樣本 = sum(x >= 0, na.rm = TRUE),
             `-10跳答` = sum(x == -10, na.rm = TRUE),
             `-9遺漏` = sum(x == -9, na.rm = TRUE),
             `-8拒答` = sum(x == -8, na.rm = TRUE),
             `-6不知道` = sum(x == -6, na.rm = TRUE), check.names = FALSE)
}) |> bind_rows() |>
  save_table("主要變數的有效樣本數與缺失碼人數")


write_section("00_missing_codes")


# ---- 4. 變數建構 ------------------------------------------------------------
# 原則：所有變數都轉成「數字越大 = 越有彈性 / 越多衝突 / 越幸福 / 越健康」，
# 原始問卷方向相反的題目做反向編碼（k+1 − 原始值，k 為選項數）。
#
# 【自變數：工作彈性】
#   wfh         在家工作          c14z01r1  通勤方式：1 在住處工作 → 1；
#                                            2 需通勤（時間固定）、3 需通勤（時間不固定）→ 0
#   c19d        上下班時間決定權  c19d      1 老闆決定／2 多少可決定／3 完全可決定（不用轉）
#   leave_easy  容易離開處理私事  c19e      原 1 一點也不困難 … 4 很困難 → 5 − 原始值（反向）
#   hrs_out     場外工作時數      c19cr1    每週在工作場所以外工作的小時數
#   any_out     有沒有場外工作    c19cr1    1 = 時數 > 0
#   hours       每週工時          c19br1    小時數（投影片列為自變數，所以後面不當控制變數）
#
# 【依變數：家庭衝突】原始 1 從未 … 5 總是，越大衝突越多（不用轉）
#   wfc1 / wfc2  工作→家庭衝突：(1) 上班太累沒力氣照料家；(2) 工作太多時間難盡家庭責任
#   fwc3 / fwc4  家庭→工作衝突：(3) 為照料家裡上班很疲倦；(4) 家裡事務上班難專心
#   wfc = (wfc1 + wfc2) / 2   工作→家庭衝突指數（主要的衝突變數）
#   fwc = (fwc3 + fwc4) / 2   家庭→工作衝突指數
#   兩題都有作答才算指數，任一題缺失則指數為 NA。
#
# 【依變數：幸福感】
#   happy   快樂程度          a06  1–7，越大越快樂（不用轉）
#   life    過去一年生活品質  a09  1–7，越大越好（不用轉）
#   jobsat  工作滿意度        c03  原 1 很滿意 … 4 很不滿意 → 5 − 原始值（反向）
#   famsat  家庭生活滿意度    f17  同上（反向）
#
# 【控制變數】
#   female       女性            a01        1 男、2 女 → 女 = 1
#   age          年齡            a02z01     民國出生年 → 113 − 出生年
#   edu          教育程度        b01        1–4 國中以下／5–8 高中職／9–13 專科大學／
#                                           14–15 研究所；97 其他 → NA
#   married      已婚            d02b       02 已婚 = 1，其餘（未婚、分居、離婚、喪偶）= 0
#   nchild       子女數          g02z01     人數（含收養與繼子女）
#   kid_u6       有 6 歲以下子女 g08z01c1–c6 每位子女的民國出生年；取最大者（最小的孩子）
#                                           算年齡，< 6 歲 = 1；沒有子女 = 0
#   live_parent  與父母同住      f15z01、f16z01、f16z02
#                                           f15z01 = 2（沒有和任何人同住）→ 0；
#                                           同住名單有父親或母親 → 1；兩者皆無 → 0
#   emp3         就業類型        c05r1（為誰工作）
#                                  受僱者      = 3 私人、4 公營、6 政府、7 非營利
#                                  自營老闆合夥 = 1 自己一人、2 老闆有雇人、9 合夥
#                                  家屬工作者   = 5 幫家裡支薪、8 幫家裡無薪
#                                  97 其他 → NA
#   employee     受僱者          c05r1      emp3 為受僱者 = 1
#   industry     行業            c07r1      行業代碼歸併 6 大類（見 industry_of()）
#   ln_inc       月收入取 log    c15r1      log(月收入 + 1)；+1 是為了讓收入 0 的人也能取 log。
#                                           不用年收入（k04z02r1），因為缺失較多
#   health       自評健康        a11        原 1 很好 … 5 很不好 → 6 − 原始值（反向）
#   region       居住地區        x05        郵遞區號歸併為北／中／南／東／離島（見 region_of()）；
#                                           國外、港澳、中國大陸、不固定 → NA

# 郵遞區號 → 地區。離島要先判斷，因為連江縣（209–212）的區號夾在新北市中間。
region_of <- function(z) case_when(
  z %in% c(209:212, 880:896)                    ~ "離島",  # 連江、澎湖、金門
  z >= 100 & z <= 349                           ~ "北部",  # 北北基桃竹、宜蘭
  (z >= 350 & z <= 559) | (z >= 630 & z <= 655) ~ "中部",  # 苗栗、台中、彰化、南投、雲林
  (z >= 600 & z <= 625) | (z >= 700 & z <= 947) ~ "南部",  # 嘉義、台南、高雄、屏東
  z >= 950 & z <= 983                           ~ "東部",  # 台東、花蓮
  TRUE ~ NA_character_)

# 行業代碼（中華民國行業標準分類的中類兩碼）→ 6 大類
industry_of <- function(z) case_when(
  z >= 1  & z <= 3  ~ "農林漁牧",
  z >= 5  & z <= 43 ~ "製造營造礦業水電",
  z >= 45 & z <= 56 ~ "批發零售運輸餐飲",
  z >= 58 & z <= 76 ~ "資通金融專業",
  z >= 83 & z <= 88 ~ "公行教育醫療",
  (z >= 77 & z <= 82) | (z >= 90 & z <= 96) ~ "其他服務",
  TRUE ~ NA_character_)

# 最小子女的出生年：子女表最多 6 位，逐位取出生年，再取最大值（越晚出生越小）
by_mat <- sapply(paste0("g08z01c", 1:6), function(v) {
  x <- clean(raw[[v]]); x[x > SURVEY_YEAR_ROC] <- NA; x
})
max_by <- apply(by_mat, 1, function(r) if (all(is.na(r))) NA else max(r, na.rm = TRUE))

commute <- clean(raw$c14z01r1)

d <- tibble(
  id         = as.numeric(raw$x01),
  wfh        = ifelse(is.na(commute), NA, as.integer(commute == 1)),
  c19d       = clean(raw$c19d),
  leave_easy = 5 - clean(raw$c19e),
  hrs_out    = clean(raw$c19cr1),
  hours      = clean(raw$c19br1),
  wfc1 = clean(raw$c19i01), wfc2 = clean(raw$c19i02),
  fwc3 = clean(raw$c19i03), fwc4 = clean(raw$c19i04),
  happy  = clean(raw$a06),
  life   = clean(raw$a09),
  jobsat = 5 - clean(raw$c03),
  famsat = 5 - clean(raw$f17),
  female = as.integer(clean(raw$a01) == 2),
  age    = SURVEY_YEAR_ROC - clean(raw$a02z01),
  b01    = clean(raw$b01),
  married = as.integer(clean(raw$d02b) == 2),
  nchild = clean(raw$g02z01),
  youngest_age = SURVEY_YEAR_ROC - max_by,
  f16_fa = clean(raw$f16z01), f16_mo = clean(raw$f16z02), f15 = clean(raw$f15z01),
  c05 = clean(raw$c05r1),
  # 雇主類型的選項文字（挑戰一、二的表用）；負數碼統一標成缺失
  c05_lab = ifelse(as.numeric(raw$c05r1) < 0, "雇主類型缺失（不知道、遺漏）",
                   as.character(as_factor(raw$c05r1, levels = "labels"))),
  c07 = clean(raw$c07r1),
  inc = clean(raw$c15r1),
  health = 6 - clean(raw$a11),
  x05 = clean(raw$x05)
) |>
  mutate(
    any_out = as.integer(hrs_out > 0),
    wfc = (wfc1 + wfc2) / 2,
    fwc = (fwc3 + fwc4) / 2,
    edu = case_when(b01 <= 4 ~ "國中以下", b01 <= 8 ~ "高中職",
                    b01 <= 13 ~ "專科大學", b01 <= 15 ~ "研究所",
                    TRUE ~ NA_character_),
    edu = factor(edu, levels = c("國中以下", "高中職", "專科大學", "研究所")),
    kid_u6 = case_when(nchild == 0 ~ 0L,
                       !is.na(youngest_age) ~ as.integer(youngest_age < 6),
                       TRUE ~ NA_integer_),
    live_parent = case_when(f15 == 2 ~ 0L,
                            f16_fa == 1 | f16_mo == 1 ~ 1L,
                            f16_fa == 0 & f16_mo == 0 ~ 0L,
                            TRUE ~ NA_integer_),
    emp3 = case_when(c05 %in% c(3, 4, 6, 7) ~ "受僱者",
                     c05 %in% c(1, 2, 9)    ~ "自營老闆合夥",
                     c05 %in% c(5, 8)       ~ "家屬工作者",
                     TRUE ~ NA_character_),
    emp3 = factor(emp3, levels = c("受僱者", "自營老闆合夥", "家屬工作者")),
    employee = as.integer(emp3 == "受僱者"),
    emp3_lab = ifelse(is.na(emp3), "無法歸類（其他或缺失）", as.character(emp3)),
    industry = factor(industry_of(c07)),
    ln_inc = log(inc + 1),
    region = factor(region_of(x05), levels = c("北部", "中部", "南部", "東部", "離島"))
  )


# ---- 5. 樣本定義 ------------------------------------------------------------
# PSFD 有一組問題「只問部分工作者」：上下班時間決定權、工作中離開處理私事的困難度、
# 在工作場所以外工作的時數，以及四題工作與家庭衝突。以下稱為「工作彈性與衝突題」。
# 有沒有被問到這組題目，決定了一個人能不能進入「彈性 → 家庭衝突」的分析，
# 所以分成兩個樣本：
#
#   樣本一（s1）：目前有工作，並回答了「上下班通勤方式」的人（所以知道他是不是在家工作）
#                → 程式判斷：c14z01r1 非缺失
#                → 用來分析：在家工作 → 幸福感
#   樣本二（s2）：樣本一中，同時有被問到並回答「工作彈性與衝突題」的人
#                → 程式判斷：c14z01r1 與 c19d 皆非缺失
#                → 用來分析：所有工作彈性指標 → 家庭衝突與幸福感

d <- d |> mutate(in_s1 = !is.na(wfh),
                 in_s2 = !is.na(wfh) & !is.na(c19d))
s1 <- d |> filter(in_s1)
s2 <- d |> filter(in_s2)

data.frame(
  樣本 = c("全部受訪者", "樣本一：工作者", "樣本二：有工作彈性與衝突資料的工作者"),
  白話定義 = c("2024 年所有受訪者",
              "目前有工作，並回答了上下班通勤方式的人",
              "樣本一中，同時有被問到並回答工作彈性與衝突題的人"),
  人數 = c(nrow(d), nrow(s1), nrow(s2)),
  其中在家工作 = c(NA, sum(s1$wfh), sum(s2$wfh)),
  能分析什麼 = c("—", "在家工作 → 幸福感", "所有工作彈性指標 → 家庭衝突與幸福感")
) |> save_table("兩個分析樣本")


write_section("01_samples")


# ---- 6. 變數分布 ------------------------------------------------------------
# 原始題目的次數與比例（比例以有效樣本為分母）。

# 自變數：工作彈性
freq_tab("c14z01r1") |> save_table("在家工作（通勤方式）：「在住處工作」即在家工作")
freq_tab("c19d")     |> save_table("上下班時間決定權")
freq_tab("c19e")     |> save_table("工作中離開一兩小時處理私事的困難度（原始方向，越大越困難）")

data.frame(
  變數意義 = c("在工作場所以外工作的時數（小時/週）", "每週工時（小時/週）"),
  N = c(sum(!is.na(d$hrs_out)), sum(!is.na(d$hours))),
  平均 = round(c(mean(d$hrs_out, na.rm = TRUE), mean(d$hours, na.rm = TRUE)), 2),
  標準差 = round(c(sd(d$hrs_out, na.rm = TRUE), sd(d$hours, na.rm = TRUE)), 2),
  中位數 = c(median(d$hrs_out, na.rm = TRUE), median(d$hours, na.rm = TRUE)),
  大於0的比例 = c(pct(mean(d$any_out, na.rm = TRUE)), "—")
) |> save_table("場外工作時數與每週工時")

# 依變數：家庭衝突（前兩題是工作干擾家庭，後兩題是家庭干擾工作）
likert(c("c19i01", "c19i02", "c19i03", "c19i04"),
       c("(1) 上班太累沒力氣照料家 [工作→家庭]",
         "(2) 工作太多時間難盡家庭責任 [工作→家庭]",
         "(3) 為照料家裡上班很疲倦 [家庭→工作]",
         "(4) 家裡事務上班難集中精神 [家庭→工作]"),
       c("1從未", "2偶爾", "3有時", "4經常", "5總是")) |>
  save_table("四題家庭衝突的分布（列百分比）")

# 依變數：幸福感
likert(c("a06", "a09"), c("快樂程度", "過去一年生活品質"), as.character(1:7)) |>
  save_table("快樂程度與生活品質（1 最差 … 7 最好，列百分比）")
likert(c("c03", "f17"), c("工作滿意度", "家庭生活滿意度"),
       c("1很滿意", "2還算滿意", "3不太滿意", "4很不滿意")) |>
  save_table("工作與家庭生活滿意度（原始方向，越大越不滿意；分析時已反向）")


write_section("02_distributions")


# ---- 7. 挑戰一：工作彈性與家庭衝突的資料只涵蓋部分工作者 --------------------
# 邏輯鏈：
#   1. 我們最想看「工作彈性 → 家庭衝突」，但工作彈性與家庭衝突是同一組題目，只問部分工作者。
#   2. 受僱者幾乎都有被問到，自營者、老闆、無酬家屬大多沒有 → 樣本二絕大多數是受僱者。
#   3. 所以：用到工作彈性或家庭衝突的結果，只能推論到受僱者，不能推論到所有工作者。
#   4. 而且：在家工作者進入樣本二的人很少 → 拿在家工作去比家庭衝突時，估計不精確、檢定力低。

cat("\n---- 挑戰一：關鍵數字 ----\n")
cat("工作者", nrow(s1), "人，其中", nrow(s2), "人（", pct(nrow(s2) / nrow(s1)), "）進入樣本二\n")
cat("樣本二中受僱者佔", pct(sum(s2$employee == 1, na.rm = TRUE) / nrow(s2)), "\n")
cat("在家工作者", sum(s1$wfh), "人，進入樣本二的只有", sum(s2$wfh), "人\n")

s1 |> filter(!is.na(c05)) |>
  group_by(c05, 雇主類型 = c05_lab) |>
  summarise(工作者人數 = n(), 進入樣本二 = sum(in_s2), 沒有資料 = sum(!in_s2),
            進入比例 = pct(mean(in_s2)), 佔樣本二比例 = pct(sum(in_s2) / nrow(s2)),
            .groups = "drop") |>
  select(-c05) |>
  save_table("挑戰一：各雇主類型進入樣本二的比例")

s1 |> filter(!is.na(emp3)) |>
  group_by(就業類型 = emp3) |>
  summarise(工作者人數 = n(), 進入樣本二 = sum(in_s2), 進入比例 = pct(mean(in_s2)),
            佔樣本二比例 = pct(sum(in_s2) / nrow(s2))) |>
  save_table("挑戰一：歸併成三種就業類型")

s1 |> group_by(是否在家工作 = ifelse(wfh == 1, "在家工作", "非在家工作")) |>
  summarise(工作者人數 = n(), 有家庭衝突資料 = sum(!is.na(wfc)), 比例 = pct(mean(!is.na(wfc)))) |>
  save_table("挑戰一：在家工作者有多少人有家庭衝突資料")


write_section("03_challenge1")


# ---- 8. 挑戰二：在家工作的人大多是自己做生意，不是遠距上班族 ------------------
# 邏輯鏈：
#   1. 我們想研究的「彈性工作」是「公司允許員工在家工作」這種安排。
#   2. 但資料裡在家工作的人，大多是自營／老闆／合夥或家屬工作者，受僱者只佔少數。
#   3. 換個方向看：受僱者在家工作的比例極低，自營者高很多；
#      但大多數自營者仍然需要通勤（兩個方向的比例並不矛盾，因為受僱者人數多很多）。
#   4. 自營者和受僱者本來就在很多方面不同（工時自主、收入結構、工作滿意度）。
#   5. 所以：直接比較「在家 vs. 非在家」，看到的差異很可能是「自營 vs. 受僱」的差異，
#      不是在家工作本身的效果 → 遺漏變數偏誤。
#   6. 對策：控制就業類型，或只用受僱者重做（Table 1b、Table 2a'）。
#      結果若在受僱者中消失，代表原本的相關主要來自就業類型。
#   注意：自營者大多沒有衝突資料（挑戰一），所以樣本二裡在家工作者的組成跟樣本一不同。

n_wfh    <- sum(s1$wfh)
n_wfh_s2 <- sum(s2$wfh)
self     <- filter(s1, emp3 == "自營老闆合夥")
cat("\n---- 挑戰二：關鍵數字 ----\n")
cat("在家工作者中受僱者佔", pct(sum(s1$wfh[s1$emp3 %in% "受僱者"]) / n_wfh),
    "（樣本二中佔", pct(sum(s2$wfh[s2$emp3 %in% "受僱者"]) / n_wfh_s2), "）\n")
cat("受僱者在家工作比例", pct(mean(s1$wfh[s1$emp3 %in% "受僱者"])),
    "；自營老闆合夥在家工作比例", pct(mean(self$wfh)),
    "（", pct(1 - mean(self$wfh)), "仍需通勤）\n")

s1 |> group_by(c05, 雇主類型 = c05_lab) |>
  summarise(工作者人數 = n(), 在家工作人數 = sum(wfh),
            類型內在家工作比例 = pct(mean(wfh)),
            佔全部在家工作者 = pct(sum(wfh) / n_wfh),
            在家且在樣本二 = sum(wfh == 1 & in_s2),
            佔樣本二在家工作者 = pct(sum(wfh == 1 & in_s2) / n_wfh_s2),
            .groups = "drop") |>
  arrange(c05) |> select(-c05) |>
  save_table("挑戰二：各雇主類型的在家工作情形")

s1 |> group_by(就業類型 = emp3_lab) |>
  summarise(工作者人數 = n(), 在家工作人數 = sum(wfh),
            類型內在家工作比例 = pct(mean(wfh)),
            佔全部在家工作者 = pct(sum(wfh) / n_wfh),
            在家且在樣本二 = sum(wfh == 1 & in_s2),
            佔樣本二在家工作者 = pct(sum(wfh == 1 & in_s2) / n_wfh_s2)) |>
  save_table("挑戰二：歸併成三種就業類型")


write_section("04_challenge2")


# ---- 9. 挑戰三：不同的工作彈性指標量的是不同東西 ------------------------------
# 邏輯鏈：
#   1. 四個指標都可以代表「工作彈性」：在家工作、上下班時間決定權、
#      容易離開處理私事、在工作場所以外工作的時數。
#   2. 如果量的是同一件事，彼此應高度相關；實際上相關都很低。
#   3. 如果「在家工作」等於「遠距工作」，在家工作者應該幾乎都有場外工時；
#      但多數在家工作者的場外工時是 0，跟非在家工作者差不多。
#      可能的原因（推測）：在家開店、做生意的人把住處當成「工作現場」。
#      → 「在家工作」和「遠距工作」在這份資料裡是不同的概念。
#   4. 所以：不能拿一個指標代表全部，也不適合合併成單一指數；結論可能因指標而不同，
#      報告時要分開呈現。

flex <- d |> select(在家工作 = wfh, 上下班時間決定權 = c19d,
                    容易離開處理私事 = leave_easy, 場外工時 = hrs_out)
rc <- Hmisc::rcorr(as.matrix(flex))
round(rc$r, 3) |> mat_to_df() |>
  save_table("挑戰三：工作彈性指標之間的相關係數（pairwise）")
rc$n |> mat_to_df() |>
  save_table("挑戰三：上表每一格的樣本數")

s2 |> filter(!is.na(hrs_out)) |>
  group_by(是否在家工作 = ifelse(wfh == 1, "在家工作", "非在家工作")) |>
  summarise(人數 = n(), 場外工時為0的比例 = pct(mean(hrs_out == 0)),
            場外工時平均 = round(mean(hrs_out), 2), 場外工時中位數 = median(hrs_out)) |>
  save_table("挑戰三：在家工作者 vs. 非在家工作者的場外工時（樣本二）")

s2 |> count(是否在家工作 = ifelse(wfh == 1, "在家工作", "非在家工作"), c19d) |>
  group_by(是否在家工作) |> mutate(比例 = pct(n / sum(n))) |> select(-n) |>
  pivot_wider(names_from = c19d, values_from = 比例) |>
  rename(老闆決定 = `1`, 多少可決定 = `2`, 完全可決定 = `3`) |>
  save_table("挑戰三：在家工作者 vs. 非在家工作者的上下班時間決定權（樣本二，列百分比）")


write_section("05_challenge3")


# ---- 10. Table 1：在家工作者 vs. 非在家工作者的敘述統計 -------------------------
# - 連續變數：平均（標準差），Welch t-test；二元變數：比例，卡方檢定。
# - 類別變數（教育、就業類型、行業、地區）拆成各類別的虛擬變數逐列呈現。
# - 差異 = 在家工作 − 非在家工作；* p<.1, ** p<.05, *** p<.01。
# - [X] 自變數、[Y] 依變數，其餘是控制變數。
# - 工作彈性與家庭衝突的變數只有樣本二的人有資料，所以那幾列的 N 比較小。

t1_vars <- c("c19d", "leave_easy", "hrs_out", "any_out", "hours",
             "wfc", "fwc", "wfc1", "wfc2", "fwc3", "fwc4", "happy", "life", "jobsat", "famsat",
             "female", "age", "married", "nchild", "kid_u6", "live_parent", "ln_inc", "health")
t1_labels <- c(
  "[X] 上下班時間決定權 (1–3)", "[X] 容易離開處理私事 (1–4)", "[X] 場外工時（小時/週）",
  "[X] 有在場外工作", "[X] 每週工時",
  "[Y] 工作→家庭衝突指數 (1–5)", "[Y] 家庭→工作衝突指數 (1–5)",
  "[Y]  (1) 上班太累", "[Y]  (2) 工作時間太多", "[Y]  (3) 照料家裡很累", "[Y]  (4) 家事難專心",
  "[Y] 快樂程度 (1–7)", "[Y] 生活品質 (1–7)", "[Y] 工作滿意度 (1–4)", "[Y] 家庭生活滿意度 (1–4)",
  "女性", "年齡", "已婚", "子女數", "有6歲以下子女", "與父母同住", "ln(月收入+1)", "自評健康 (1–5)")

make_t1 <- function(df) {
  df2 <- df |> add_dummies("edu", "教育") |> add_dummies("emp3", "就業類型") |>
    add_dummies("industry", "行業") |> add_dummies("region", "地區")
  cat_vars <- grep("^(教育|就業類型|行業|地區)：", names(df2), value = TRUE)
  desc_by(df2, c(t1_vars, cat_vars), c(t1_labels, cat_vars))
}

# Table 1a：全部工作者（樣本一）
make_t1(s1) |>
  save_table("Table 1a：全部工作者，依是否在家工作分組")

# Table 1b：只看受僱者。挑戰二指出在家工作者多半是自營者，
# 這張表看在家 vs. 非在家的差異在受僱者中是否還在。
make_t1(filter(s1, employee == 1)) |>
  save_table("Table 1b：只看受僱者，依是否在家工作分組")


write_section("06_table1")


# ---- 11. Table 2：相關矩陣 --------------------------------------------------
# - Pearson 相關係數，pairwise deletion（每一格用兩個變數都有資料的人）。
# - 在家工作是 0/1，它與其他變數的相關即點二系列相關。
# - * p<.1, ** p<.05, *** p<.01。

x_vars <- c("wfh", "c19d", "leave_easy", "hrs_out", "hours")
x_lab  <- c("在家工作", "上下班時間決定權", "容易離開處理私事", "場外工時", "每週工時")
y_vars <- c("wfc", "fwc", "wfc1", "wfc2", "happy", "life", "jobsat", "famsat")
y_lab  <- c("工作→家庭衝突", "家庭→工作衝突", "(1)上班太累", "(2)工作時間太多",
            "快樂", "生活品質", "工作滿意", "家庭滿意")
c_vars <- c("female", "age", "married", "nchild", "kid_u6", "live_parent", "employee", "ln_inc", "health")
c_lab  <- c("女性", "年齡", "已婚", "子女數", "有6歲以下子女", "與父母同住", "受僱者", "ln月收入", "自評健康")

# Table 2a：工作彈性 × 家庭衝突、幸福感（核心）
# 怎麼讀：衝突欄係數為負 → 彈性越高衝突越少；幸福感欄為正 → 彈性越高越幸福。
t2a <- cor_star(d, x_vars, y_vars, x_lab, y_lab)
mat_to_df(t2a$table) |> save_table("Table 2a：工作彈性 × 家庭衝突、幸福感（全部樣本）")
mat_to_df(t2a$n)     |> save_table("Table 2a 每一格的樣本數")

# Table 2a'：只看受僱者（對應挑戰二），與 2a 比較在家工作的相關是否還在
cor_star(filter(d, employee == 1), x_vars, y_vars, x_lab, y_lab)$table |> mat_to_df() |>
  save_table("Table 2a'：工作彈性 × 家庭衝突、幸福感（只看受僱者）")

# Table 2b：依變數之間（家庭衝突與幸福感預期為負相關）
cor_star(d, y_vars, y_vars, y_lab, y_lab)$table |> mat_to_df() |>
  save_table("Table 2b：家庭衝突與幸福感之間的相關係數")

# Table 2b'：工作→家庭衝突指數與各幸福感指標的相關，分在家工作者與非在家工作者
grp_cor <- function(df) {
  sapply(c("happy", "life", "jobsat", "famsat"), function(y) {
    ok <- !is.na(df$wfc) & !is.na(df[[y]])
    ct <- cor.test(df$wfc[ok], df[[y]][ok])
    paste0(sprintf("%.3f", ct$estimate), stars(ct$p.value), " (N=", sum(ok), ")")
  })
}
rbind(在家工作 = grp_cor(filter(s1, wfh == 1)),
      非在家工作 = grp_cor(filter(s1, wfh == 0))) |>
  `colnames<-`(c("快樂", "生活品質", "工作滿意", "家庭滿意")) |>
  mat_to_df("組別") |>
  save_table("Table 2b'：工作→家庭衝突指數與幸福感的相關，依是否在家工作分組")

# Table 2c：控制變數 × 工作彈性、家庭衝突、幸福感
# 怎麼讀：某控制變數若「同時」與工作彈性、以及家庭衝突或幸福感顯著相關，
# 就是潛在的混淆因子，之後迴歸一定要控制（例如「受僱者」與「在家工作」，見挑戰二）。
cor_star(d, c_vars, c(x_vars, y_vars), c_lab, c(x_lab, y_lab))$table |> mat_to_df() |>
  save_table("Table 2c：控制變數 × 工作彈性、家庭衝突、幸福感")

write_section("07_table2")


# ---- 12. Propensity score matching：在家工作 → 幸福感、家庭衝突 ----------------
# 為什麼要做：Table 1a 顯示在家工作者與非在家工作者本來就差很多（年齡、婚姻、子女、
#   地區……），直接比較 Y 的差異混了這些背景差異。PSM 幫每個在家工作者找一個
#   「背景條件很像、但沒有在家工作」的人當對照，再比較兩組的 Y。
#
# 步驟：
#   1. 用全部的人（兩組合在一起）跑 logit：P(wfh = 1 | X)，
#      每個人得到一個預測機率 = propensity score（「有這些特徵的人在家工作的機率」）。
#   2. 配對：每個在家工作者，找分數最接近的一個非在家工作者（1:1 nearest neighbor，
#      不重複使用對照組）。距離用 logit(分數)，caliper = 0.2 個標準差（Austin 2011 的建議）；
#      找不到夠近的人就不配，該在家工作者被剔除。分數高的人先配（最難配的先挑）。
#      相當於 MatchIt::matchit(method = "nearest", distance = "glm", link = "linear.logit",
#      caliper = 0.2, m.order = "largest")，這裡自己寫，避免多裝套件。
#   3. 檢查平衡：配對前後各共變數的標準化平均差（SMD），|SMD| < 0.1 視為平衡；
#      並畫兩組分數的分布圖，看配對後有沒有疊在一起。
#   4. 在配對後的樣本比較 Y：差異 = ATT（在家工作者若沒有在家工作，Y 會差多少）。
#      1:1 配對 → 用成對 t 檢定（每對相減再檢定）。標準誤沒有考慮分數本身是估計出來的，
#      所以只是近似。
#
# 配對用哪些變數（X）：只放「不會被在家工作影響」的背景變數
#   女性、年齡、年齡平方、教育、已婚、子女數、有 6 歲以下子女、與父母同住、地區。
#   不放：收入、自評健康、每週工時（可能是在家工作的結果，放進去會變成 bad control）；
#         就業類型、行業（工作本身的特徵，之後分組時再決定怎麼處理）。
#   平衡表仍列出這些沒配對的變數「僅供參考」：可以看出配對後它們還是不平衡，
#   尤其就業類型 → 目前的 ATT 仍混有「自營 vs. 受僱」的差異（挑戰二）。
#
# 兩個分析：
#   12A 樣本一（全部工作者）：Y = 幸福感四題（家庭衝突在樣本一大多缺失）
#   12B 樣本二（有衝突資料的工作者）：Y = 家庭衝突 + 幸福感；在樣本二內重新估分數、重新配對
#
# 圖存到 OUT_DIR（PNG，slides 直接引用），圖上文字用英文以免中文字型問題。

ps_formula <- wfh ~ female + age + I(age^2) + edu + married + nchild + kid_u6 + live_parent + region
ps_need    <- c("wfh", "female", "age", "edu", "married", "nchild", "kid_u6", "live_parent", "region")

# 平衡表的變數：配對用的 + 僅供參考的。英文標籤給圖用。
bal_spec <- function(df) {
  df <- df |> add_dummies("edu", "教育") |> add_dummies("region", "地區") |>
    add_dummies("emp3", "就業類型") |> add_dummies("industry", "行業")
  edu_v <- grep("^教育：", names(df), value = TRUE)
  reg_v <- grep("^地區：", names(df), value = TRUE)
  emp_v <- grep("^就業類型：", names(df), value = TRUE)
  ind_v <- grep("^行業：", names(df), value = TRUE)
  en <- c(教育 = "Edu", 地區 = "Region", 就業類型 = "Emp", 行業 = "Ind",
          國中以下 = "junior high or below", 高中職 = "senior high/voc.", 專科大學 = "college/univ.",
          研究所 = "graduate", 北部 = "North", 中部 = "Central", 南部 = "South", 東部 = "East",
          離島 = "Islands", 受僱者 = "employee", 自營老闆合夥 = "self-employed",
          家屬工作者 = "family worker", 農林漁牧 = "agriculture",
          製造營造礦業水電 = "manufacturing", 批發零售運輸餐飲 = "trade/food",
          資通金融專業 = "ICT/finance", 公行教育醫療 = "public/edu/health", 其他服務 = "other services")
  to_en <- function(v) vapply(strsplit(v, "："), function(p) paste0(en[[p[1]]], ": ", en[[p[2]]]), "")
  list(df = df,
       spec = data.frame(
         var   = c("female", "age", "married", "nchild", "kid_u6", "live_parent", edu_v, reg_v,
                   emp_v, ind_v, "ln_inc", "health", "hours"),
         label = c("女性", "年齡", "已婚", "子女數", "有6歲以下子女", "與父母同住", edu_v, reg_v,
                   emp_v, ind_v, "ln(月收入+1)", "自評健康", "每週工時"),
         en    = c("Female", "Age", "Married", "No. of children", "Child under 6", "Lives with parents",
                   to_en(edu_v), to_en(reg_v), to_en(emp_v), to_en(ind_v),
                   "Log monthly income", "Self-rated health", "Weekly hours"),
         matched = c(rep(TRUE, 6 + length(edu_v) + length(reg_v)),
                     rep(FALSE, length(emp_v) + length(ind_v) + 3)),
         stringsAsFactors = FALSE))
}

# 步驟 1–2：估分數並配對。回傳加上 ps、lps、pair 欄位的資料（pair = 配對編號，沒配到為 NA）
psm_match <- function(df, caliper = 0.2) {
  df <- df[complete.cases(df[, ps_need]), ]
  fit <- glm(ps_formula, data = df, family = binomial)
  df$ps  <- fitted(fit)
  df$lps <- predict(fit, type = "link")          # logit(分數)，配對距離用這個
  cal <- caliper * sd(df$lps)
  tr <- which(df$wfh == 1); co <- which(df$wfh == 0)
  tr <- tr[order(-df$lps[tr])]                   # 分數高的先配
  used <- rep(FALSE, length(co))
  df$pair <- NA_integer_
  k <- 0L
  for (i in tr) {
    dist <- abs(df$lps[co] - df$lps[i]); dist[used] <- Inf
    j <- which.min(dist)
    if (dist[j] <= cal) {
      k <- k + 1L; used[j] <- TRUE
      df$pair[c(i, co[j])] <- k
    }
  }
  list(df = df, fit = fit, caliper = cal)
}

# 步驟 3：平衡表。SMD 的分母固定用「配對前」兩組變異數的平均開根號，
# 所以配對前後 SMD 的變化只反映平均差的變化。
psm_balance <- function(m) {
  b <- bal_spec(m$df); df <- b$df; spec <- b$spec
  mt <- df[!is.na(df$pair), ]
  rows <- lapply(seq_len(nrow(spec)), function(i) {
    v <- spec$var[i]
    x0 <- df[[v]]; g0 <- df$wfh; ok0 <- !is.na(x0)
    x1 <- mt[[v]]; g1 <- mt$wfh; ok1 <- !is.na(x1)
    sd_pool <- sqrt((var(x0[ok0 & g0 == 1]) + var(x0[ok0 & g0 == 0])) / 2)
    m_b1 <- mean(x0[ok0 & g0 == 1]); m_b0 <- mean(x0[ok0 & g0 == 0])
    m_a1 <- mean(x1[ok1 & g1 == 1]); m_a0 <- mean(x1[ok1 & g1 == 0])
    smd <- function(a, b) if (is.na(sd_pool) || sd_pool == 0) NA else (a - b) / sd_pool
    bin <- all(x0[ok0] %in% c(0, 1))
    f <- function(m) if (bin) pct(m) else sprintf("%.2f", m)
    data.frame(變數 = spec$label[i], en = spec$en[i], 有配對 = spec$matched[i],
               配對前_在家 = f(m_b1), 配對前_非在家 = f(m_b0), smd_before = smd(m_b1, m_b0),
               配對後_在家 = f(m_a1), 配對後_非在家 = f(m_a0), smd_after = smd(m_a1, m_a0),
               stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

# 步驟 4：ATT。每個 Y 只用「兩人都有作答」的配對；配對前差異用同一個估計樣本（共變數齊全者）
# psm_pairs()：一列一對，g1 = 在家工作者的 Y、g0 = 配到的通勤者的 Y（ATT 表與箱型圖共用）
psm_pairs <- function(m, y) {
  m$df[!is.na(m$df$pair), ] |> select(pair, wfh, y = all_of(y)) |>
    pivot_wider(names_from = wfh, values_from = y, names_prefix = "g") |>
    filter(!is.na(g1), !is.na(g0))
}

psm_att <- function(m, ys, labels) {
  df <- m$df
  rows <- lapply(seq_along(ys), function(i) {
    y <- ys[i]
    raw_ok <- !is.na(df[[y]])
    raw_d <- mean(df[[y]][raw_ok & df$wfh == 1]) - mean(df[[y]][raw_ok & df$wfh == 0])
    raw_p <- tryCatch(t.test(df[[y]][raw_ok & df$wfh == 1], df[[y]][raw_ok & df$wfh == 0])$p.value,
                      error = function(e) NA)
    w <- psm_pairs(m, y)
    tt <- t.test(w$g1, w$g0, paired = TRUE)
    data.frame(結果變數 = labels[i],
               配對前差異 = paste0(sprintf("%+.2f", raw_d), stars(raw_p)),
               配對前N = paste0(sum(raw_ok & df$wfh == 1), " / ", sum(raw_ok & df$wfh == 0)),
               ATT = paste0(sprintf("%+.2f", unname(tt$estimate)), stars(tt$p.value)),
               SE = sprintf("%.3f", unname(tt$stderr)),
               p值 = sprintf("%.3f", tt$p.value),
               配對數 = nrow(w),
               在家平均 = sprintf("%.2f", mean(w$g1)), 對照平均 = sprintf("%.2f", mean(w$g0)),
               stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

# 配對摘要：多少人進入 logit、配到幾對、caliper 剔除幾個在家工作者、分數範圍（common support）
psm_summary <- function(m, sample_name) {
  df <- m$df
  rng <- function(x) sprintf("%.3f – %.3f", min(x), max(x))
  data.frame(
    樣本 = sample_name,
    共變數齊全人數 = nrow(df),
    在家工作 = sum(df$wfh == 1), 非在家工作 = sum(df$wfh == 0),
    配對數 = max(c(0L, df$pair), na.rm = TRUE),
    caliper剔除的在家工作者 = sum(df$wfh == 1 & is.na(df$pair)),
    caliper_logit = sprintf("%.3f", m$caliper),
    分數範圍_在家 = rng(df$ps[df$wfh == 1]), 分數範圍_非在家 = rng(df$ps[df$wfh == 0]),
    check.names = FALSE)
}

# 存圖（PNG）
save_plot <- function(name, width, height, draw) {
  if (!SAVE_OUTPUT) return(invisible())
  png(file.path(OUT_DIR, paste0(name, ".png")), width = width, height = height, units = "in", res = 200)
  draw(); dev.off()
  invisible()
}

col_t <- "#C0392B"; col_c <- "#2E86C1"
cov_note <- "Propensity score = predicted P(WFH = 1) from a logit on: female, age, age^2, education, married, no. of children, child under 6, lives with parents, region."

# 圖 1：分數分布，左 = 配對前（全部人）、右 = 配對後（只剩配對到的人）
plot_ps <- function(m, tag, sample_name) function() {
  df <- m$df; mt <- df[!is.na(df$pair), ]
  op <- par(mfrow = c(1, 2), mar = c(4.6, 4.6, 3.2, 1), oma = c(2.2, 0, 3.2, 0)); on.exit(par(op))
  xmax <- ceiling(max(df$ps) * 10) / 10            # x 軸只畫到分數最大值附近
  panel <- function(dd, main, ctrl_lab) {
    d1 <- density(dd$ps[dd$wfh == 1], from = 0, to = xmax)
    d0 <- density(dd$ps[dd$wfh == 0], from = 0, to = xmax)
    plot(d0, col = col_c, lwd = 2, main = main, xlim = c(0, xmax), ylim = c(0, max(d0$y, d1$y)),
         xlab = "Propensity score = predicted P(WFH)",
         ylab = "Density (area under each curve = 1)")
    lines(d1, col = col_t, lwd = 2)
    legend("topright", bty = "n", lwd = 2, col = c(col_t, col_c),
           legend = c(sprintf("WFH, treatment (n = %d)", sum(dd$wfh == 1)),
                      sprintf("%s (n = %d)", ctrl_lab, sum(dd$wfh == 0))))
  }
  panel(df, "(a) Before matching: full sample", "Commuters, control")
  panel(mt, "(b) After matching: matched pairs only", "Matched commuters")
  mtext(sprintf("Figure %s-1. Propensity score distribution, WFH vs. commuters", tag),
        outer = TRUE, font = 2, cex = 1.15, line = 1.6)
  mtext(sample_name, outer = TRUE, cex = 0.95, line = 0.3)
  mtext(cov_note, side = 1, outer = TRUE, cex = 0.7, line = 0.8, col = "grey30")
}

# 圖 2：love plot，各共變數配對前（空心）與配對後（實心）的 |SMD|；灰色 = 沒放進配對
plot_love <- function(bal, tag, sample_name) function() {
  bal <- bal[nrow(bal):1, ]
  n <- nrow(bal); n_un <- sum(!bal$有配對)
  op <- par(mar = c(5.6, 13, 4.6, 1)); on.exit(par(op))
  xmax <- max(c(abs(bal$smd_before), abs(bal$smd_after), 0.3), na.rm = TRUE)
  plot(NA, xlim = c(0, xmax), ylim = c(0.5, n + 0.9), yaxt = "n", ylab = "",
       xlab = "|Standardized mean difference|\n= |mean(WFH) - mean(commuters)| / pooled SD before matching")
  title(sprintf("Figure %s-2. Covariate balance before vs. after matching", tag), line = 2.6, cex.main = 1.05)
  mtext(sample_name, side = 3, line = 1.2, cex = 0.85)
  abline(h = 1:n, col = "grey92")
  abline(h = n_un + 0.5, col = "grey40")             # 分隔：上 = 有配對的變數，下 = 僅供參考
  abline(v = 0.1, lty = 2, col = "grey40")
  text(0.1, n + 0.5, "0.1 = balance threshold", pos = 4, cex = 0.7, col = "grey30")
  axis(2, at = 1:n, labels = FALSE)
  mtext(bal$en, side = 2, at = 1:n, las = 1, line = 0.8, cex = 0.75,
        col = ifelse(bal$有配對, "black", "grey50"))
  text(xmax, n + 0.1, "Matched on", adj = c(1, 0.5), cex = 0.75, font = 2)
  text(0.15, n_un + 0.1, "Not matched on (shown for reference)", adj = c(0, 0.5), cex = 0.75,
       font = 2, col = "grey40")
  points(abs(bal$smd_before), 1:n, pch = 1, col = "grey30")
  points(abs(bal$smd_after),  1:n, pch = 19, col = ifelse(bal$有配對, col_t, "grey55"))
  legend("bottomright", bty = "o", bg = "white", cex = 0.75,
         pch = c(1, 19, 19), col = c("grey30", col_t, "grey55"),
         legend = c("Before matching", "After matching (matched on)", "After matching (not matched on)"))
}

# Y 的英文名稱、量表說明、最大值（圖 3、圖 4 共用）
y_en <- c(
  happy = "Happiness", life = "Quality of life (past year)",
  jobsat = "Job satisfaction", famsat = "Family-life satisfaction",
  wfc = "Work->family conflict (index)", fwc = "Family->work conflict (index)",
  wfc1 = "(i) Too tired after work", wfc2 = "(ii) Too much time at work",
  fwc3 = "(iii) Tired at work from family care", fwc4 = "(iv) Hard to focus due to family")
y_scale <- c(
  happy = "1 = very unhappy ... 7 = very happy", life = "1 = very bad ... 7 = very good",
  jobsat = "1 = very dissatisfied ... 4 = very satisfied",
  famsat = "1 = very dissatisfied ... 4 = very satisfied",
  wfc = "1 = never ... 5 = always (mean of items i, ii)", fwc = "1 = never ... 5 = always (mean of items iii, iv)",
  wfc1 = "1 = never ... 5 = always", wfc2 = "1 = never ... 5 = always",
  fwc3 = "1 = never ... 5 = always", fwc4 = "1 = never ... 5 = always")
y_range <- c(happy = 7, life = 7, jobsat = 4, famsat = 4, wfc = 5, fwc = 5, wfc1 = 5, wfc2 = 5, fwc3 = 5, fwc4 = 5)
y_conflict <- c("wfc", "fwc", "wfc1", "wfc2", "fwc3", "fwc4")

# 每個 Y 的配對前差異與 ATT（含 95% 信賴區間），並換成標準差單位（÷ 配對前通勤組的 SD），
# 讓不同量表（1–4、1–5、1–7）可以放在同一張圖比較
att_sd <- function(m, y) {
  df <- m$df; ok <- !is.na(df[[y]])
  a <- df[[y]][ok & df$wfh == 1]; b <- df[[y]][ok & df$wfh == 0]
  sdy <- sd(b)
  raw <- t.test(a, b)
  w <- psm_pairs(m, y); tt <- t.test(w$g1, w$g0, paired = TRUE)
  data.frame(y = y, raw = (mean(a) - mean(b)) / sdy,
             att = unname(tt$estimate) / sdy, lo = tt$conf.int[1] / sdy, hi = tt$conf.int[2] / sdy,
             att_raw = unname(tt$estimate), p = tt$p.value, n = nrow(w))
}

# 圖 3：ATT 總覽（coefficient plot）。空心 = 配對前差異；實心 + 橫線 = 配對後 ATT 與 95% CI
plot_att <- function(m, ys, tag, sample_name) function() {
  r <- do.call(rbind, lapply(ys, att_sd, m = m))
  r <- r[nrow(r):1, ]; n <- nrow(r)
  op <- par(mar = c(7.6, 15, 4.6, 9.5)); on.exit(par(op))
  xl <- range(c(r$lo, r$hi, r$raw, 0)); xl <- xl + c(-1, 1) * 0.08 * diff(xl)
  plot(NA, xlim = xl, ylim = c(0.5, n + 0.5), yaxt = "n", ylab = "",
       xlab = "Difference, WFH - commuters (in SD units of the outcome)")
  title(sprintf("Figure %s-3. Effect of WFH on outcomes: before vs. after matching", tag),
        line = 2.6, cex.main = 1.05)
  mtext(sample_name, side = 3, line = 1.2, cex = 0.85)
  abline(h = 1:n, col = "grey92"); abline(v = 0, col = "grey40")
  sig <- r$p < .05
  segments(r$lo, 1:n, r$hi, 1:n, lwd = 2.2, col = ifelse(sig, col_t, "grey55"))
  points(r$raw, 1:n, pch = 1, cex = 1.1, col = "grey20")
  points(r$att, 1:n, pch = 19, cex = 1.2, col = ifelse(sig, col_t, "grey55"))
  axis(2, at = 1:n, labels = FALSE)
  mtext(y_en[r$y], side = 2, at = 1:n, las = 1, line = 0.8, cex = 0.8)
  mtext(sprintf("%+.2f%s  (%d pairs)", r$att_raw, stars(r$p), r$n), side = 4, at = 1:n, las = 1,
        line = 0.5, cex = 0.72)
  mtext("ATT in original units", side = 4, at = n + 0.75, las = 1, line = 0.5, cex = 0.72, font = 2)
  # 衝突與幸福感之間畫分隔線（兩類都有時）
  k <- sum(!(r$y %in% y_conflict))
  if (k > 0 && k < n) abline(h = k + 0.5, col = "grey40")
  # 圖例放在 x 軸標題下方（圖外），不會蓋到點
  y_leg <- grconvertY(grconvertY(par("usr")[3], "user", "inches") - 0.78, "inches", "user")
  legend(mean(par("usr")[1:2]), y_leg, xjust = 0.5, yjust = 1, horiz = TRUE, xpd = NA, bty = "n", cex = 0.72,
         pch = c(1, 19, 19), lty = c(NA, 1, 1), lwd = c(NA, 2.2, 2.2), col = c("grey20", col_t, "grey55"),
         legend = c("Before matching (raw diff.)    ", "ATT, 95% CI (p < .05)    ", "ATT, 95% CI (n.s.)"))
  mtext(paste(if (any(r$y %in% y_conflict)) "Conflict items: negative = less conflict." else "",
              "Well-being items: positive = better off.",
              "SD = SD of the outcome among all commuters before matching."),
        side = 1, line = 6.2, cex = 0.68, col = "grey30")
}

# 圖 4：配對後兩組的分布。長條 = 每個選項的比例；上方 = 兩組平均與 95% CI（與長條同一條 x 軸）
plot_dist <- function(m, ys, tag, sample_name, sub = "") function() {
  nc <- if (length(ys) <= 4) 2 else 3; nr <- ceiling(length(ys) / nc)
  op <- par(mfrow = c(nr, nc), mar = c(4.4, 4.2, 4.2, 0.8), oma = c(3.2, 0, 5, 0)); on.exit(par(op))
  for (y in ys) {
    w <- psm_pairs(m, y); top <- y_range[[y]]
    lv <- if (y %in% c("wfc", "fwc")) seq(1, top, 0.5) else 1:top    # 指數是兩題平均，會有 .5
    p1 <- 100 * as.numeric(table(factor(w$g1, levels = lv))) / nrow(w)
    p0 <- 100 * as.numeric(table(factor(w$g0, levels = lv))) / nrow(w)
    ymax <- max(p1, p0)
    mids <- barplot(rbind(p1, p0), beside = TRUE, col = c(col_t, col_c), border = NA,
                    names.arg = lv, ylim = c(0, ymax * 1.45), las = 1, cex.names = 0.85,
                    xlab = y_scale[[y]], ylab = "% of matched group", cex.lab = 0.85)
    ctr <- colMeans(mids)                                            # 每個選項的 x 位置
    to_x <- function(v) approx(lv, ctr, xout = v, rule = 2)$y        # 量表數值 → 圖上 x 座標
    for (g in 1:2) {
      v <- if (g == 1) w$g1 else w$g0
      mu <- mean(v); se <- sd(v) / sqrt(length(v))
      yy <- ymax * c(1.33, 1.17)[g]
      segments(to_x(mu - 1.96 * se), yy, to_x(mu + 1.96 * se), yy, lwd = 2, col = c(col_t, col_c)[g])
      points(to_x(mu), yy, pch = 18, cex = 1.6, col = c(col_t, col_c)[g])
      text(to_x(mu + 1.96 * se), yy, sprintf("mean %.2f", mu), pos = 4, cex = 0.7, col = c(col_t, col_c)[g])
    }
    tt <- t.test(w$g1, w$g0, paired = TRUE)
    title(y_en[[y]], line = 2.0, cex.main = 1)
    mtext(sprintf("ATT = %+.2f%s (SE %.3f), %d pairs", tt$estimate, stars(tt$p.value), tt$stderr, nrow(w)),
          side = 3, line = 0.6, cex = 0.72)
  }
  mtext(sprintf("Figure %s-4%s. Distribution of outcomes after matching: WFH vs. matched commuters", tag, sub),
        outer = TRUE, font = 2, cex = 1.05, line = 3.4)
  mtext(sample_name, outer = TRUE, cex = 0.9, line = 2.2)
  # 圖例與註解畫在整張圖的最外層；位置用英吋換算，圖的高度不同也不會跑位
  h <- par("din")[2]
  par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE)
  plot(0, 0, type = "n", bty = "n", xaxt = "n", yaxt = "n")
  legend("top", inset = 0.62 / h, horiz = TRUE, bty = "n", cex = 0.85, fill = c(col_t, col_c), border = NA,
         legend = c("WFH (treatment)", "Matched commuters (control)"))
  legend("bottom", inset = 0.02, bty = "n", cex = 0.72, text.col = "grey30",
         legend = c("Bars = share of each response. Diamond and line above the bars = group mean and 95% CI (same x-axis).",
                    "ATT = mean paired difference (WFH - matched commuter), paired t-test: * p<.1, ** p<.05, *** p<.01."))
}

# 圖 5：配對後兩組 Y 的箱型圖，每個 Y 一格；只用「兩人都有作答」的配對（與 ATT 表同一批人）
# 箱子 = 中位數與四分位距；菱形 = 平均；點 = 每個人（左右抖開，避免重疊）
plot_box <- function(m, ys, tag, sample_name) function() {
  nc <- min(length(ys), 5); nr <- ceiling(length(ys) / nc)
  op <- par(mfrow = c(nr, nc), mar = c(3.2, 4.4, 4.2, 0.8), oma = c(3, 0, 3.4, 0)); on.exit(par(op))
  set.seed(1)
  for (y in ys) {
    w <- psm_pairs(m, y)
    tt <- t.test(w$g1, w$g0, paired = TRUE)
    top <- y_range[[y]]
    boxplot(list(w$g1, w$g0), names = c("WFH", "Matched\ncommuters"), col = adjustcolor(c(col_t, col_c), 0.25),
            border = c(col_t, col_c), ylim = c(1, top + 0.6), yaxt = "n", outline = FALSE,
            ylab = y_scale[[y]], cex.lab = 0.95, mgp = c(2.6, 1.6, 0))
    axis(2, at = 1:top, las = 1)
    for (g in 1:2) {
      v <- if (g == 1) w$g1 else w$g0
      points(jitter(rep(g, length(v)), amount = 0.18), jitter(v, amount = 0.12), pch = 16, cex = 0.35,
             col = adjustcolor(c(col_t, col_c)[g], 0.35))
      points(g, mean(v), pch = 23, bg = "white", col = "black", cex = 1.3)
    }
    title(y_en[[y]], line = 2.3, cex.main = 0.95)
    mtext(sprintf("ATT = %+.2f%s (SE %.3f), %d pairs", tt$estimate, stars(tt$p.value), tt$stderr, nrow(w)),
          side = 3, line = 0.9, cex = 0.7)
    mtext(sprintf("means: %.2f vs %.2f", mean(w$g1), mean(w$g0)), side = 3, line = 0.1, cex = 0.65, col = "grey30")
  }
  mtext(sprintf("Figure %s-5. Outcomes after matching: WFH vs. matched commuters", tag),
        outer = TRUE, font = 2, cex = 1.1, line = 1.8)
  mtext(sample_name, outer = TRUE, cex = 0.9, line = 0.5)
  mtext(paste("Box = median and interquartile range; diamond = mean; dots = individuals (jittered).",
              "ATT = mean paired difference (WFH - matched commuter), paired t-test: * p<.1, ** p<.05, *** p<.01."),
        side = 1, outer = TRUE, cex = 0.7, line = 1.4, col = "grey30")
}

y_wb   <- c("happy", "life", "jobsat", "famsat")
y_wb_l <- c("快樂程度 (1–7)", "生活品質 (1–7)", "工作滿意度 (1–4)", "家庭生活滿意度 (1–4)")
y_wf   <- c("wfc", "fwc", "wfc1", "wfc2", "fwc3", "fwc4")
y_wf_l <- c("工作→家庭衝突指數 (1–5)", "家庭→工作衝突指數 (1–5)", " (1) 上班太累", " (2) 工作時間太多",
            " (3) 照料家裡很累", " (4) 家事難專心")

# groups：Y 分組（例如 conflict、wellbeing），每組各畫一張分布圖
run_psm <- function(df, tag, sample_name, groups, ylabs) {
  ys <- unlist(groups, use.names = FALSE)
  m <- psm_match(df)
  psm_summary(m, sample_name) |> save_table(paste0(tag, "：配對摘要"))
  data.frame(變數 = names(coef(m$fit)), 係數 = sprintf("%.3f", coef(m$fit)),
             SE = sprintf("%.3f", sqrt(diag(vcov(m$fit)))),
             p值 = sprintf("%.3f", summary(m$fit)$coefficients[, 4])) |>
    save_table(paste0(tag, "：propensity score 的 logit 係數"))
  bal <- psm_balance(m)
  bal |> mutate(smd_before = sprintf("%.3f", smd_before), smd_after = sprintf("%.3f", smd_after),
                有配對 = ifelse(有配對, "是", "否（僅供參考）")) |>
    select(-en) |>
    save_table(paste0(tag, "：配對前後的共變數平衡（|SMD| < 0.1 視為平衡）"))
  psm_att(m, ys, ylabs) |> save_table(paste0(tag, "：在家工作的 ATT（配對前差異 vs. 配對後）"))
  fname <- tolower(gsub("[^A-Za-z0-9]", "", tag))
  save_plot(paste0("psm_", fname, "_ps_density"), 10, 4.8, plot_ps(m, tag, sample_name))
  save_plot(paste0("psm_", fname, "_love"), 7.5, 7.5, plot_love(bal, tag, sample_name))
  save_plot(paste0("psm_", fname, "_att"), 9, 2.2 + 0.42 * length(ys), plot_att(m, ys, tag, sample_name))
  nc <- min(length(ys), 5); nr <- ceiling(length(ys) / nc)
  save_plot(paste0("psm_", fname, "_boxplot"), 3 * nc, 3.6 * nr + 1.2, plot_box(m, ys, tag, sample_name))
  subs <- if (length(groups) > 1) letters[seq_along(groups)] else ""
  for (i in seq_along(groups)) {
    g <- groups[[i]]; nc <- if (length(g) <= 4) 2 else 3
    save_plot(paste0("psm_", fname, "_dist_", names(groups)[i]), 3.6 * nc, 3.4 * ceiling(length(g) / nc) + 1.4,
              plot_dist(m, g, tag, sample_name, subs[i]))
  }
  invisible(list(m = m, bal = bal))
}

psm_a <- run_psm(s1, "12A", "Sample 1: all workers", list(wellbeing = y_wb), y_wb_l)
psm_b <- run_psm(s2, "12B", "Sample 2: workers with work-family conflict data",
                 list(conflict = y_wf, wellbeing = y_wb), c(y_wf_l, y_wb_l))

write_section("08_psm")

cat("\n完成。", if (SAVE_OUTPUT) paste0("表格與圖已存到：", OUT_DIR) else "（未存檔，SAVE_OUTPUT = FALSE）", "\n")
