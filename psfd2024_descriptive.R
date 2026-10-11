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

# 資料檔位置（相對於 PROJECT_DIR）
DATA_PATH <- file.path(PROJECT_DIR, "data", "2024_data", "psfd_rr2024_v202603_spss.sav")

# 輸出資料夾（相對於 PROJECT_DIR），不存在會自動建立
OUT_DIR <- file.path(PROJECT_DIR, "output")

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

cat("\n完成。", if (SAVE_OUTPUT) paste0("表格已存到：", OUT_DIR) else "（未存檔，SAVE_OUTPUT = FALSE）", "\n")
