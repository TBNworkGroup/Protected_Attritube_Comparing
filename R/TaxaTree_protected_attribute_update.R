# ==============================================================================
# 依照 TaiCOL 進行 TaxaTree(TT) 的 IUCN、國內紅皮書、保育類、敏感狀態比對與更新
# ==============================================================================
# 流程:
#   0 設定 -> 1 工具函式 -> 2 對照字典 -> 3 匯入與前處理 -> 4 合併 TT+TC
#   -> 5 種/種下規則校正 -> 6 學名檢查 -> 7 三種屬性比對(迴圈)
#   -> 8 待新增分類群 -> 9 紅皮書出版年月 -> 10 敏感狀態 -> 11 總結表單
# ==============================================================================

# 0 設定 ====
rm(list = ls())
setwd("C:/Users/Hui-Ming/Documents/GitHub/Protected_Attritube_Comparing/data")

library(dplyr)
library(stringr)
library(purrr)
library(readr)
library(tibble)

TC_version     <- "20261208"   # TaiCOL API 名錄 (TCsplist)
TC_taxon_ver   <- "20261030"   # TaiCOL taxon 全表 (僅用來補 kingdom / class)
TT_version     <- "20261222"

redlist_classes_default <- c("Actinopterygii", "Aves", "Amphibia", "Reptilia", "Mammalia")
redlist_date_default <- "2024-12-01"
redlist_date_override <- c(Aves = "2024-01-01")   # 個別 class 的例外日期(優先於 default)

# 昆蟲依目/科分別訂出版年月(不在下列範圍內的昆蟲視為尚無紅皮書出版年月 => NA)
odonata_order      <- "Odonata"                      # 蜻蜓目
odonata_date       <- "2026-03-01"
butterfly_families <- c("Papilionidae",              # 鳳蝶科
                        "Lycaenidae", "Riodinidae",  # 灰蝶科(含蜆蝶科)
                        "Pieridae",                  # 粉蝶科
                        "Hesperiidae",               # 弄蝶科
                        "Nymphalidae")               # 蛺蝶科
butterfly_date     <- "2025-05-01"

# 納入出版年月規則的 class(用於待新增分類群的篩選)
redlist_classes <- c(redlist_classes_default, "Insecta")

# 1 工具函式 ====

# 字典轉換:有對到就換,沒對到保留原值
recode_with <- function(x, map) coalesce(unname(map[x]), x)

# 由「代碼 -> 中文標籤」的字典反推「中文標籤 -> 代碼」
invert <- function(map) setNames(names(map), map)

# 輸出 csv 並自動登記到總結表(不用最後再重新讀檔)
log_env <- new.env()
log_env$rows <- list()

write_out <- function(df, folder, file, scenario, scope) {
  dir.create(file.path("output", folder), recursive = TRUE, showWarnings = FALSE)
  write_excel_csv(df, file.path("output", folder, file), na = "")  # UTF-8 BOM,Excel 可直接開
  log_env$rows[[length(log_env$rows) + 1]] <- tibble(
    TC_version = TC_version, TT_version = TT_version,
    folder_name = paste0("output_", folder), file_name = file,
    processing_scenario = scenario, check_scope = scope, row_count = nrow(df)
  )
  invisible(df)
}

# 種/種下規則校正:
#   種   : 若底下有種下單元有值,取風險分數最高者;否則用自己的值
#   種下 : 自己有值用自己,否則繼承所屬種的值
correct_attribute <- function(data, value_col, score, output_col) {
  unknown <- setdiff(na.omit(unique(data[[value_col]])), names(score))
  if (length(unknown) > 0)
    warning(value_col, " 有未列入分數表的代碼: ", paste(unknown, collapse = ", "))

  d <- data %>%
    transmute(taxonUUID, parentUUID, taxonRank, value = .data[[value_col]])

  sp    <- d %>% filter(taxonRank == "species") %>%
    select(taxonUUID, sp_value = value)
  infra <- d %>% filter(taxonRank == "infraspecies") %>%
    select(taxonUUID, parentUUID, infra_value = value)

  top_infra <- infra %>%
    filter(!is.na(infra_value)) %>%
    mutate(s = score[infra_value]) %>%
    arrange(parentUUID, desc(s)) %>%
    distinct(parentUUID, .keep_all = TRUE) %>%
    select(taxonUUID = parentUUID, top_value = infra_value)

  sp_out <- sp %>%
    left_join(top_infra, by = "taxonUUID") %>%
    transmute(taxonUUID, corrected = coalesce(top_value, sp_value))

  infra_out <- infra %>%
    left_join(sp, by = c("parentUUID" = "taxonUUID")) %>%
    transmute(taxonUUID, corrected = coalesce(infra_value, sp_value))

  bind_rows(sp_out, infra_out) %>% rename(!!output_col := corrected)
}

# 敏感狀態判定(TT 與 TC 兩邊共用)
calc_sensitive <- function(df, iucn_col, prot_col, red_col) {
  df %>% mutate(
    sensitive = case_when(
      sensitiveCategory %in% c("分類群不開放", "重度") ~ sensitiveCategory,
      nativeness == "native" &
        (.data[[iucn_col]] %in% c("EX", "EW", "CR", "EN", "VU") |
         .data[[prot_col]] %in% c("I", "II", "III") |
         .data[[red_col]]  %in% c("EX", "EW", "RE", "CR", "EN", "VU")) ~ "輕度",
      TRUE ~ NA_character_
    )
  )
}

# 紅皮書出版年月(依 class 與是否有評估等級)
redlist_date <- function(class, order, family, value) {
  case_when(
    is.na(value)                    ~ NA_character_,
    class %in% names(redlist_date_override)   ~ unname(redlist_date_override[class]),
    class %in% redlist_classes_default ~ redlist_date_default,
    class == "Insecta" & order == odonata_order          ~ odonata_date,
    class == "Insecta" & family %in% butterfly_families  ~ butterfly_date,
    TRUE                            ~ NA_character_
  )
}

# 把各種日期寫法統一成 "YYYY-MM" 再比較:
#   "2024/12"、"2024-12"、"2024-12-01"、"2024/12/1"  (4位數年)
#   "Dec-24"、"Dec 24"                                  (Excel 轉出的 月份縮寫-2位數年)
norm_ym <- function(x) {
  m1 <- str_match(x, "(\\d{4})\\D+(\\d{1,2})")
  m2 <- str_match(x, "^([A-Za-z]{3})[-/ ](\\d{2})$")
  mon <- match(str_to_title(m2[, 2]), month.abb)
  case_when(
    !is.na(m1[, 1]) ~ sprintf("%s-%02d", m1[, 2], suppressWarnings(as.integer(m1[, 3]))),
    !is.na(mon)     ~ sprintf("20%s-%02d", m2[, 3], mon),
    TRUE            ~ NA_character_
  )
}
# 2 對照字典 ====
lab_iucn <- c(
  NE = "未評估（NE, Not Evaluated）",
  NT = "接近受脅（NT, Near Threatened）",
  VU = "易危（VU, Vulnerable）",
  CR = "極危（CR, Critically Endangered）",
  EN = "瀕危（EN, Endangered）",
  LC = "暫無危機（LC, Least Concern）",
  DD = "資料缺乏（DD, Data Deficient）",
  EW = "野外滅絕（EW, Extinct in the Wild）",
  EX = "滅絕（EX, Extinct）"
)
lab_redlist   <- c(lab_iucn, RE = "區域滅絕（RE, Regionally Extinct）", `NA` = "不適用")
lab_protected <- c(I   = "瀕臨絕種保育類野生動物",
                   II  = "珍貴稀有保育類野生動物",
                   III = "其他應予保育之野生動物",
                   `1` = "文化資產保存法：珍貴稀有植物")

map_nativeness <- c("原生 Native" = "native",
                    "外來栽培 Cultivated (non-native)" = "non-native",
                    "外來歸化 Naturalized (non-native)" = "non-native",
                    "外來 Non-native" = "non-native",
                    "境外 Overseas" = "overseas")
map_endemism   <- c("台灣特有" = "true")

# TC 端代碼 -> 統一代碼
map_tc_iucn    <- c("LR/nt" = "NT", "LR/cd" = "LR", "LR/lc" = "LC")
map_tc_redlist <- c(NVU = "VU", NLC = "LC", NNT = "NT", NEN = "EN", NCR = "CR")

# 風險分數(種下取最高值用)
iucn_score <- c(EX = 8, EW = 7, CR = 6, EN = 5, VU = 4, NT = 3, LC = 2, DD = 1, NE = 0)
redlist_score <- c(RE = 9, EX = 8, EW = 7, CR = 6, EN = 5, VU = 4, NT = 3, LC = 2,
                   DD = 1, `NA` = 0, NE = -1)
protected_score <- c(I = 3, II = 2, III = 1)

# 三種屬性的設定:TT 欄位 / TC 欄位 / 分數 / 標籤 / 輸出檔名與說明
attr_cfg <- list(
  iucn = list(tt = "categoryIUCN", tc = "new_iucn", score = iucn_score,
              label = lab_iucn, folder = "IUCN change", stub = "IUCN", desc = "IUCN"),
  redlistTW = list(tt = "categoryRedlistTW", tc = "new_redlistTW", score = redlist_score,
                   label = lab_redlist, folder = "redlistTW change", stub = "redlistTW",
                   desc = "國內紅皮書"),
  protected = list(tt = "protectedStatusTW", tc = "new_protected", score = protected_score,
                   label = lab_protected, folder = "protected change", stub = "protected",
                   desc = "保育類")
)

# 3 匯入與前處理 ====
rd <- function(path) read_csv(path, col_types = cols(.default = "c"), na = "", progress = FALSE)

TC_taxon     <- rd(sprintf("input/TC/TaiCOL_taxon_%s.csv", TC_taxon_ver)) %>%
  select(taxon_id, kingdom, class, order, family)
TC_taxon_api <- rd(sprintf("input/TC/TCsplist_%s.csv", TC_version))
TT_name      <- rd(sprintf("input/TT/taxatree_%s.csv", TT_version))

## 3.1 TT:選欄位並把中文標籤統一成代碼
TT_selected <- TT_name %>%
  select(taxonUUID, taxonRank, parentUUID, taxon_id = taiCOLNameCode, simplifiedScientificName,
         kingdom, class, order, family, nativeness, endemism, protectedStatusTW, categoryRedlistTW,
         categoryIUCN, sensitiveCategory, categoryRedlistVersionTW) %>%
  mutate(
    nativeness        = recode_with(nativeness, map_nativeness),
    endemism          = recode_with(endemism, map_endemism),
    protectedStatusTW = recode_with(protectedStatusTW, invert(lab_protected)),
    categoryRedlistTW = recode_with(categoryRedlistTW, invert(lab_redlist)),
    categoryIUCN      = recode_with(categoryIUCN, invert(lab_iucn))
  )

## 3.2 TC:篩階層、拆學名(去掉 var./subsp. 等標記)、統一代碼
infra_marks <- c("var.", "subsp.", "fo.", "forma", "ssp.")

TC_selected <- TC_taxon_api %>%
  filter(rank %in% c("Species", "Subspecies", "Variety", "Form", "Special Form", "Hybrid Formula")) %>%
  mutate(new_simple_name = map_chr(str_split(simple_name, "\\s+"),
                                   ~ str_c(.x[!tolower(.x) %in% infra_marks], collapse = " "))) %>%
  transmute(taxon_id, new_simple_name,
            new_iucn      = recode_with(iucn, map_tc_iucn),
            new_redlistTW = recode_with(redlist, map_tc_redlist),
            new_protected = protected)

# 4 合併 TT + TC ====
combine.table <- TT_selected %>%
  left_join(TC_selected, by = "taxon_id") %>%
  filter(taxonRank %in% c("species", "infraspecies"), !is.na(taxon_id))

# 5 種/種下規則校正 ====
for (key in names(attr_cfg)) {
  cfg <- attr_cfg[[key]]
  corrected <- correct_attribute(combine.table, cfg$tc, cfg$score, paste0("corrected_", key))
  combine.table <- left_join(combine.table, corrected, by = "taxonUUID")
}

# 6 學名檢查 ====
# 6.1 TT 有 taxon_id 但在 TC 對不到學名
write_out(filter(combine.table, is.na(new_simple_name)),
          "namecheck", "combine.table_nomatch.csv", "無法用taxon_id對應到學名", "TT與TC")

# 6.2 TT 中沒有 taxon_id(非植物)
write_out(TT_selected %>%
            filter(taxonRank %in% c("species", "infraspecies"), is.na(taxon_id), kingdom != "Plantae"),
          "namecheck", "TT_selected_noID.csv", "TT中無taxon_id", "TT內部")

# 6.3 建立比對表,學名不一致者須更名
compare.table <- combine.table %>%
  filter(!is.na(new_simple_name)) %>%
  mutate(comparison_name = simplifiedScientificName == new_simple_name)

for (key in names(attr_cfg)) {
  cfg <- attr_cfg[[key]]
  compare.table[[paste0("comparison_", key)]] <-
    coalesce(compare.table[[cfg$tt]], "") == coalesce(compare.table[[paste0("corrected_", key)]], "")
}

write_out(filter(compare.table, !comparison_name),
          "namecheck", "combine.table_namecheck.csv", "TT與TC對應的學名不一致", "TT與TC")

# 7 三種屬性比對(IUCN / 國內紅皮書 / 保育類)====
for (key in names(attr_cfg)) {
  cfg  <- attr_cfg[[key]]
  flag <- paste0("comparison_", key)
  corr <- paste0("corrected_", key)

  # 7.1 一致,不須更動
  write_out(filter(compare.table, comparison_name, .data[[flag]]),
            cfg$folder, paste0(cfg$stub, "_TRUE.csv"),
            paste0(cfg$desc, "資料一致"), "TT與TC")

  # 7.2 不一致,TT 須修改
  change <- compare.table %>%
    filter(comparison_name, !.data[[flag]]) %>%
    transmute(taxonUUID, taxonRank, kingdom, simplifiedScientificName,
              !!paste0("current_", key)   := recode_with(.data[[cfg$tt]], cfg$label),
              !!paste0("suggested_", key) := recode_with(.data[[corr]],  cfg$label),
              source_process = corr)
  write_out(change, cfg$folder, paste0(cfg$stub, "_change_output.csv"),
            paste0("需修改", cfg$desc, "等級"), "TT與TC")
}

# 8 待新增分類群(TC 有值但 TT 沒有對應 taxon_id)====
find_extra <- function(col) {
  TC_selected %>%
    filter(!is.na(.data[[col]]), !taxon_id %in% combine.table$taxon_id) %>%
    left_join(TC_taxon, by = "taxon_id") %>%
    select(new_simple_name, taxon_id, kingdom, class, order, family, all_of(col))
}

extra_list <- imap(attr_cfg, function(cfg, key) {
  x <- find_extra(cfg$tc)
  # 國內紅皮書的動物只收有出版年月規則的 class
  if (key == "redlistTW") x <- filter(x, kingdom != "Animalia" | class %in% redlist_classes)
  x
})

extra_all <- reduce(extra_list, full_join, by = c("taxon_id", "new_simple_name", "kingdom", "class", "order", "family")) %>%
  mutate(redlistTW_date = if_else(kingdom == "Animalia",
                                  redlist_date(class, order, family, new_redlistTW), NA_character_))

write_out(filter(extra_all, kingdom == "Animalia"),
          "add extra taxon", "extra_Animalia.csv", "需新增動物分類群", "TT與TC")
write_out(filter(extra_all, kingdom == "Plantae"),
          "add extra taxon", "extra_Plantae.csv", "需新增植物分類群", "TT與TC")

# 9 國內紅皮書出版年月 ====
# 學名一致、且校正後有評估等級的動物,檢查 TT 的出版年月是否符合規則
date_check <- compare.table %>%
  filter(comparison_name, kingdom == "Animalia") %>%
  mutate(redlistTW_date = redlist_date(class, order, family, corrected_redlistTW)) %>%
  filter(!is.na(redlistTW_date),
         coalesce(norm_ym(categoryRedlistVersionTW), "") != norm_ym(redlistTW_date)) %>%
  transmute(taxonUUID, taxonRank, kingdom, class, order, family, simplifiedScientificName,
            corrected_redlistTW, current_date = categoryRedlistVersionTW, redlistTW_date,
            source_process = "redlistTW_date")

write_out(date_check, "redlistTW change", "extra_date_redlistTW_Animalia_TT.csv",
          "需修改國內紅皮書評估出版年月", "TT與TC")

# 10 敏感狀態 ====
# 10.1 TT 與 TC 比對(以校正後的 IUCN / 保育類 / 紅皮書判定)
sensitive_change <- compare.table %>%
  calc_sensitive("corrected_iucn", "corrected_protected", "corrected_redlistTW") %>%
  filter(nativeness == "native", kingdom != "Plantae",
         coalesce(sensitive, "") != coalesce(sensitiveCategory, "")) %>%
  select(taxonUUID, taxonRank, kingdom, simplifiedScientificName,
         corrected_iucn, corrected_protected, corrected_redlistTW,
         sensitiveCategory, sensitive)

write_out(sensitive_change, "sensitive change", "sensitive_change_output.csv",
          "需修改敏感狀態", "TT與TC")

# 10.2 TT 已有敏感狀態,但不在 combine.table(無法與 TC 對應),僅以 TT 自身資料檢查
TT_only_sensitive <- TT_selected %>%
  filter(!is.na(sensitiveCategory), kingdom != "Plantae",
         sensitiveCategory != "分類群不開放",   # 例外:分類群不開放者不做任何調整
         !taxonUUID %in% combine.table$taxonUUID) %>%
  calc_sensitive("categoryIUCN", "protectedStatusTW", "categoryRedlistTW") %>%
  mutate(comparison_sensitive = coalesce(sensitive, "") == sensitiveCategory) %>%
  select(taxonUUID, kingdom, class, simplifiedScientificName, nativeness, protectedStatusTW,
         categoryRedlistTW, categoryIUCN, taxon_id, sensitiveCategory, sensitive, comparison_sensitive)

write_out(TT_only_sensitive, "sensitive change", "extra_taxon_sensitive_Animalia_TT.csv",
          "需修改敏感狀態-1", "TT內部")

# 10.3 學名不一致、TT 標為「輕度」但依規則已不符條件者
light_wrong <- compare.table %>%
  filter(!comparison_name, sensitiveCategory == "輕度") %>%
  calc_sensitive("corrected_iucn", "corrected_protected", "corrected_redlistTW") %>%
  filter(is.na(sensitive))   # 此處 sensitive 只可能是「輕度」或 NA

write_out(light_wrong, "sensitive change", "TT_selected_light_sensitive_wrong.csv",
          "需修改敏感狀態-2", "TT內部")

# 11 總結表單 ====
summary_table <- bind_rows(log_env$rows)
print(summary_table, n = Inf)
write_excel_csv(summary_table, "output/summary_table.csv")
