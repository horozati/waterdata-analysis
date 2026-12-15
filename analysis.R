library(shiny)
library(leaflet)
library(dplyr)
library(stringr)
library(purrr)
library(readxl)
library(tibble)
library(ggplot2)

options(shiny.maxRequestSize = 30 * 1024^2)


norm_key <- function(x) {
  x <- as.character(x)
  x <- str_replace_all(x, "[\u00B5\u03BC]", "u")
  x <- str_replace_all(x, "\\p{M}", "")
  x <- chartr("İIıÇçĞğÖöŞşÜüÂâÎîÛû", "iiiccggoossuuaaiiuu", x)
  x <- str_to_lower(x)
  x <- str_replace_all(x, "[^a-z0-9]+", "_")
  str_replace_all(x, "^_+|_+$", "")
}

clean_txt <- function(x) str_squish(as.character(x))

is_blank <- function(x) is.na(x) | str_squish(as.character(x)) == ""

kisalt <- function(x, n = 40) ifelse(nchar(x) > n, paste0(str_sub(x, 1, n), "..."), x)

excel_sutun <- function(i) {
  vapply(i, function(n) {
    s <- ""
    while (n > 0) {
      r <- (n - 1) %% 26
      s <- paste0(LETTERS[r + 1], s)
      n <- (n - 1) %/% 26
    }
    s
  }, character(1))
}
hucre <- function(satir, sutun) paste0(excel_sutun(sutun), satir)

fix_multi_separator <- function(x) {
  x <- str_replace_all(x, ",", ".")
  vapply(x, function(s) {
    if (is.na(s)) return(NA_character_)
    parts <- str_split(s, "\\.")[[1]]
    if (length(parts) <= 2) return(s)
    paste0(paste(parts[-length(parts)], collapse = ""), ".", parts[length(parts)])
  }, character(1), USE.NAMES = FALSE)
}

parse_num_tr <- function(x) {
  x <- str_squish(as.character(x))
  x[x %in% c("", "-", "NA", "N/A", "yok", "Yok")] <- NA
  out <- rep(NA_real_, length(x))
  
  us <- !is.na(x) & str_detect(x, "^[-+]?[0-9]+(\\.[0-9]+)?[eE][-+]?[0-9]+$")
  out[us] <- as.numeric(x[us])
  
  kalan <- !us & !is.na(x)
  y <- str_replace_all(x[kalan], "[^0-9,.\\-]", "")
  y <- fix_multi_separator(y)
  out[kalan] <- suppressWarnings(as.numeric(y))
  out
}

excel_seri_mi <- function(v) {
  s <- suppressWarnings(as.numeric(v))
  ok <- !is.na(v) & str_detect(v, "^[0-9]{5}(\\.[0-9]+)?$")
  ok & !is.na(s) & s >= 20000 & s <= 80000
}

parse_date_tr <- function(x) {
  v <- str_squish(as.character(x))
  out <- as.Date(rep(NA_character_, length(v)))
  
  iso <- !is.na(v) & str_detect(v, "^\\d{4}-\\d{2}-\\d{2}")
  if (any(iso)) out[iso] <- as.Date(str_sub(v[iso], 1, 10), format = "%Y-%m-%d")
  
  tr <- !is.na(v) & str_detect(v, "^\\d{1,2}[./,]\\d{1,2}[./,]\\d{4}$")
  if (any(tr)) {
    p <- str_split_fixed(v[tr], "[./,]", 3)
    out[tr] <- as.Date(
      sprintf("%04d-%02d-%02d", as.integer(p[, 3]), as.integer(p[, 2]), as.integer(p[, 1])),
      format = "%Y-%m-%d"
    )
  }
  
  sr <- excel_seri_mi(v)
  if (any(sr)) out[sr] <- as.Date(as.numeric(v[sr]), origin = "1899-12-30")
  out
}

is_probable_date_string <- function(x) {
  v <- str_squish(as.character(x))
  !is.na(v) & v != "" &
    (str_detect(v, "^\\d{4}-\\d{2}-\\d{2}") |
       str_detect(v, "^\\d{1,2}[./,]\\d{1,2}[./,]\\d{4}$") |
       excel_seri_mi(v))
}

dms_to_decimal <- function(coord_str) {
  s <- as.character(coord_str)
  desen <- function(sayi, ayrac) {
    paste0("\\(\\s*", sayi, ayrac, sayi, ayrac, sayi, "\\s*\\)\\s*-\\s*\\(\\s*",
           sayi, ayrac, sayi, ayrac, sayi, "\\s*\\)")
  }
  m  <- str_match(s, desen("(-?[0-9]+(?:[.,][0-9]+)?)", "\\s*;\\s*"))
  m2 <- str_match(s, desen("(-?[0-9]+(?:\\.[0-9]+)?)", "\\s*,\\s*"))
  yok <- is.na(m[, 1])
  m[yok, ] <- m2[yok, ]
  
  sayi   <- function(x) suppressWarnings(as.numeric(str_replace(x, ",", ".")))
  isaret <- function(x) ifelse(str_starts(x, "-") %in% TRUE, -1, 1)
  
  lat <- isaret(m[, 2]) * (abs(sayi(m[, 2])) + sayi(m[, 3]) / 60 + sayi(m[, 4]) / 3600)
  lon <- isaret(m[, 5]) * (abs(sayi(m[, 5])) + sayi(m[, 6]) / 60 + sayi(m[, 7]) / 3600)
  tibble(enlem = lat, boylam = lon)
}


ANALIZ_SAYFA <- "analiz sonuçları"
KOORD_SAYFA  <- "koordinatlar"
PARAM_SAYFA  <- "parametreler"

sutun_tanimi <- function(ad, anahtar, kanonik, tip) {
  list(ad = ad, anahtar = anahtar, kanonik = kanonik, tip = tip)
}

DUZEN_ESKI <- list(
  sutun_tanimi("İl",                 "il",                 "il",                "metin"),
  sutun_tanimi("Su Kaynağı",         "su_kaynagi",         "su_kaynagi",        "metin"),
  sutun_tanimi("İstasyon",           "istasyon",           "istasyon",          "metin"),
  sutun_tanimi("Laboratuvar",        "laboratuvar",        "laboratuvar",       "metin"),
  sutun_tanimi("Yıl",                "yil",                "yil",               "tam_sayi"),
  sutun_tanimi("Dönem",              "donem",              "donem",             "etiket"),
  sutun_tanimi("Sıcaklık",           "sicaklik",           "sicaklik",          "sayi"),
  sutun_tanimi("Ph",                 "ph",                 "ph",                "sayi"),
  sutun_tanimi("Oksijen",            "oksijen",            "oksijen",           "sayi"),
  sutun_tanimi("Çinko",              "cinko",              "cinko",             "sayi"),
  sutun_tanimi("Demir",              "demir",              "demir",             "sayi"),
  sutun_tanimi("Bakır",              "bakir",              "bakir",             "sayi"),
  sutun_tanimi("Potasyum",           "potasyum",           "potasyum",          "sayi"),
  sutun_tanimi("Sülfat",             "sulfat",             "sulfat",            "sayi"),
  sutun_tanimi("Sülfit",             "sulfit",             "sulfit",            "sayi"),
  sutun_tanimi("Amonyum",            "amonyum",            "amonyum",           "sayi"),
  sutun_tanimi("Nitrit",             "nitrit",             "nitrit",            "sayi"),
  sutun_tanimi("Nitrat",             "nitrat",             "nitrat",            "sayi"),
  sutun_tanimi("Fosfat",             "fosfat",             "fosfat",            "sayi"),
  sutun_tanimi("Serbest Klor",       "serbest_klor",       "serbest_klor",      "sayi"),
  sutun_tanimi("Numune Alma Tarihi", "numune_alma_tarihi", "numune_tarihi_ham", "tarih"),
  sutun_tanimi("Numune Notu",        "numune_notu",        "numune_notu",       "serbest")
)

DUZEN_YENI <- list(
  sutun_tanimi("İl",                       "il",                      "il",                          "metin"),
  sutun_tanimi("Su Kaynağı",               "su_kaynagi",              "su_kaynagi",                  "metin"),
  sutun_tanimi("İstasyon",                 "istasyon",                "istasyon",                    "metin"),
  sutun_tanimi("Koordinat",                "koordinat",               "koordinat",                   "koordinat"),
  sutun_tanimi("Laboratuvar",              "laboratuvar",             "laboratuvar",                 "metin"),
  sutun_tanimi("Yıl",                      "yil",                     "yil",                         "tam_sayi"),
  sutun_tanimi("Dönem",                    "donem",                   "donem",                       "etiket"),
  sutun_tanimi("Sıcaklık (°C)",            "sicaklik_c",              "sicaklik",                    "sayi"),
  sutun_tanimi("Ph",                       "ph",                      "ph",                          "sayi"),
  sutun_tanimi("Çözünmüş Oksijen (mg/L)",  "cozunmus_oksijen_mg_l",   "oksijen",                     "sayi"),
  sutun_tanimi("Koku",                     "koku",                    "koku",                        "metin"),
  sutun_tanimi("Renk",                     "renk",                    "renk",                        "metin"),
  sutun_tanimi("Elektriksel İletkenlik (µS/cm)", "elektriksel_iletkenlik_us_cm",
               "elektriksel_iletkenlik_s_cm", "sayi"),
  sutun_tanimi("Askıda Katı Madde (mg/L)", "askida_kati_madde_mg_l",  "askida_kati_madde_mg_l",      "sayi"),
  sutun_tanimi("Amonyum İyonu (mg/lt)",    "amonyum_iyonu_mg_lt",     "amonyum",                     "sayi"),
  sutun_tanimi("Nitrit İyonu (mg/lt)",     "nitrit_iyonu_mg_lt",      "nitrit",                      "sayi"),
  sutun_tanimi("Nitrat İyonu (mg/lt)",     "nitrat_iyonu_mg_lt",      "nitrat",                      "sayi"),
  sutun_tanimi("Kimyasal Oksijen İhtiyacı (mg O2/L)", "kimyasal_oksijen_ihtiyaci_mg_o2_l",
               "kimyasal_oksijen_ihtiyaci_mg_o2_l", "sayi"),
  sutun_tanimi("Fekal Koliform Bakteri Sayısı (EMS/100mL, Kob/100mL)",
               "fekal_koliform_bakteri_sayisi_ems_100ml_kob_100ml",
               "fekal_koliform_bakteri_sayisi_ems_100ml_kob_100ml", "sayi"),
  sutun_tanimi("Numune Alım Tarihi",       c("numune_alim_tarihi", "numune_alan_tarihi"),
               "numune_tarihi_ham", "tarih"),
  sutun_tanimi("Numune Notu",              "numune_notu",             "numune_notu",                 "serbest")
)

TIP_ACIKLAMA <- c(
  metin     = "text (a value containing letters)",
  tam_sayi  = "integer (a year between 1900 and 2100, e.g. 2024)",
  sayi      = "number (decimal separator '.' or ',')",
  koordinat = "coordinate: (degrees ; minutes ; seconds) - (degrees ; minutes ; seconds)",
  etiket    = "period label",
  tarih     = "date",
  serbest   = "text"
)
TIP_KISA <- c(
  metin = "text", tam_sayi = "integer", sayi = "number", koordinat = "coordinate",
  etiket = "text/number", tarih = "date", serbest = "free text"
)

gecerli_mi <- function(v, tip) {
  v <- str_squish(as.character(v))
  bos <- is.na(v) | v == ""
  ok <- switch(
    tip,
    tam_sayi = {
      y <- suppressWarnings(as.numeric(v))
      str_detect(v, "^[0-9]+(\\.0+)?$") & !is.na(y) & y >= 1900 & y <= 2100
    },
    sayi = v %in% c("-", "NA", "N/A", "yok", "Yok") |
      str_detect(v, "^[<>]?\\s*[-+]?[0-9]+([.,][0-9]+)*([eE][-+]?[0-9]+)?$"),
    metin = str_detect(v, "\\p{L}"),
    koordinat = {
      d <- dms_to_decimal(v)
      !is.na(d$enlem) & !is.na(d$boylam) & abs(d$enlem) <= 90 & abs(d$boylam) <= 180
    },
    TRUE
  )
  bos | (ok %in% TRUE)
}


sayfa_bul <- function(sayfalar, hedef) {
  i <- which(norm_key(sayfalar) == norm_key(hedef))
  if (length(i)) sayfalar[i[1]] else NA_character_
}

sayfa_matris <- function(path, sayfa) {
  tbl <- suppressMessages(read_excel(
    path, sheet = sayfa, col_names = FALSE, col_types = "text",
    range = cell_limits(c(1, 1), c(NA, NA))
  ))
  as.matrix(as.data.frame(tbl, stringsAsFactors = FALSE))
}

blok_isle <- function(m, h, son) {
  hatalar <- character(0)
  uyarilar <- character(0)
  
  baslik <- m[h, ]
  anahtar <- norm_key(baslik)
  adli <- which(!is.na(anahtar) & anahtar != "")
  
  yeni <- "koordinat" %in% anahtar[adli]
  duzen <- if (yeni) DUZEN_YENI else DUZEN_ESKI
  tablo <- sprintf("Table (header row %d, %s layout)", h, if (yeni) "post-2020" else "2016-2019")
  
  bulunan <- anahtar[adli]
  for (i in seq_len(max(length(duzen), length(bulunan)))) {
    uygun <- i <= length(duzen) && i <= length(bulunan) && bulunan[i] %in% duzen[[i]]$anahtar
    if (uygun) next
    if (i > length(bulunan)) {
      hatalar <- c(hatalar, sprintf("%s: column %d '%s' not found.", tablo, i, duzen[[i]]$ad))
    } else if (i > length(duzen)) {
      hatalar <- c(hatalar, sprintf("%s: unexpected extra column '%s' (cell %s).",
                                    tablo, str_squish(baslik[adli[i]]), hucre(h, adli[i])))
    } else {
      hatalar <- c(hatalar, sprintf("%s: the header of column %d should be '%s', found '%s' (cell %s).",
                                    tablo, i, duzen[[i]]$ad, str_squish(baslik[adli[i]]), hucre(h, adli[i])))
    }
  }
  if (length(hatalar)) return(list(hatalar = hatalar, uyarilar = uyarilar, df = NULL))
  
  satirlar <- if (h + 1L <= son) seq.int(h + 1L, son) else integer(0)
  
  veri_sutun <- adli
  bosluk <- setdiff(seq(min(adli), max(adli)), adli)
  if (length(bosluk) > 0) {
    izinli <- yeni && length(bosluk) == 1 &&
      isTRUE(anahtar[bosluk - 1L] == "amonyum_iyonu_mg_lt") &&
      isTRUE(anahtar[bosluk + 1L] == "nitrit_iyonu_mg_lt")
    if (!izinli) {
      hatalar <- c(hatalar, sprintf("%s: unexpected column(s) with an empty header in the header row: %s.",
                                    tablo, paste(excel_sutun(bosluk), collapse = ", ")))
      return(list(hatalar = hatalar, uyarilar = uyarilar, df = NULL))
    }
    if (length(satirlar) > 0 && any(!is_blank(m[satirlar, bosluk]))) {
      veri_sutun <- ifelse(adli > bosluk, adli - 1L, adli)
      uyarilar <- c(uyarilar, sprintf(
        "%s: the empty-header column %s contains data; data for the headers after column %s was assumed to sit one column to the left and was realigned.",
        tablo, excel_sutun(bosluk), excel_sutun(bosluk)))
    }
  }
  
  d <- as.data.frame(m[satirlar, veri_sutun, drop = FALSE], stringsAsFactors = FALSE)
  names(d) <- vapply(duzen, function(s) s$kanonik, character(1))
  rownames(d) <- NULL
  d$kaynak_satir <- as.integer(satirlar)
  
  ilvar <- if (nrow(d) > 0) !is_blank(d$il) else logical(0)
  icerik <- if (nrow(d) > 0) {
    Reduce(`|`, lapply(d[setdiff(names(d), "kaynak_satir")], function(x) !is_blank(x)))
  } else logical(0)
  yetim <- which(icerik & !ilvar)
  if (length(yetim) > 0) {
    uyarilar <- c(uyarilar, sprintf(
      "%s: in row(s) %s, 'İl' is empty but other cells contain data; these rows were skipped.",
      tablo, paste(head(d$kaynak_satir[yetim], 8), collapse = ", ")))
  }
  d <- d[ilvar, , drop = FALSE]
  
  zorunlu <- c("su_kaynagi", "istasyon", "yil", "donem")
  for (j in seq_along(duzen)) {
    s <- duzen[[j]]
    v <- d[[s$kanonik]]
    if (s$kanonik %in% zorunlu) {
      bos <- which(is_blank(v))
      if (length(bos) > 0) {
        hatalar <- c(hatalar, sprintf("'%s' sheet, cell %s: column '%s' cannot be empty.",
                                      ANALIZ_SAYFA, hucre(d$kaynak_satir[bos], veri_sutun[j]), s$ad))
      }
    }
    gecersiz <- which(!gecerli_mi(v, s$tip))
    if (length(gecersiz) > 0) {
      hatalar <- c(hatalar, sprintf(
        "'%s' sheet, cell %s: column '%s' expected a %s, found value: \"%s\".",
        ANALIZ_SAYFA, hucre(d$kaynak_satir[gecersiz], veri_sutun[j]), s$ad,
        TIP_ACIKLAMA[[s$tip]], kisalt(str_squish(v[gecersiz]))))
    }
  }
  
  d$sema <- rep(if (yeni) "2020_sonrasi" else "2020_oncesi", nrow(d))
  list(hatalar = hatalar, uyarilar = uyarilar, df = d)
}

analiz_oku <- function(path, sayfa) {
  m <- sayfa_matris(path, sayfa)
  if (nrow(m) < 2 || ncol(m) < 5) {
    return(list(hatalar = sprintf("The '%s' sheet is empty or too narrow (a header row and data rows are expected).", ANALIZ_SAYFA),
                uyarilar = character(0), df = NULL))
  }
  
  h_idx <- which(norm_key(m[, 1]) == "il")
  if (length(h_idx) == 0) {
    return(list(hatalar = sprintf("Header row not found in the '%s' sheet: column A must contain a header cell reading 'İl'.", ANALIZ_SAYFA),
                uyarilar = character(0), df = NULL))
  }
  
  sonuc <- lapply(seq_along(h_idx), function(j) {
    son <- if (j < length(h_idx)) h_idx[j + 1] - 1L else nrow(m)
    blok_isle(m, h_idx[j], son)
  })
  hatalar  <- as.character(unlist(lapply(sonuc, function(b) b$hatalar)))
  uyarilar <- as.character(unlist(lapply(sonuc, function(b) b$uyarilar)))
  
  df <- NULL
  if (length(hatalar) == 0) {
    df <- bind_rows(lapply(sonuc, function(b) b$df))
    if (nrow(df) == 0) {
      hatalar <- sprintf("No data rows found in the '%s' sheet.", ANALIZ_SAYFA)
    }
  }
  list(hatalar = hatalar, uyarilar = uyarilar, df = df)
}

koord_oku <- function(path, sayfa) {
  m <- sayfa_matris(path, sayfa)
  hatalar <- character(0)
  uyarilar <- character(0)
  
  if (ncol(m) < 5 || nrow(m) < 1) {
    return(list(hatalar = sprintf("The '%s' sheet needs at least 5 columns (C: water source, D: coordinate, E: station name).", KOORD_SAYFA),
                uyarilar = uyarilar, ref = NULL))
  }
  
  satir <- which(str_detect(m[, 4], "\\(\\s*-?[0-9]") %in% TRUE)
  if (length(satir) == 0) {
    return(list(hatalar = sprintf("No coordinate rows found in the '%s' sheet (column D should contain values formatted as '(degrees ; minutes ; seconds) - (degrees ; minutes ; seconds)').", KOORD_SAYFA),
                uyarilar = uyarilar, ref = NULL))
  }
  
  koord_metni <- str_squish(m[satir, 4])
  istasyon    <- str_squish(m[satir, 5])
  kaynak      <- str_squish(m[satir, 3])
  dms <- dms_to_decimal(koord_metni)
  
  gecersiz <- is.na(dms$enlem) | is.na(dms$boylam) | abs(dms$enlem) > 90 | abs(dms$boylam) > 180
  if (any(gecersiz)) {
    hatalar <- c(hatalar, sprintf(
      "'%s' sheet, cell %s: '%s' is not a valid coordinate; the format '(degrees ; minutes ; seconds) - (degrees ; minutes ; seconds)' is expected.",
      KOORD_SAYFA, hucre(satir[gecersiz], 4), kisalt(koord_metni[gecersiz])))
  }
  
  yok_ist <- is_blank(istasyon) | !(str_detect(istasyon, "\\p{L}") %in% TRUE)
  if (any(yok_ist)) {
    hatalar <- c(hatalar, sprintf("'%s' sheet, cell %s: a station name (text) was expected.",
                                  KOORD_SAYFA, hucre(satir[yok_ist], 5)))
  }
  yok_kay <- !is_blank(kaynak) & !(str_detect(kaynak, "\\p{L}") %in% TRUE)
  if (any(yok_kay)) {
    hatalar <- c(hatalar, sprintf("'%s' sheet, cell %s: the water source name must be text, found \"%s\".",
                                  KOORD_SAYFA, hucre(satir[yok_kay], 3), kisalt(kaynak[yok_kay])))
  }
  
  tekrar <- duplicated(norm_key(istasyon))
  if (any(tekrar)) {
    uyarilar <- c(uyarilar, sprintf(
      "The same station is defined more than once in the '%s' sheet (%s); the first definition was used.",
      KOORD_SAYFA, paste(unique(istasyon[tekrar]), collapse = ", ")))
  }
  
  ref <- tibble(
    su_kaynagi_kanonik = na_if(kaynak, ""),
    koordinat_metni    = koord_metni,
    istasyon_kanonik   = na_if(istasyon, ""),
    enlem              = dms$enlem,
    boylam             = dms$boylam
  )
  list(hatalar = hatalar, uyarilar = uyarilar, ref = ref)
}


clean_donem_label <- function(x) {
  x <- clean_txt(x)
  paren <- str_match(x, "\\(([^)]+)\\)")[, 2]
  ifelse(!is.na(paren), clean_txt(paren), x)
}

# Period labels are Turkish month names as they appear in the data; they stay as-is.
donem_no_from_label <- function(label, yil) {
  label <- str_to_title(label, locale = "tr")
  bastaki_no <- suppressWarnings(as.integer(str_extract(label, "^[0-9]+")))
  case_when(
    yil <= 2019 & label == "Şubat"         ~ 1L,
    yil <= 2019 & label == "Mayıs"         ~ 2L,
    yil <= 2019 & label == "Ağustos"       ~ 3L,
    yil <= 2019 & label == "Kasım"         ~ 4L,
    yil <= 2019 & bastaki_no %in% 1:4      ~ bastaki_no,
    yil == 2020 & label == "Mayıs"         ~ 1L,
    yil == 2020 & label == "Eylül"         ~ 2L,
    yil >= 2021 & label == "Ocak-Haziran"  ~ 1L,
    yil >= 2021 & label == "Temmuz-Aralık" ~ 2L,
    TRUE ~ NA_integer_
  )
}

temizle_veri <- function(df, koord_ref) {
  
  df <- df %>%
    mutate(
      il          = clean_txt(il) %>% str_to_upper(locale = "tr"),
      su_kaynagi  = clean_txt(su_kaynagi),
      istasyon    = clean_txt(istasyon),
      laboratuvar = clean_txt(laboratuvar) %>%
        str_replace_all("[.,]$", "") %>%
        str_squish(),
      yil         = as.integer(parse_num_tr(yil))
    )
  
  koord_ref <- koord_ref %>%
    mutate(match_key = norm_key(istasyon_kanonik)) %>%
    distinct(match_key, .keep_all = TRUE)
  
  df <- df %>%
    mutate(match_key = norm_key(istasyon)) %>%
    left_join(
      koord_ref %>% select(match_key, su_kaynagi_kanonik, istasyon_kanonik, enlem, boylam),
      by = "match_key"
    ) %>%
    mutate(
      istasyon_eslesti = !is.na(istasyon_kanonik),
      su_kaynagi = coalesce(su_kaynagi_kanonik, su_kaynagi),
      istasyon   = coalesce(istasyon_kanonik, istasyon)
    ) %>%
    select(-su_kaynagi_kanonik, -istasyon_kanonik, -match_key)
  
  df <- df %>%
    mutate(
      donem_ham    = donem,
      donem_etiket = clean_donem_label(donem),
      donem_no     = donem_no_from_label(donem_etiket, yil)
    ) %>%
    select(-donem)
  
  numeric_cols <- intersect(names(df), c(
    "sicaklik", "ph", "oksijen", "cinko", "demir", "bakir",
    "potasyum", "sulfat", "sulfit", "amonyum", "nitrit", "nitrat", "fosfat",
    "serbest_klor", "elektriksel_iletkenlik_s_cm", "askida_kati_madde_mg_l",
    "kimyasal_oksijen_ihtiyaci_mg_o2_l", "fekal_koliform_bakteri_sayisi_ems_100ml_kob_100ml"
  ))
  df <- df %>% mutate(across(all_of(numeric_cols), parse_num_tr))
  
  df <- df %>%
    mutate(
      numune_tarihi_ham = clean_txt(numune_tarihi_ham),
      numune_tarihi_aslinda_not = !is.na(numune_tarihi_ham) & numune_tarihi_ham != "" &
        !is_probable_date_string(numune_tarihi_ham),
      numune_notu = if_else(
        numune_tarihi_aslinda_not,
        if_else(is.na(numune_notu) | numune_notu == "",
                numune_tarihi_ham,
                paste(numune_tarihi_ham, numune_notu, sep = "; ")),
        numune_notu
      ),
      numune_tarihi = parse_date_tr(if_else(numune_tarihi_aslinda_not, NA_character_, numune_tarihi_ham))
    )
  
  # The patterns below match Turkish free-text sample notes in the data; they stay in Turkish.
  df <- df %>%
    mutate(
      numune_notu = clean_txt(numune_notu),
      not_tarih_metni = str_match(
        numune_notu,
        "(?i)al[ıi]nd[ıi][ğg][ıi].{0,15}[Tt]arih[ih]?\\s*[:i]?\\s*(\\d{1,2}[./,]\\d{1,2}[./,]\\d{4})"
      )[, 2],
      numune_tarihi = coalesce(numune_tarihi, parse_date_tr(not_tarih_metni)),
      numune_kod_no = str_match(
        numune_notu, "(?i)numune\\s*kod\\s*no\\s*[:.]?\\s*([0-9]{4}[-/][0-9]{2,3})"
      )[, 2],
      iletkenlik_deger = parse_num_tr(str_match(
        numune_notu,
        "(?i)iletkenlik[^0-9]{0,10}([0-9]{1,6}(?:[.,][0-9]{1,3})?)\\s*(m?S\\s*/\\s*(?:cm|m|M))"
      )[, 2]),
      iletkenlik_birim = str_match(
        numune_notu,
        "(?i)iletkenlik[^0-9]{0,10}[0-9]{1,6}(?:[.,][0-9]{1,3})?\\s*(m?S\\s*/\\s*(?:cm|m|M))"
      )[, 2],
      tuzluluk_deger = parse_num_tr(str_match(
        numune_notu, "(?i)tuzluluk[^0-9]{0,10}([0-9]{1,3}(?:[.,][0-9]{1,3})?)"
      )[, 2]),
      tuzluluk_birim = case_when(
        str_detect(numune_notu, "(?i)tuzluluk[^0-9]{0,10}%o|‰") ~ "‰",
        str_detect(numune_notu, "(?i)ppt")                       ~ "ppt",
        TRUE ~ NA_character_
      ),
      cinko_klor_olculemedi  = str_detect(numune_notu, "(?i)çinko.{0,40}klor.{0,40}yap[ıi]lama"),
      anlik_olcum_yapilamadi = str_detect(numune_notu, "(?i)anl[ıi]k.{0,40}(ölçüm|olcum).{0,40}yap[ıi]lama"),
      yeni_istasyon          = str_detect(numune_notu, "(?i)yeni eklenmiştir"),
      numune_alinamadi       = str_detect(numune_notu, "(?i)numunesi al[ıi]namam")
    ) %>%
    select(-not_tarih_metni) %>%
    rename(numune_notu_diger = numune_notu)
  
  if ("koordinat" %in% names(df)) {
    own_coords <- dms_to_decimal(df$koordinat)
    df <- df %>%
      mutate(
        enlem  = coalesce(own_coords$enlem, enlem),
        boylam = coalesce(own_coords$boylam, boylam)
      )
  }
  
  df %>%
    select(
      il, su_kaynagi, istasyon, istasyon_eslesti, enlem, boylam,
      laboratuvar, yil, donem_ham, donem_etiket, donem_no,
      any_of(c("sicaklik", "ph", "oksijen", "cinko", "demir", "bakir",
               "potasyum", "sulfat", "sulfit", "amonyum", "nitrit", "nitrat",
               "fosfat", "serbest_klor", "koku", "renk",
               "elektriksel_iletkenlik_s_cm", "askida_kati_madde_mg_l",
               "kimyasal_oksijen_ihtiyaci_mg_o2_l",
               "fekal_koliform_bakteri_sayisi_ems_100ml_kob_100ml")),
      numune_tarihi, numune_kod_no,
      iletkenlik_deger, iletkenlik_birim, tuzluluk_deger, tuzluluk_birim,
      cinko_klor_olculemedi, anlik_olcum_yapilamadi, yeni_istasyon, numune_alinamadi,
      numune_notu_diger,
      sema, kaynak_satir
    ) %>%
    arrange(yil, donem_no, istasyon) %>%
    mutate(veri_id = paste(istasyon, yil, donem_no, kaynak_satir, sep = "__"))
}

PARAM_TANIM <- tribble(
  ~col,                                                 ~etiket,                                 ~birim,
  "sicaklik",                                            "Temperature",                           "°C",
  "ph",                                                  "pH",                                    "",
  "oksijen",                                             "Dissolved Oxygen",                      "mg/L",
  "cinko",                                               "Zinc",                                  "mg/L",
  "demir",                                               "Iron",                                  "mg/L",
  "bakir",                                               "Copper",                                "mg/L",
  "potasyum",                                            "Potassium",                             "mg/L",
  "sulfat",                                              "Sulfate",                               "mg/L",
  "sulfit",                                              "Sulfite",                               "mg/L",
  "amonyum",                                             "Ammonium",                              "mg/L",
  "nitrit",                                              "Nitrite",                               "mg/L",
  "nitrat",                                              "Nitrate",                               "mg/L",
  "fosfat",                                              "Phosphate",                             "mg/L",
  "serbest_klor",                                        "Free Chlorine",                         "mg/L",
  "elektriksel_iletkenlik_s_cm",                         "Electrical Conductivity",               "µS/cm",
  "askida_kati_madde_mg_l",                              "Suspended Solids",                      "mg/L",
  "kimyasal_oksijen_ihtiyaci_mg_o2_l",                   "COD (Chemical Oxygen Demand)",          "mg O2/L",
  "fekal_koliform_bakteri_sayisi_ems_100ml_kob_100ml",   "Fecal Coliform Count",                  "MPN/100mL",
  "tuzluluk_deger",                                      "Salinity (from sample note)",           "",
  "iletkenlik_deger",                                    "Conductivity (from sample note)",       ""
)

hazirla_paket <- function(df_temiz) {
  param_meta <- PARAM_TANIM %>%
    filter(col %in% names(df_temiz)) %>%
    filter(map_lgl(col, ~ any(is.finite(df_temiz[[.x]]))))
  
  df_map <- df_temiz %>% filter(!is.na(enlem), !is.na(boylam))
  
  list(
    df = df_temiz,
    df_map = df_map,
    param_meta = param_meta,
    param_choices = setNames(
      param_meta$col,
      paste0(param_meta$etiket, ifelse(param_meta$birim == "", "", paste0(" (", param_meta$birim, ")")))
    ),
    param_label = setNames(param_meta$etiket, param_meta$col),
    param_birim = setNames(param_meta$birim, param_meta$col),
    yil_choices = sort(unique(df_map$yil[!is.na(df_map$yil)])),
    donem_choices = df_map %>%
      filter(!is.na(donem_etiket)) %>%
      distinct(donem_no, donem_etiket) %>%
      arrange(donem_no) %>%
      pull(donem_etiket) %>%
      unique(),
    kaynak_choices = sort(unique(df_map$su_kaynagi[!is.na(df_map$su_kaynagi)]))
  )
}

yukle_ve_dogrula <- function(path, dosya_adi) {
  red <- function(hatalar, uyarilar = character(0)) {
    list(ok = FALSE, dosya = dosya_adi, hatalar = hatalar, uyarilar = uyarilar, paket = NULL, ozet = NULL)
  }
  uyarilar <- character(0)
  
  if (!str_detect(str_to_lower(dosya_adi), "\\.xlsx?$")) {
    return(red("Unsupported file type: only Excel files (.xlsx / .xls) can be uploaded."))
  }
  sayfalar <- tryCatch(excel_sheets(path), error = function(e) NULL)
  if (is.null(sayfalar)) {
    return(red("Could not read the file: it is not a valid Excel workbook or the file is corrupted."))
  }
  
  analiz_ad <- sayfa_bul(sayfalar, ANALIZ_SAYFA)
  koord_ad  <- sayfa_bul(sayfalar, KOORD_SAYFA)
  eksik <- c(if (is.na(analiz_ad)) ANALIZ_SAYFA, if (is.na(koord_ad)) KOORD_SAYFA)
  if (length(eksik) > 0) {
    return(red(sprintf("Required sheet(s) not found: %s. Sheets in the file: %s.",
                       paste0("'", eksik, "'", collapse = ", "),
                       paste0("'", str_squish(sayfalar), "'", collapse = ", "))))
  }
  if (is.na(sayfa_bul(sayfalar, PARAM_SAYFA))) {
    uyarilar <- c(uyarilar, sprintf("The '%s' sheet was not found (the app does not use this sheet; it exists only for documentation in the reference file).", PARAM_SAYFA))
  }
  
  hata_sonucu <- function(e, sayfa) {
    list(hatalar = sprintf("An error occurred while reading the '%s' sheet: %s", sayfa, conditionMessage(e)),
         uyarilar = character(0), df = NULL, ref = NULL)
  }
  analiz <- tryCatch(analiz_oku(path, analiz_ad), error = function(e) hata_sonucu(e, ANALIZ_SAYFA))
  koord  <- tryCatch(koord_oku(path, koord_ad),  error = function(e) hata_sonucu(e, KOORD_SAYFA))
  
  hatalar  <- c(analiz$hatalar, koord$hatalar)
  uyarilar <- c(uyarilar, analiz$uyarilar, koord$uyarilar)
  if (length(hatalar) > 0) return(red(hatalar, uyarilar))
  
  df_temiz <- tryCatch(temizle_veri(analiz$df, koord$ref), error = function(e) e)
  if (inherits(df_temiz, "error")) {
    return(red(paste("An unexpected error occurred while processing the data:", conditionMessage(df_temiz)), uyarilar))
  }
  
  paket <- hazirla_paket(df_temiz)
  if (nrow(paket$df_map) == 0) {
    return(red("There are no records with coordinates to show on the map: no station name matched the 'koordinatlar' sheet and the records have no valid coordinates.", uyarilar))
  }
  if (nrow(paket$param_meta) == 0) {
    return(red("No numeric parameters to display were found (all measurement columns are empty).", uyarilar))
  }
  
  eslesmeyen <- df_temiz %>% filter(is.na(enlem) | is.na(boylam)) %>% distinct(istasyon) %>% pull(istasyon)
  if (length(eslesmeyen) > 0) {
    uyarilar <- c(uyarilar, sprintf(
      "Station(s) without coordinates will not be shown on the map: %s.",
      paste(head(eslesmeyen, 6), collapse = ", ")))
  }
  n_donem_yok <- sum(is.na(df_temiz$donem_no))
  if (n_donem_yok > 0) {
    uyarilar <- c(uyarilar, sprintf("%d record(s) have an unrecognized period label (period number left empty).", n_donem_yok))
  }
  
  yillar <- range(df_temiz$yil, na.rm = TRUE)
  ozet <- sprintf("%d records, %d stations, years %d-%d",
                  nrow(df_temiz), n_distinct(df_temiz$istasyon), yillar[1], yillar[2])
  
  list(ok = TRUE, dosya = dosya_adi, hatalar = character(0), uyarilar = uyarilar, paket = paket, ozet = ozet)
}


format_yardimi <- function() {
  liste <- function(duzen) {
    paste(vapply(duzen, function(s) paste0(s$ad, " [", TIP_KISA[[s$tip]], "]"), character(1)), collapse = "; ")
  }
  tags$details(
    tags$summary("Expected file format"),
    tags$div(
      style = "font-size:12px; margin-top:6px;",
      p("The Excel workbook must contain the ", strong("'analiz sonuçları'"), " and ", strong("'koordinatlar'"),
        " sheets (the 'parametreler' sheet is optional)."),
      p(strong("'analiz sonuçları':"), " each table starts with a header row whose first cell is 'İl'. ",
        "Header names and their order must exactly match one of the two layouts below, ",
        "and cell values must be of the type given in square brackets."),
      p(strong("2016-2019 layout: "), liste(DUZEN_ESKI), "."),
      p(strong("Post-2020 layout: "), liste(DUZEN_YENI), "."),
      p(strong("'koordinatlar':"), " column C is the water source, column D is the coordinate in the format '(degrees ; minutes ; seconds) - ",
        "(degrees ; minutes ; seconds)', and column E is the station name.")
    )
  )
}

ui <- navbarPage(
  title = "Water Data Quality Monitoring",
  theme = NULL,
  id = "ana_nav",
  
  tabPanel(
    "Map",
    sidebarLayout(
      sidebarPanel(
        width = 3,
        h4("Upload Data"),
        fileInput("dosya", NULL, accept = c(".xlsx", ".xls"),
                  buttonLabel = "Choose file...", placeholder = "Water Data Excel file"),
        uiOutput("yukleme_durumu"),
        format_yardimi(),
        hr(),
        h4("Filters"),
        selectInput("f_yil", "Year", choices = "All", selected = "All"),
        selectInput("f_donem", "Period", choices = "All", selected = "All"),
        selectInput("f_kaynak", "Water Source", choices = "All", selected = "All"),
        hr(),
        h4("Parameter to Show on Map"),
        selectInput("secili_param", NULL, choices = c("Upload a file first" = "")),
        helpText("The color scale changes according to this parameter. If a ",
                 "station has more than one measurement under the current filters, ",
                 "the point color shows the mean value; clicking a point opens a ",
                 "small info box on the map. The distribution charts below ",
                 "update automatically according to the filters above; the most ",
                 "detailed filter you leave on 'All' is used as the grouping ",
                 "in the box plot."),
        helpText(em("Note: Salinity and Conductivity values were ",
                    "parsed from free-text notes; their units can vary from record ",
                    "to record (‰, ppt, mS/cm, mS/m, etc.), so they are shown here ",
                    "without units."))
      ),
      mainPanel(
        width = 9,
        leafletOutput("harita", height = 520),
        br(),
        conditionalPanel(
          condition = "!output.veri_hazir",
          wellPanel(
            style = "text-align:center; padding:30px;",
            h4("No data uploaded yet"),
            p("To get started, upload an Excel file in the Water Data format using the panel on the left. ",
              "If the file does not match the expected format, the reasons are listed here and in the box on the left.")
          )
        ),
        conditionalPanel(
          condition = "output.veri_hazir",
          h4(textOutput("detay_baslik")),
          fluidRow(
            column(4, tableOutput("dagilim_ozet")),
            column(8,
                   fluidRow(
                     column(6, plotOutput("dagilim_histogram", height = 320)),
                     column(6, plotOutput("dagilim_boxplot", height = 320))
                   )
            )
          )
        )
      )
    )
  ),
  
  tabPanel(
    "Additional Info",
    fluidPage(
      br(),
      wellPanel(
        style = "text-align:center; padding:60px;",
        icon("circle-info", style = "font-size:48px; color:#999;"),
        h3("Coming soon"),
        p(em("PlaceHolder"))
      )
    )
  )
)


server <- function(input, output, session) {
  
  veri  <- reactiveVal(NULL)
  durum <- reactiveVal(NULL)
  
  output$veri_hazir <- reactive(!is.null(veri()))
  outputOptions(output, "veri_hazir", suspendWhenHidden = FALSE)
  
  observeEvent(input$dosya, {
    f <- input$dosya
    sonuc <- withProgress(message = "Validating and processing file...", value = 0.5, {
      yukle_ve_dogrula(f$datapath, f$name)
    })
    
    sonuc$onceki <- if (!isTRUE(sonuc$ok) && !is.null(veri())) veri()$dosya else NULL
    durum(sonuc[c("ok", "dosya", "hatalar", "uyarilar", "ozet", "onceki")])
    
    if (isTRUE(sonuc$ok)) {
      paket <- sonuc$paket
      paket$dosya <- sonuc$dosya
      veri(paket)
      updateSelectInput(session, "f_yil",    choices = c("All", paket$yil_choices),    selected = "All")
      updateSelectInput(session, "f_donem",  choices = c("All", paket$donem_choices),  selected = "All")
      updateSelectInput(session, "f_kaynak", choices = c("All", paket$kaynak_choices), selected = "All")
      updateSelectInput(session, "secili_param", choices = paket$param_choices,
                        selected = paket$param_choices[[1]])
    }
  })
  
  output$yukleme_durumu <- renderUI({
    d <- durum()
    if (is.null(d)) return(NULL)
    
    uyari_kutusu <- if (length(d$uyarilar) > 0) {
      div(class = "alert alert-warning", style = "padding:8px; font-size:12px;",
          strong("Warnings"),
          tags$ul(style = "padding-left:18px; margin-bottom:0;",
                  lapply(head(d$uyarilar, 8), tags$li)),
          if (length(d$uyarilar) > 8) p(sprintf("... and %d more warning(s).", length(d$uyarilar) - 8)))
    }
    
    if (isTRUE(d$ok)) {
      tagList(
        div(class = "alert alert-success", style = "padding:8px; font-size:12px;",
            strong("Loaded: "), d$dosya, br(), d$ozet),
        uyari_kutusu
      )
    } else {
      div(class = "alert alert-danger", style = "padding:8px; font-size:12px;",
          strong("File rejected: "), d$dosya, br(),
          "The file does not match the expected Water Data format:",
          tags$ul(style = "padding-left:18px; margin-bottom:4px;",
                  lapply(head(d$hatalar, 12), tags$li)),
          if (length(d$hatalar) > 12) p(sprintf("... and %d more error(s).", length(d$hatalar) - 12)),
          if (!is.null(d$onceki)) p(em("The previous file (", d$onceki, ") is still being displayed.")),
          uyari_kutusu)
    }
  })
  
  aktif_param <- reactive({
    v <- veri()
    p <- input$secili_param
    req(v, p, p %in% v$param_meta$col)
    p
  })
  
  filtered_df <- reactive({
    v <- veri()
    req(v, input$f_yil, input$f_donem, input$f_kaynak)
    d <- v$df_map
    if (input$f_yil != "All")    d <- d %>% filter(yil == as.integer(input$f_yil))
    if (input$f_donem != "All")  d <- d %>% filter(donem_etiket == input$f_donem)
    if (input$f_kaynak != "All") d <- d %>% filter(su_kaynagi == input$f_kaynak)
    d
  })
  
  map_points <- reactive({
    param <- aktif_param()
    d <- filtered_df()
    if (nrow(d) == 0) {
      return(tibble(istasyon = character(0), enlem = numeric(0), boylam = numeric(0),
                    deger = numeric(0), n_gecerli = integer(0), n_toplam = integer(0)))
    }
    d %>%
      group_by(istasyon) %>%
      summarise(
        enlem     = mean(enlem),
        boylam    = mean(boylam),
        deger     = mean(.data[[param]], na.rm = TRUE),
        n_gecerli = sum(is.finite(.data[[param]])),
        n_toplam  = n(),
        .groups   = "drop"
      ) %>%
      mutate(deger = ifelse(is.nan(deger), NA_real_, deger))
  })
  
  pal <- reactive({
    param <- aktif_param()
    vals <- veri()$df_map[[param]]
    vals <- vals[is.finite(vals)]
    if (length(vals) == 0) {
      return(colorNumeric("viridis", domain = c(0, 1), na.color = "#B0B0B0"))
    }
    rng <- range(vals)
    if (rng[1] == rng[2]) rng <- rng + c(-1, 1)
    colorNumeric("viridis", domain = rng, na.color = "#B0B0B0")
  })
  
  output$harita <- renderLeaflet({
    leaflet() %>%
      addTiles() %>%
      setView(lng = 35, lat = 39, zoom = 6)
  })
  
  observeEvent(veri(), {
    d <- veri()$df_map
    lng <- range(d$boylam)
    lat <- range(d$enlem)
    if (lng[1] == lng[2]) lng <- lng + c(-0.05, 0.05)
    if (lat[1] == lat[2]) lat <- lat + c(-0.05, 0.05)
    leafletProxy("harita") %>% fitBounds(lng[1], lat[1], lng[2], lat[2])
  })
  
  observe({
    v <- veri()
    param <- aktif_param()
    pts <- map_points()
    palette_fun <- pal()
    etiket <- v$param_label[[param]]
    birim  <- v$param_birim[[param]]
    
    proxy <- leafletProxy("harita") %>% clearMarkers() %>% clearControls()
    
    if (nrow(pts) > 0) {
      proxy <- proxy %>%
        addCircleMarkers(
          data = pts,
          lng = ~boylam, lat = ~enlem,
          layerId = ~istasyon,
          radius = 9,
          stroke = TRUE, color = "#333333", weight = 1,
          fillColor = ~palette_fun(deger),
          fillOpacity = 0.85,
          label = ~paste0(
            istasyon, " — ", etiket, ": ",
            ifelse(is.na(deger), "no data", paste0(round(deger, 2), " ", birim)),
            " (", n_gecerli, "/", n_toplam, " records have this parameter)"
          ),
          popup = ~paste0(
            "<b>", istasyon, "</b><br/>",
            etiket, ": ",
            ifelse(is.na(deger), "no data", paste0(round(deger, 2), " ", birim)), "<br/>",
            "Records with this parameter: ", n_gecerli, " / ", n_toplam,
            " (total records under the current filters)"
          )
        )
    }
    
    if (any(is.finite(pts$deger))) {
      proxy <- proxy %>%
        addLegend(
          position = "bottomright",
          pal = palette_fun,
          values = pts$deger,
          title = paste0(etiket, ifelse(birim == "", "", paste0(" (", birim, ")"))),
          na.label = "No data"
        )
    }
  })
  
  grup_degiskeni <- reactive({
    req(input$f_kaynak, input$f_donem, input$f_yil)
    if (input$f_kaynak == "All") return("su_kaynagi")
    if (input$f_donem == "All")  return("donem_etiket")
    if (input$f_yil == "All")    return("yil")
    "istasyon"
  })
  
  grup_etiketi <- reactive({
    switch(grup_degiskeni(),
           su_kaynagi   = "Water Source",
           donem_etiket = "Period",
           yil          = "Year",
           istasyon     = "Station")
  })
  
  output$detay_baslik <- renderText({
    param <- aktif_param()
    paste0("Parameter Distribution: ", veri()$param_label[[param]],
           "  |  Box plot grouping: ", grup_etiketi(),
           " (chosen automatically from the current filters)")
  })
  
  output$dagilim_ozet <- renderTable({
    param <- aktif_param()
    x <- filtered_df()[[param]]
    x <- x[is.finite(x)]
    validate(need(length(x) > 0, "No data for this parameter under the current filters."))
    data.frame(
      "N"        = length(x),
      "Mean"     = round(mean(x), 3),
      "Median"   = round(median(x), 3),
      "Std. Dev." = round(sd(x), 3),
      "Min"      = round(min(x), 3),
      "Max"      = round(max(x), 3),
      check.names = FALSE
    )
  }, striped = TRUE, bordered = TRUE, width = "100%")
  
  output$dagilim_histogram <- renderPlot({
    param <- aktif_param()
    etiket <- veri()$param_label[[param]]
    birim  <- veri()$param_birim[[param]]
    d <- filtered_df() %>% filter(is.finite(.data[[param]]))
    validate(need(nrow(d) > 0, "No data under these filters."))
    
    ggplot(d, aes(x = .data[[param]])) +
      geom_histogram(bins = min(20, max(5, nrow(d))), fill = "#2c7fb8", color = "white") +
      geom_vline(xintercept = mean(d[[param]], na.rm = TRUE),
                 linetype = "dashed", color = "firebrick") +
      labs(title = paste0(etiket, " Distribution (Histogram)"),
           x = paste0(etiket, ifelse(birim == "", "", paste0(" (", birim, ")"))),
           y = "Frequency") +
      theme_minimal(base_size = 13)
  })
  
  output$dagilim_boxplot <- renderPlot({
    param <- aktif_param()
    grup   <- grup_degiskeni()
    etiket <- veri()$param_label[[param]]
    birim  <- veri()$param_birim[[param]]
    
    d <- filtered_df() %>% filter(is.finite(.data[[param]]), !is.na(.data[[grup]]))
    validate(need(nrow(d) > 0, "No data under these filters."))
    d[[grup]] <- as.factor(d[[grup]])
    
    ggplot(d, aes(x = .data[[grup]], y = .data[[param]], fill = .data[[grup]])) +
      geom_boxplot(show.legend = FALSE) +
      labs(title = paste0(etiket, " - Box Plot by ", grup_etiketi()),
           x = NULL,
           y = paste0(etiket, ifelse(birim == "", "", paste0(" (", birim, ")")))) +
      theme_minimal(base_size = 13) +
      theme(axis.text.x = element_text(angle = 40, hjust = 1))
  })
}

parse_num_tr <- function(x) {
  y <- str_squish(as.character(x))
  y <- str_replace(y, "^[<>]\\s*", "")
  sci <- str_detect(y, "^[-+]?[0-9]+([.,][0-9]+)?[eE][-+]?[0-9]+$") %in% TRUE
  out <- rep(NA_real_, length(y))
  out[sci] <- as.numeric(str_replace(y[sci], ",", "."))
  z <- str_replace_all(y[!sci], "[^0-9,.\\-]", "")
  out[!sci] <- suppressWarnings(as.numeric(fix_multi_separator(z)))
  out
}

SAYFA_EN <- setNames(c("analysis results", "coordinates", "parameters"),
                     c(ANALIZ_SAYFA, KOORD_SAYFA, PARAM_SAYFA))
sayfa_bul <- function(sayfalar, hedef) {
  i <- which(norm_key(sayfalar) %in% norm_key(c(hedef, SAYFA_EN[[hedef]])))
  if (length(i)) sayfalar[i[1]] else NA_character_
}

BASLIK <- c(
  "Province" = "İl", "Water Source" = "Su Kaynağı", "Station" = "İstasyon",
  "Coordinate" = "Koordinat", "Laboratory" = "Laboratuvar", "Year" = "Yıl", "Period" = "Dönem",
  "Temperature" = "Sıcaklık", "Temperature (°C)" = "Sıcaklık (°C)", "pH" = "Ph",
  "Oxygen" = "Oksijen", "Zinc" = "Çinko", "Iron" = "Demir", "Copper" = "Bakır",
  "Potassium" = "Potasyum", "Sulfate" = "Sülfat", "Sulfite" = "Sülfit",
  "Ammonium" = "Amonyum", "Nitrite" = "Nitrit", "Nitrate" = "Nitrat",
  "Phosphate" = "Fosfat", "Free Chlorine" = "Serbest Klor",
  "Dissolved Oxygen (mg/L)" = "Çözünmüş Oksijen (mg/L)", "Odor" = "Koku", "Color" = "Renk",
  "Electrical Conductivity (µS/cm)" = "Elektriksel İletkenlik (µS/cm)",
  "Suspended Solids (mg/L)" = "Askıda Katı Madde (mg/L)",
  "Ammonium Ion (mg/L)" = "Amonyum İyonu (mg/lt)",
  "Nitrite Ion (mg/L)" = "Nitrit İyonu (mg/lt)",
  "Nitrate Ion (mg/L)" = "Nitrat İyonu (mg/lt)",
  "Chemical Oxygen Demand (mg O2/L)" = "Kimyasal Oksijen İhtiyacı (mg O2/L)",
  "Fecal Coliform Count (MPN/100mL, CFU/100mL)" =
    "Fekal Koliform Bakteri Sayısı (EMS/100mL, Kob/100mL)",
  "Sampling Date" = "Numune Alım Tarihi", "Sample Note" = "Numune Notu"
)
NOT_EN <- c("(?i)conductivity" = "iletkenlik", "(?i)salinity" = "tuzluluk",
            "(?i)sample code no" = "numune kod no", "(?i)sampling date" = "alındığı tarih")

sayfa_matris_tr <- sayfa_matris
sayfa_matris <- function(path, sayfa) {
  m <- sayfa_matris_tr(path, sayfa)
  for (h in which(norm_key(m[, 1]) %in% c("il", "province"))) {
    i <- match(norm_key(m[h, ]), norm_key(names(BASLIK)))
    new_layout <- any(norm_key(m[h, ]) %in% c("coordinate", "koordinat"))
    m[h, !is.na(i)] <- unname(BASLIK[i[!is.na(i)]])
    # the 2016-2019 layout has its own name for the sampling date
    if (!new_layout) m[h, norm_key(m[h, ]) == "numune_alim_tarihi"] <- "Numune Alma Tarihi"
  }
  for (p in names(NOT_EN)) m[] <- str_replace_all(m, p, NOT_EN[[p]])
  m
}

AYLAR <- c(ocak = "January", subat = "February", mart = "March", nisan = "April",
           mayis = "May", haziran = "June", temmuz = "July", agustos = "August",
           eylul = "September", ekim = "October", kasim = "November", aralik = "December")

clean_donem_label <- function(x) {
  x <- clean_txt(x)
  p <- str_match(x, "\\(([^)]+)\\)")[, 2]
  x <- ifelse(is.na(p), x, clean_txt(p))
  vapply(x, function(s) {
    if (is.na(s)) return(NA_character_)
    k <- str_split(norm_key(s), "_")[[1]]
    en <- ifelse(k %in% names(AYLAR), AYLAR[k], k)
    en <- ifelse(en %in% tolower(AYLAR), str_to_title(en, locale = "en"), en)
    if (all(en %in% AYLAR)) paste(en, collapse = "-") else s
  }, character(1), USE.NAMES = FALSE)
}

donem_no_from_label <- function(label, yil) {
  k <- norm_key(label)
  n <- suppressWarnings(as.integer(str_extract(label, "^[0-9]+")))
  case_when(
    yil <= 2019 & k == "february" ~ 1L, yil <= 2019 & k == "may" ~ 2L,
    yil <= 2019 & k == "august" ~ 3L, yil <= 2019 & k == "november" ~ 4L,
    yil <= 2019 & n %in% 1:4 ~ n,
    yil == 2020 & k == "may" ~ 1L, yil == 2020 & k == "september" ~ 2L,
    yil >= 2021 & k == "january_june" ~ 1L, yil >= 2021 & k == "july_december" ~ 2L,
    TRUE ~ NA_integer_
  )
}

analiz_oku_tr <- analiz_oku
analiz_oku <- function(path, sayfa) {
  r <- analiz_oku_tr(path, sayfa)
  if (!is.null(r$df)) {
    n <- sum(str_detect(unlist(r$df), "^\\s*[<>]\\s*[0-9]"), na.rm = TRUE)
    if (n > 0) r$uyarilar <- c(r$uyarilar, sprintf(
      "%d value(s) marked '<' or '>' are used at the limit itself; means and tests may be biased.", n))
  }
  r
}

ozet_ci <- function(x, level) {
  x <- sort(x[is.finite(x)]); n <- length(x)
  if (n < 3) return(data.frame(Note = "At least 3 values are needed."))
  t_ci <- if (sd(x) > 0) t.test(x, conf.level = level)$conf.int else c(x[1], x[1])
  k <- qbinom((1 - level) / 2, n, 0.5)
  med <- if (k >= 1) sprintf("%.3f to %.3f", x[k], x[n - k + 1]) else "sample too small"
  data.frame(Statistic = c("N", "Mean", "Mean CI", "Median", "Median CI"),
             Value = c(n, sprintf("%.3f", mean(x)), sprintf("%.3f to %.3f", t_ci[1], t_ci[2]),
                       sprintf("%.3f", median(x)), med))
}

karsilastir <- function(d, param, grup, level) {
  d <- d[is.finite(d[[param]]) & !is.na(d[[grup]]), ]
  d$g <- as.character(d[[grup]]); d$y <- d[[param]]
  if (n_distinct(d$g) < 2) return("Need at least 2 groups. Set more filters to 'All'.")
  alpha <- 1 - level
  verdict <- function(p) sprintf("p = %.4g: %s at alpha = %.2f.", p,
                                 if (p < alpha) "evidence of a difference" else "no clear evidence of a difference", alpha)
  if (grup %in% c("yil", "donem_etiket")) {
    # same stations over time, so compare within station
    w <- tapply(d$y, list(d$istasyon, d$g), median)
    w <- w[complete.cases(w), , drop = FALSE]
    if (nrow(w) < 5) return("Fewer than 5 stations have data in every group; no test run.")
    if (ncol(w) == 2) {
      p <- suppressWarnings(wilcox.test(w[, 1], w[, 2], paired = TRUE)$p.value)
      test <- "Paired Wilcoxon test"
    } else {
      p <- friedman.test(w)$p.value; test <- "Friedman test"
    }
    if (!is.finite(p)) return("The values are identical; no test is possible.")
    return(paste0(test, " on ", nrow(w), " stations.\n", verdict(p)))
  }
  if (grup == "su_kaynagi") d <- d %>% group_by(g, istasyon) %>% summarise(y = median(y), .groups = "drop")
  n <- table(d$g); d <- d[d$g %in% names(n)[n >= 3], ]
  if (n_distinct(d$g) < 2) return("Need 2 or more groups with at least 3 independent values each.")
  p <- kruskal.test(d$y, factor(d$g))$p.value
  if (!is.finite(p)) return("The values are identical; no test is possible.")
  out <- paste0("Kruskal-Wallis test (groups with n >= 3).\n", verdict(p))
  if (n_distinct(d$g) > 2 && p < alpha) {
    pw <- suppressWarnings(pairwise.wilcox.test(d$y, d$g, p.adjust.method = "holm"))$p.value
    out <- paste0(out, "\n\nPairwise p-values (Holm adjusted):\n",
                  paste(capture.output(print(signif(pw, 3), na.print = "")), collapse = "\n"))
  }
  out
}

egilim <- function(d, param) {
  d <- d[is.finite(d[[param]]), ]
  if (!nrow(d)) return("No data.")
  s <- aggregate(d[[param]], list(st = d$istasyon, yil = d$yil), median)
  a <- aggregate(s$x, list(yil = s$yil), median)
  if (nrow(a) < 4 || n_distinct(a$x) < 2) return("Need at least 4 years with varying values (set Year to 'All').")
  k <- suppressWarnings(cor.test(a$yil, a$x, method = "kendall"))
  ij <- combn(nrow(a), 2)
  slope <- median((a$x[ij[2, ]] - a$x[ij[1, ]]) / (a$yil[ij[2, ]] - a$yil[ij[1, ]]))
  sprintf("Mann-Kendall type trend on %d annual medians.\ntau = %.2f, p = %.4g\nTheil-Sen slope = %.4g units per year\nSeasonality and changes in sampled stations are not adjusted for.",
          nrow(a), k$estimate, k$p.value, slope)
}

server_ek <- function(input, output, session) {
  server(input, output, session)
  paket <- reactiveVal(NULL)
  observeEvent(input$dosya, {
    r <- yukle_ve_dogrula(input$dosya$datapath, input$dosya$name)
    if (r$ok) paket(r$paket)
  })
  removeTab("ana_nav", "Additional Info")
  appendTab("ana_nav", tabPanel("Inference", fluidPage(
    p("Uses the parameter and filters chosen on the Map tab."),
    selectInput("inf_grup", "Compare by", c("Water Source" = "su_kaynagi", "Station" = "istasyon",
                                            "Year" = "yil", "Period" = "donem_etiket")),
    selectInput("inf_level", "Confidence level", c("90%" = 0.9, "95%" = 0.95, "99%" = 0.99), 0.95),
    h4("Confidence intervals"), tableOutput("inf_ci"),
    p(em("These intervals treat samples as independent; repeated visits to a station can make them too narrow.")),
    h4("Group comparison"), verbatimTextOutput("inf_test"),
    h4("Trend over years"), verbatimTextOutput("inf_trend")
  )))
  veri_f <- reactive({
    v <- paket(); req(v, input$secili_param %in% v$param_meta$col)
    d <- v$df_map
    if (input$f_yil != "All") d <- filter(d, yil == as.integer(input$f_yil))
    if (input$f_donem != "All") d <- filter(d, donem_etiket == input$f_donem)
    if (input$f_kaynak != "All") d <- filter(d, su_kaynagi == input$f_kaynak)
    d
  })
  param <- reactive({
    validate(need(!input$secili_param %in% c("tuzluluk_deger", "iletkenlik_deger"),
                  "Mixed units: inference is disabled for this parameter."))
    input$secili_param
  })
  output$inf_ci <- renderTable(ozet_ci(veri_f()[[param()]], as.numeric(input$inf_level)))
  output$inf_test <- renderText(karsilastir(veri_f(), param(), input$inf_grup, as.numeric(input$inf_level)))
  output$inf_trend <- renderText(egilim(veri_f(), param()))
}

shinyApp(ui, server_ek)
