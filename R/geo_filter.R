# Geographic filter for get_itapop() ------------------------------------------

# Returns the 2026 municipality codes selected by the `region`, `province` and
# `municipality` arguments, or NULL when none of them is given. Values within one
# argument are combined as a union, and the arguments as an intersection.
resolve_geo_filter <- function(region = NULL, province = NULL, municipality = NULL) {
  if (is.null(region) && is.null(province) && is.null(municipality)) return(NULL)
  mun <- itapop_table("municipalities")
  keep <- rep(TRUE, nrow(mun))

  if (!is.null(region)) {
    reg <- itapop_table("regions")
    codes <- match_values(region, "region", "region", reg$region_code, list(reg$region_name))
    keep <- keep & mun$region_code %in% codes
  }
  if (!is.null(province)) {
    prov <- itapop_table("provinces")
    codes <- match_values(province, "province", "province", prov$province_code,
                          list(prov$province_name, prov$province_abbreviation),
                          convert = check_new_sardinian_provinces)
    keep <- keep & mun$province_code %in% codes
  }
  if (!is.null(municipality)) {
    codes <- match_values(municipality, "municipality", "municipality", mun$municipality_code,
                          list(mun$municipality_name, mun$municipality_name_full),
                          convert = convert_new_sardinian_codes, province_code = mun$province_code,
                          allowed = mun$municipality_code[keep])
    keep <- keep & mun$municipality_code %in% codes
  }

  if (!any(keep)) {
    stop("No municipality matches all of `region`, `province` and `municipality` together.", call. = FALSE)
  }
  mun$municipality_code[keep]
}

# Province codes that ISTAT SITUAS assigns to Sardinia from 1 January 2026. The
# population files, and therefore `{itapop}`, still use the previous provinces.
new_sardinian_provinces <- 112:119

# Except for Oristano, the new provinces have different boundaries from the
# previous ones, so their codes are not converted but refused with an explanation.
# Other codes are returned unchanged.
check_new_sardinian_provinces <- function(x) {
  new <- unique(x[x %in% new_sardinian_provinces])
  if (length(new)) {
    prov <- itapop_table("provinces")
    prov <- prov[prov$region_code == 20L, ]
    stop(sprintf(paste0("Province code(s) %s in `province` belong to the new Sardinian provinces, which are not ",
                        "available: the 2026 ISTAT population files still use the previous ones (%s). ",
                        "Use those, or select municipalities with `municipality`."),
                 paste(new, collapse = ", "),
                 paste(prov$province_code, prov$province_name, collapse = ", ")), call. = FALSE)
  }
  x
}

# Converts the new Sardinian municipality codes to those of the population
# files. Every other value is returned unchanged.
convert_new_sardinian_codes <- function(x) {
  is_new <- (x %/% 1000) %in% new_sardinian_provinces
  if (!any(is_new)) return(x)
  cw <- itapop_table("municipality_crosswalk")
  target <- cw$municipality_code[match(x[is_new], cw$code)]
  x[is_new] <- ifelse(is.na(target), x[is_new], target)
  x
}

# Letters with accents and the plain letters that replace them in simplify_name().
accented_letters <- paste0(
  "\u00e0\u00e1\u00e2\u00e3\u00e4\u00e5\u00e7\u010d\u0107\u00e8\u00e9\u00ea\u00eb\u00ec\u00ed\u00ee\u00ef",
  "\u00f1\u00f2\u00f3\u00f4\u00f5\u00f6\u0161\u00f9\u00fa\u00fb\u00fc\u017e",
  "\u00c0\u00c1\u00c2\u00c3\u00c4\u00c5\u00c7\u010c\u0106\u00c8\u00c9\u00ca\u00cb\u00cc\u00cd\u00ce\u00cf",
  "\u00d1\u00d2\u00d3\u00d4\u00d5\u00d6\u0160\u00d9\u00da\u00db\u00dc\u017d"
)
plain_letters <- strrep("aaaaaaccceeeeiiiinooooosuuuuz", 2)

# Names in lower case, without accents and with a single space in place of hyphens,
# apostrophes and other signs: "Forl\u00ec-Cesena", "FORLI' CESENA" and "forli cesena" become equal.
simplify_name <- function(x) {
  x <- chartr(accented_letters, plain_letters, enc2utf8(x))
  x <- gsub("\u00df", "ss", x, fixed = TRUE)
  x <- gsub("[\u0300-\u036f]", "", x, perl = TRUE)   # accents stored as separate characters
  trimws(gsub("[^[:alnum:]]+", " ", tolower(x)))
}

# Common names that differ from the official ones in more than signs and accents.
name_variants <- c(
  "reggio emilia" = "reggio nell emilia",
  "reggio calabria" = "reggio di calabria",      # municipality
  "reggio di calabria" = "reggio calabria",      # province
  "monza e brianza" = "monza e della brianza",
  "monza brianza" = "monza e della brianza"
)

# Every accepted spelling of the names of a lookup table: full names, parts of
# bilingual names such as "Bolzano/Bozen" and abbreviations, in lower case.
name_lookup <- function(codes, names_list) {
  key <- character()
  key_code <- integer()
  for (nm in names_list) {
    parts <- strsplit(nm, "/", fixed = TRUE)
    key <- c(key, tolower(nm), tolower(trimws(unlist(parts))))
    key_code <- c(key_code, codes, rep(codes, lengths(parts)))
  }
  unique(data.frame(key = key, code = key_code, stringsAsFactors = FALSE))
}

# Codes of the area or country called `value`. Simplified names and variants are
# tried only when no name is the same, so they never make a valid name ambiguous.
find_name <- function(value, lookup) {
  found <- lookup$code[lookup$key == tolower(value)]
  if (length(found)) return(found)
  simple <- simplify_name(value)
  keys <- simplify_name(lookup$key)
  found <- lookup$code[keys == simple]
  if (!length(found)) found <- lookup$code[keys %in% name_variants[simple]]
  unique(found)
}

# Matches the values of the argument `arg` against the codes and names of a lookup
# table; `what` is the kind of value, used in the errors. Numbers and strings of
# digits, such as "015146", are taken as codes and passed through `convert`; other
# strings are taken as names. A name shared by several codes is accepted when only
# one of them, or none, is among the `allowed` codes.
match_values <- function(x, arg, what, codes, names_list, convert = identity, province_code = NULL, allowed = codes) {
  if (is.factor(x)) x <- as.character(x)
  if ((!is.numeric(x) && !is.character(x)) || length(x) == 0 || anyNA(x)) {
    stop(sprintf("`%s` must be a non-empty vector of codes (numeric) or names (character) without missing values.", arg),
         call. = FALSE)
  }

  if (is.character(x)) x <- trimws(x)
  is_code <- is.numeric(x) | grepl("^[0-9]+$", x)
  code_values <- convert(as.numeric(x[is_code]))
  bad <- code_values[!code_values %in% codes]
  if (length(bad)) {
    stop(sprintf("Unknown %s code(s) in `%s`: %s.", what, arg, paste(unique(bad), collapse = ", ")), call. = FALSE)
  }
  code_values <- as.integer(unique(code_values))
  if (all(is_code)) return(code_values)

  lookup <- name_lookup(codes, names_list)
  values <- unique(x[!is_code])
  matched <- lapply(values, find_name, lookup = lookup)
  unknown <- values[lengths(matched) == 0]
  if (length(unknown)) {
    stop(sprintf("Unknown %s name(s) in `%s`: %s.", what, arg, paste0("\"", unknown, "\"", collapse = ", ")),
         call. = FALSE)
  }

  shared <- lengths(matched) > 1
  matched[shared] <- lapply(matched[shared], intersect, allowed)
  ambiguous <- lengths(matched) > 1
  if (any(ambiguous)) {
    prov <- itapop_table("provinces")
    msg <- vapply(which(ambiguous), function(i) {
      cand <- matched[[i]]
      abbr <- prov$province_abbreviation[match(province_code[match(cand, codes)], prov$province_code)]
      sprintf("\"%s\" matches %s", values[i], paste0(cand, " (", abbr, ")", collapse = ", "))
    }, character(1))
    stop(sprintf("Some names in `%s` match more than one %s; use the code or add `province`: %s.",
                 arg, what, paste(msg, collapse = "; ")), call. = FALSE)
  }
  unique(c(code_values, unlist(matched)))
}
