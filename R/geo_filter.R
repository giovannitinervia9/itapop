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
    check_new_sardinian_provinces(province)
    prov <- itapop_table("provinces")
    codes <- match_values(province, "province", "province", prov$province_code,
                          list(prov$province_name, prov$province_abbreviation))
    keep <- keep & mun$province_code %in% codes
  }
  if (!is.null(municipality)) {
    municipality <- convert_new_sardinian_codes(municipality)
    codes <- match_values(municipality, "municipality", "municipality", mun$municipality_code,
                          list(mun$municipality_name, mun$municipality_name_full),
                          province_code = mun$province_code)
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
check_new_sardinian_provinces <- function(x) {
  if (!is.numeric(x)) return(invisible())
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
  invisible()
}

# Converts the new Sardinian municipality codes to those of the population
# files. Every other value is returned unchanged.
convert_new_sardinian_codes <- function(x) {
  if (!is.numeric(x)) return(x)
  is_new <- (x %/% 1000) %in% new_sardinian_provinces
  if (!any(is_new)) return(x)
  cw <- itapop_table("municipality_crosswalk")
  target <- cw$municipality_code[match(x[is_new], cw$code)]
  x[is_new] <- ifelse(is.na(target), x[is_new], target)
  x
}

# Matches the values of the argument `arg` against the codes and names of a lookup
# table; `what` is the kind of value, used in the errors. Numbers are taken as codes; strings are compared, ignoring case,
# with each name and with each part of bilingual names such as "Bolzano/Bozen".
match_values <- function(x, arg, what, codes, names_list, province_code = NULL) {
  if (is.factor(x)) x <- as.character(x)
  if ((!is.numeric(x) && !is.character(x)) || length(x) == 0 || anyNA(x)) {
    stop(sprintf("`%s` must be a non-empty vector of codes (numeric) or names (character) without missing values.", arg),
         call. = FALSE)
  }

  if (is.numeric(x)) {
    bad <- x[!x %in% codes]
    if (length(bad)) {
      stop(sprintf("Unknown %s code(s) in `%s`: %s.", what, arg, paste(unique(bad), collapse = ", ")), call. = FALSE)
    }
    return(as.integer(unique(x)))
  }

  # Lookup of every accepted spelling: full names, parts of bilingual names and
  # abbreviations, all in lower case.
  key <- character()
  key_code <- integer()
  for (nm in names_list) {
    parts <- strsplit(nm, "/", fixed = TRUE)
    key <- c(key, tolower(nm), tolower(trimws(unlist(parts))))
    key_code <- c(key_code, codes, rep(codes, lengths(parts)))
  }
  lookup <- unique(data.frame(key = key, code = key_code, stringsAsFactors = FALSE))

  values <- unique(trimws(x))
  matched <- lapply(values, function(v) lookup$code[lookup$key == tolower(v)])
  unknown <- values[lengths(matched) == 0]
  if (length(unknown)) {
    stop(sprintf("Unknown %s name(s) in `%s`: %s.", what, arg, paste0("\"", unknown, "\"", collapse = ", ")),
         call. = FALSE)
  }

  ambiguous <- lengths(matched) > 1
  if (any(ambiguous)) {
    prov <- itapop_table("provinces")
    msg <- vapply(which(ambiguous), function(i) {
      cand <- matched[[i]]
      abbr <- prov$province_abbreviation[match(province_code[match(cand, codes)], prov$province_code)]
      sprintf("\"%s\" matches %s", values[i], paste0(cand, " (", abbr, ")", collapse = ", "))
    }, character(1))
    stop(sprintf("Some names in `%s` match more than one %s; use the code instead: %s.",
                 arg, what, paste(msg, collapse = "; ")), call. = FALSE)
  }
  unique(unlist(matched))
}
