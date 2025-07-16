# Date Conversion Functions -----------------------------------------------
#' Convert Gregorian to Jalali (Hijri Shamsi)
#' @param x Date vector
#' @return Character vector of formatted dates
f <- function(x) {
  if(all(is.na(x))) return(NA_character_)
  purrr::map_chr(x, function(date) {
    if(is.na(date)) return(NA_character_)
    v <- jalcal::greg2jal(date)
    sprintf("%04d-%02d-%02d", v[1], v[2], v[3])
  })
}

#' Convert Jalali (Hijri Shamsi) to Gregorian
#' @param x Character vector of Jalali dates
#' @return Date vector
f_inv <- function(x) {
  if(all(is.na(x))) return(as.Date(NA))
  purrr::map_dbl(x, function(date_str) {
    if(is.na(date_str)) return(NA_real_)
    parts <- as.numeric(strsplit(date_str, "-")[[1]])
    jalcal::jal2greg(parts[1], parts[2], parts[3])
  }) %>% as.Date(origin = "1970-01-01")
}

# Styling Functions ------------------------------------------------------
table_style <- function() {
  reactableTheme(
    headerStyle = list(
      backgroundColor = "#f8f9fa",
      borderColor = "#dee2e6",
      "&:hover" = list(backgroundColor = "#e9ecef")
    ),
    rowStyle = list(cursor = "pointer"),
    cellStyle = list(
      display = "flex",
      alignItems = "center",
      justifyContent = "left"
    ),
    style = list(fontFamily = "Inter")
  )
}

chart_theme <- function() {
  theme_minimal(base_family = "Inter") +
    theme(
      plot.title = element_text(face = "bold"),
      axis.title = element_text(color = "#6c757d"),
      panel.grid.major = element_line(color = "#f1f3f5"),
      legend.position = "top"
    )
}