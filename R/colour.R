#' Are All Colours in Vector Valid Colours
#'
#' As title says. From: (https://stackoverflow.com/a/13290832/3315962)
#'
#' @param x Character vector of colours in hex-format.
#'
#' @return Logical, or error.
#' @keywords internal
#'
# is_colour(c("#ff00ff", "#010101"))
is_colour <- function(x) {
  if (!is.character(x)) {
    return(FALSE)
  }
  vapply(
    x,
    function(X) {
      tryCatch(is.matrix(grDevices::col2rgb(X)), error = function(e) FALSE)
    },
    FUN.VALUE = logical(1)
  )
}

#' Identify Suitable Font Given Background Hex Colour
#'
#' Uses the W3C relative luminance formula (WCAG 2.0) to determine contrast.
#'
#' @param hex_code Colour in hex-format.
#'
#' @return Colours in hex-format, either black or white.
#' @keywords internal
#'
# hex_bw("#0dadfd")
hex_bw <- function(hex_code, na_colour = "#ffffff") {
  rgb_conv <-
    lapply(grDevices::col2rgb(hex_code), FUN = function(.x) {
      ifelse(
        .x / 255 <= 0.04045,
        .x * 12.92 / 255,
        ((.x / 255 + 0.055) / 1.055)^2.4
      )
    }) |>
    unlist() |>
    matrix(ncol = length(hex_code), byrow = FALSE) |>
    sweep(MARGIN = 1, STATS = c(0.2126, 0.7152, 0.0722), FUN = `*`) |>
    apply(MARGIN = 2, FUN = sum)

  hex <- ifelse(rgb_conv > 0.179, "#000000", "#ffffff")

  hex[is.na(hex_code)] <- na_colour
  hex
}
