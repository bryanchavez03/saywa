#' Demo fieldbook
#'
#' Randomized complete block design (RCBD) with five treatments and three
#' blocks, created with `inti::design_repblock()`, the same function used by
#' TARPUY.
#'
#' @format A data frame with 15 rows and 9 columns:
#' \describe{
#'   \item{qrcode}{Plot code.}
#'   \item{plots}{Plot number.}
#'   \item{ntreat}{Treatment number.}
#'   \item{tratamiento}{Treatment (T1 to T5).}
#'   \item{sort}{Order inside the block.}
#'   \item{block}{Block.}
#'   \item{rows}{Physical row in the field.}
#'   \item{cols}{Physical column in the field.}
#'   \item{design}{Experimental design.}
#' }
#' @source Generated in `data-raw/fieldbook_demo.R`.
"fieldbook_demo"
