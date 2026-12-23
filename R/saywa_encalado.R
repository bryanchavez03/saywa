#' Dosis de cal para bajar la saturacion de aluminio
#'
#' Ecuacion de Cochrane, Salinas y Sanchez (1980) para suelos minerales acidos:
#' no busca un pH, sino bajar la saturacion de aluminio hasta la que tolera el
#' cultivo.
#'
#' `meq Ca/100 g = 1,5 [Al - RAS (Al + Ca + Mg) / 100]`
#'
#' Si el resultado supera al aluminio cambiable, el factor 1,5 se cambia por
#' 2,0, como indican los autores. Para pasar a toneladas de CaCO3 por hectarea
#' se multiplica por la densidad aparente; eso equivale a una capa de 20 cm, y
#' aqui se ajusta en proporcion a la profundidad que se va a encalar y al poder
#' neutralizante de la cal.
#'
#' La saturacion de esta ecuacion es Al / (Al + Ca + Mg), un poco distinta de la
#' que se informa sobre la CIC efectiva, que incluye K, Na e H.
#'
#' @param al,ca,mg Aluminio, calcio y magnesio cambiables, extraidos con KCl 1 N
#'   (meq/100 g = cmol(c)/kg). Pueden ser vectores.
#' @param ras Saturacion de aluminio que tolera el cultivo (%). Depende de la
#'   especie y la variedad: no hay un valor por defecto.
#' @param da Densidad aparente (g/cm3).
#' @param profundidad Profundidad a encalar (cm).
#' @param prnt Poder relativo de neutralizacion total de la cal (%): 100 es
#'   CaCO3 puro y fino.
#'
#' @return `data.frame` con `saturacion` (%), `factor`, `meq_ca`, `caco3_t_ha`
#'   (CaCO3 puro) y `producto_t_ha` (de la cal con ese `prnt`).
#' @references Cochrane, T. T., Salinas, J. G. y Sanchez, P. A. (1980). An
#'   equation for liming acid mineral soils to compensate crop aluminium
#'   tolerance. Tropical Agriculture (Trinidad) 57: 133-140.
#' @export
#' @examples
#' saywa_encalado(al = 3, ca = 1.2, mg = 0.4, ras = 25, da = 1.2)
saywa_encalado <- function(al, ca, mg, ras, da, profundidad = 20, prnt = 100) {
  uno <- function(x) is.numeric(x) && length(x) == 1 && is.finite(x)
  if(!uno(ras) || ras < 0 || ras >= 100) stop("Indica la saturaci\u00f3n de aluminio que tolera el cultivo (0 a 100 %).", call. = FALSE)
  if(any(!is.finite(da)) || any(da < 0.2 | da > 2)) stop("La densidad aparente debe estar entre 0,2 y 2 g/cm3.", call. = FALSE)
  if(!uno(profundidad) || profundidad <= 0 || profundidad > 60) stop("La profundidad debe estar entre 0 y 60 cm.", call. = FALSE)
  if(!uno(prnt) || prnt <= 0 || prnt > 180) stop("Revisa el PRNT de la cal (%).", call. = FALSE)
  if(any(c(al, ca, mg) < 0, na.rm = TRUE)) stop("Al, Ca y Mg no pueden ser negativos.", call. = FALSE)
  s <- al + ca + mg
  falta <- pmax(0, al - ras * s / 100)
  f <- ifelse(1.5 * falta > al, 2, 1.5)
  meq <- f * falta
  # 1 meq CaCO3/100 g = 0.5 g/kg; 20 cm of soil weigh 2000 t x da per hectare
  t <- meq * da * profundidad / 20
  data.frame(saturacion = ifelse(s > 0, 100 * al / s, NA), factor = ifelse(falta > 0, f, NA), meq_ca = meq,
             caco3_t_ha = t, producto_t_ha = t * 100 / prnt)
}
