#' Capturas por lance (peso y número) de una especie a partir de HH y HL de DATRAS
#'
#' Calcula, para una campaña, año y trimestre, el total capturado por lance de
#' una especie (identificada por su AphiaID) en número y en peso, estandarizado
#' a la duración estándar del lance en la campaña (30 min en SP-NORTH y
#' SP-PORC, 60 min en SP-ARSA, ...). Se incluyen todos los lances válidos de
#' HH, con captura cero donde la especie no aparece.
#'
#' @section Cálculo:
#' En HL cada \emph{categoría} de captura de una especie en un lance se define
#' por \code{SpecVal + Sex + CatIdentifier}. \code{TotalNo}, \code{CatCatchWgt}
#' y \code{SubFactor} se repiten en todas las filas de talla de la categoría,
#' así que se toma un único valor por categoría y luego se suman las
#' categorías del lance:
#' \describe{
#'   \item{Número}{\code{TotalNo} de la categoría; si falta (-9/NA) se usa
#'     \code{sum(HLNoAtLngt) * SubFactor} (misma fórmula que
#'     \code{IBTSGetSpeciesCPUE}).}
#'   \item{Peso}{\code{CatCatchWgt} de la categoría (g), devuelto en kg.}
#' }
#' Estandarización según \code{DataType} del lance (HH):
#' \describe{
#'   \item{R (datos brutos)}{\code{Std = Lance * DurStd / HaulDur}}
#'   \item{C (CPUE por hora)}{\code{Std = CPUE_h * DurStd / 60};
#'     y el total real del lance \code{= CPUE_h * HaulDur / 60}}
#' }
#'
#' @param Survey Campaña DATRAS (e.g. \code{"SP-NORTH"}, \code{"SP-PORC"},
#'   \code{"SP-ARSA"}).
#' @param year Año.
#' @param quarter Trimestre.
#' @param aphia AphiaID (WoRMS) de la especie. Se compara con
#'   \code{Valid_Aphia} y, si éste falta, con \code{SpecCode} cuando
#'   \code{SpecCodeType == "W"}. Puede ser un vector (e.g. para incluir
#'   sinónimos); en ese caso se suman.
#' @param std_dur Duración estándar del lance en minutos. Por defecto se toma
#'   de la tabla interna (SP-NORTH 30, SP-PORC 30, SP-ARSA 60, resto 30 con
#'   aviso).
#' @param HH,HL data.frames opcionales en formato DATRAS. Si son \code{NULL} se
#'   descargan con \code{icesDatras::getDATRAS()}. Útil para datos locales o
#'   para no repetir descargas.
#' @param valid_only Usar sólo lances con \code{HaulVal} "V" (o "A"). Por
#'   defecto \code{TRUE}.
#' @param zeros Incluir los lances sin captura de la especie con 0. Por
#'   defecto \code{TRUE}.
#' @param verbose Mensajes de progreso y control de calidad.
#'
#' @return data.frame con una fila por lance:
#'   \code{Survey, Year, Quarter, Country, Ship, StNo, HaulNo, DataType,
#'   ShootLat, ShootLong, Depth, HaulDur, DurStd, Aphia, Especie,
#'   N_lance, Peso_kg_lance} (captura real del lance) y
#'   \code{Numero, Peso_kg} (captura estandarizada a \code{DurStd} minutos).
#'   La duración estándar usada queda en \code{attr(x, "std_dur")}.
#'
#' @seealso \code{\link{IBTSGetSpeciesCPUE}}, \code{\link{SpeciesHLperYear}}
#' @family DATRAS
#' @examples
#' \dontrun{
#' # Merluza (Merluccius merluccius, AphiaID 126484) en Demersales 2024
#' mer <- IBTSHaulCatch("SP-NORTH", 2024, 4, aphia = 126484)
#' head(mer)
#' colSums(mer[, c("Numero", "Peso_kg")])
#'
#' # ARSA (lances de 60 min)
#' IBTSHaulCatch("SP-ARSA", 2024, 1, aphia = 126484)
#'
#' # Reutilizando HH y HL ya descargados
#' hh <- icesDatras::getDATRAS("HH", "SP-PORC", 2024, 3)
#' hl <- icesDatras::getDATRAS("HL", "SP-PORC", 2024, 3)
#' IBTSHaulCatch("SP-PORC", 2024, 3, aphia = 126484, HH = hh, HL = hl)
#' }
#' @export
IBTSHaulCatch <- function(Survey, year, quarter, aphia,
                          std_dur    = NULL,
                          HH         = NULL,
                          HL         = NULL,
                          valid_only = TRUE,
                          zeros      = TRUE,
                          verbose    = TRUE) {

  if (missing(aphia) || length(aphia) == 0 || any(is.na(aphia)))
    stop("Hay que indicar el AphiaID de la especie en 'aphia'", call. = FALSE)
  aphia <- as.integer(aphia)

  # ---- 0. Duración estándar del lance ---------------------------------------
  if (is.null(std_dur)) {
    std_dur <- unname(.ibts_std_dur[Survey])
    if (is.na(std_dur)) {
      std_dur <- 30
      message("Duración estándar de ", Survey,
              " no definida: se usan 30 min (cámbiala con 'std_dur').")
    }
  }

  # ---- 1. Datos HH / HL --------------------------------------------------------
  get_dtr <- function(rec) {
    if (!requireNamespace("icesDatras", quietly = TRUE))
      stop("Se necesita el paquete icesDatras para descargar ", rec,
           " (o pasa los datos en '", rec, "')", call. = FALSE)
    if (verbose) message("Descargando ", rec, " de DATRAS: ", Survey, " ",
                         year, " Q", quarter)
    safe_getDATRAS(rec, Survey, year, quarter)
  }
  if (is.null(HH)) HH <- get_dtr("HH")
  if (is.null(HL)) HL <- get_dtr("HL")

  sel_sv <- function(d) {
    if ("Survey"  %in% names(d)) d <- d[d$Survey == Survey, , drop = FALSE]
    if ("Year"    %in% names(d)) d <- d[as.integer(d$Year) %in% year, , drop = FALSE]
    if ("Quarter" %in% names(d)) d <- d[as.integer(d$Quarter) %in% quarter, , drop = FALSE]
    d
  }
  HH <- sel_sv(as.data.frame(HH))
  HL <- sel_sv(as.data.frame(HL))
  if (nrow(HH) == 0) stop("No hay lances en HH para ", Survey, " ", year,
                          " Q", quarter, call. = FALSE)

  # Ship pasó a llamarse Platform en el formato DATRAS nuevo
  for (nm in c("HH", "HL")) {
    d <- get(nm)
    if (!"Ship" %in% names(d) && "Platform" %in% names(d)) d$Ship <- d$Platform
    assign(nm, d)
  }

  # Clave única de lance: en NS-IBTS HaulNo se repite entre países
  key_cols <- intersect(c("Country", "Ship", "HaulNo"),
                        intersect(names(HH), names(HL)))
  if (!"HaulNo" %in% key_cols)
    stop("HH y HL deben tener la columna HaulNo", call. = FALSE)
  mk_key <- function(d) do.call(paste, c(d[key_cols], sep = "_"))

  # ---- 2. Lances válidos -----------------------------------------------------
  if (valid_only && "HaulVal" %in% names(HH))
    HH <- HH[HH$HaulVal %in% c("V", "A"), , drop = FALSE]
  HH$HaulDur <- na9(HH$HaulDur)
  if (!"DataType" %in% names(HH)) HH$DataType <- "R"
  HH$DataType <- trimws(as.character(HH$DataType))
  bad <- is.na(HH$HaulDur) | HH$HaulDur <= 0
  if (any(bad)) {
    warning(sum(bad), " lance(s) sin HaulDur válido se excluyen: HaulNo ",
            paste(HH$HaulNo[bad], collapse = ", "), call. = FALSE)
    HH <- HH[!bad, , drop = FALSE]
  }
  HH$.key <- mk_key(HH)
  if (anyDuplicated(HH$.key))
    warning("Hay lances duplicados en HH con la clave ",
            paste(key_cols, collapse = "+"), call. = FALSE)

  # ---- 3. HL de la especie ----------------------------------------------------
  va <- if ("Valid_Aphia" %in% names(HL)) suppressWarnings(as.integer(HL$Valid_Aphia))
        else rep(NA_integer_, nrow(HL))
  if ("SpecCode" %in% names(HL)) {
    sc_w <- if ("SpecCodeType" %in% names(HL)) HL$SpecCodeType == "W" else TRUE
    sc   <- suppressWarnings(as.integer(HL$SpecCode))
    va   <- ifelse(is.na(va) & sc_w, sc, va)
  }
  hl <- HL[!is.na(va) & va %in% aphia, , drop = FALSE]
  if ("SpecVal" %in% names(hl))   # SpecVal 0 = dato inválido
    hl <- hl[is.na(hl$SpecVal) | hl$SpecVal != 0, , drop = FALSE]
  hl$.key <- mk_key(hl)
  fuera <- !hl$.key %in% HH$.key
  if (any(fuera) && verbose)
    message("  ", length(unique(hl$.key[fuera])),
            " lance(s) con la especie en HL no están entre los lances válidos de HH")
  hl <- hl[!fuera, , drop = FALSE]

  # ---- 4. Totales por categoría y por lance ---------------------------------
  for (cc in c("SpecVal", "Sex", "CatIdentifier"))
    if (!cc %in% names(hl)) hl[[cc]] <- NA
  for (cc in c("TotalNo", "CatCatchWgt", "SubFactor", "HLNoAtLngt"))
    hl[[cc]] <- if (cc %in% names(hl)) na9(hl[[cc]]) else rep(NA_real_, nrow(hl))

  if (nrow(hl) > 0) {
    cat_id <- paste(hl$.key, hl$SpecVal, hl$Sex, hl$CatIdentifier, sep = "|")
    cats <- lapply(split(hl, cat_id), function(d) {
      sf    <- if (is.na(d$SubFactor[1])) 1 else d$SubFactor[1]
      n_len <- if (all(is.na(d$HLNoAtLngt))) NA_real_ else
                 sum(d$HLNoAtLngt, na.rm = TRUE) * sf
      data.frame(.key = d$.key[1],
                 Sex = as.character(d$Sex[1]),
                 CatIdentifier = d$CatIdentifier[1],
                 N   = if (!is.na(d$TotalNo[1])) d$TotalNo[1] else n_len,
                 W_g = d$CatCatchWgt[1],
                 stringsAsFactors = FALSE)
    })
    cats <- do.call(rbind, cats)

    # Control: mismo peso repetido en categorías de sexo del mismo lance
    if (verbose) {
      dup <- tapply(cats$W_g, paste(cats$.key, cats$CatIdentifier),
                    function(w) length(w) > 1 && !anyNA(w) && length(unique(w)) == 1)
      if (any(dup, na.rm = TRUE))
        message("  AVISO: ", sum(dup, na.rm = TRUE), " lance(s) con el mismo ",
                "CatCatchWgt repetido en varias categorías de sexo; ",
                "revisa si el peso es el total de la especie.")
      if (anyNA(cats$W_g))
        message("  ", sum(is.na(cats$W_g)), " categoría(s) sin CatCatchWgt (peso NA)")
      if (anyNA(cats$N))
        message("  ", sum(is.na(cats$N)), " categoría(s) sin número (TotalNo ni HLNoAtLngt)")
    }

    sum_na <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
    haul <- data.frame(
      .key  = unique(cats$.key),
      N_raw = as.numeric(tapply(cats$N,   cats$.key, sum_na)[unique(cats$.key)]),
      W_raw = as.numeric(tapply(cats$W_g, cats$.key, sum_na)[unique(cats$.key)]) / 1000,
      stringsAsFactors = FALSE)
  } else {
    haul <- data.frame(.key = character(0), N_raw = numeric(0), W_raw = numeric(0))
  }

  # ---- 5. Unir con HH, ceros y estandarizar ----------------------------------
  hh_cols <- intersect(c("Survey", "Year", "Quarter", "Country", "Ship", "StNo",
                         "HaulNo", "DataType", "ShootLat", "ShootLong",
                         "Depth", "HaulDur", ".key"), names(HH))
  res <- merge(HH[, hh_cols, drop = FALSE], haul, by = ".key", all.x = TRUE)
  sin <- !res$.key %in% haul$.key
  res$N_raw[sin] <- 0
  res$W_raw[sin] <- 0

  isC <- res$DataType == "C"
  # Captura real del lance
  res$N_lance       <- ifelse(isC, res$N_raw * res$HaulDur / 60, res$N_raw)
  res$Peso_kg_lance <- ifelse(isC, res$W_raw * res$HaulDur / 60, res$W_raw)
  # Captura estandarizada a la duración estándar
  fac <- ifelse(isC, std_dur / 60, std_dur / res$HaulDur)
  res$Numero  <- res$N_raw * fac
  res$Peso_kg <- res$W_raw * fac
  res$DurStd  <- std_dur
  res$Aphia   <- paste(aphia, collapse = "/")
  sp_nm <- vapply(aphia, function(a) as.character(aphia_to_name(a))[1], character(1))
  sp_nm <- sp_nm[!is.na(sp_nm) & nzchar(sp_nm)]
  res$Especie <- if (length(sp_nm)) paste(sp_nm, collapse = "/") else NA_character_

  if (!zeros) res <- res[!sin, , drop = FALSE]

  out_cols <- c("Survey", "Year", "Quarter", "Country", "Ship", "StNo", "HaulNo",
                "DataType", "ShootLat", "ShootLong", "Depth", "HaulDur",
                "DurStd", "Aphia", "Especie", "N_lance", "Peso_kg_lance",
                "Numero", "Peso_kg")
  res <- res[, intersect(out_cols, names(res)), drop = FALSE]
  ord <- if ("StNo" %in% names(res)) suppressWarnings(as.numeric(res$StNo)) else NULL
  res <- res[order(res$Country, ord, suppressWarnings(as.numeric(res$HaulNo))), ,
             drop = FALSE]
  rownames(res) <- NULL
  attr(res, "std_dur") <- std_dur

  if (verbose) {
    message(Survey, " ", year, " Q", quarter, " | Aphia ", res$Aphia[1],
            if (!is.na(res$Especie[1])) paste0(" (", res$Especie[1], ")"),
            " | lances: ", nrow(res), " | con captura: ", sum(!sin),
            " | estándar ", std_dur, " min")
    message("  Total estandarizado: ", round(sum(res$Numero, na.rm = TRUE), 1),
            " ind., ", round(sum(res$Peso_kg, na.rm = TRUE), 3), " kg")
  }
  res
}

# Duración estándar del lance (minutos) por campaña
.ibts_std_dur <- c("SP-NORTH" = 30, "SP-PORC" = 30, "SP-ARSA" = 60)

# -9 (código de dato ausente en DATRAS) -> NA
na9 <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  x[!is.na(x) & x == -9] <- NA
  x
}
