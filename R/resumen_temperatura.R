
resumen_temperatura <- function(datos) {
  if (!"temperatura_abrigo_150cm" %in% names(datos)) {
    cli::cli_abort("❌ Falta la columna 'temperatura_abrigo_150cm' en los datos.")
  }
  if (!"estacion" %in% names(datos)) {
    cli::cli_abort("❌ Falta la columna 'estacion' en los datos.")
  }

  resumen <- datos |>
    dplyr::group_by(estacion) |>
    dplyr::summarise(
      media_temp = mean(temperatura_abrigo_150cm, na.rm = TRUE),
      sd_temp = sd(temperatura_abrigo_150cm, na.rm = TRUE),
      n_obs = dplyr::n()
    ) |>
    dplyr::arrange(estacion)

  cli::cli_inform("✅ Resumen de temperatura calculado para {nrow(resumen)} estaciones.")
  return(resumen)
}

# Crear datos de ejemplo
datos_meteo <- data.frame(
  estacion = c("Verano", "Verano", "Invierno", "Invierno", "Otoño", "Primavera"),
  temperatura_abrigo_150cm = c(30, 32, 10, 12, 18, 24)
)

# Guardar dentro del paquete
usethis::use_data(datos_meteo)




