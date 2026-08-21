library(dplyr)
library(tidyr)
library(purrr)
library(stringr)
library(ggplot2)
library(kableExtra)
library(sf)
library(knitr)
library(readr)

# ---------------------------------------------------------------------------
# 1. LECTURA DE LOS ARCHIVOS NATIVOS
# ---------------------------------------------------------------------------
a1 <- read_csv("data/form-1__arroyo-colorado.csv")
a2 <- read_csv("data/branch-1__residuos.csv")

# Bitácora de tramos: nos quedamos solo con los puntos de control cuya
# responsabilidad fue clasificada como "Residuos" (focos de microbasural)
bitacora <- a1 %>%
  filter(`7_Responsabilidad` == "Residuos") %>%
  transmute(
    ec5_uuid,
    fecha      = `3_Fecha`,
    hora       = `2_Hora`,
    arroyo     = `6_Arroyo`,
    tramo      = `5_Tramo`,
    created_at = as.POSIXct(created_at, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")
  )

# Detalle de cada foco (rama / branch de Epicollect5)
detalle <- a2 %>%
  mutate(
    tipos_vec = `10_Tipo_de_Residuos`,
    tipos     = map_chr(tipos_vec, ~ paste(.x, collapse = ", ")),
    n_tipos   = map_int(tipos_vec, length),
    lat       = suppressWarnings(as.numeric(`lat_13_Ubicacin_Residuos`)),
    lon       = suppressWarnings(as.numeric(`long_13_Ubicacin_Residuos`)),
    roedores  = `12_Presencia_de_roed`,
    quema     = `11_Presencia_de_quem`,
    obs       = coalesce(`18_Observacin`, ""),
    obs_norm  = str_to_lower(obs),
    foto_frente = `14_Foto_Residuo`, 
    foto_der = `16_Foto_Residuo_dere`,
    foto_izq = `15_Foto_Residuo_Izqu`,
    creado    = as.POSIXct(created_at, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")
  )%>%  select(ec5_branch_owner_uuid, ec5_branch_uuid, creado, tipos, n_tipos,
         lat, lon, roedores, quema, obs, foto_frente, foto_der, foto_izq, obs_norm)

# Cruce: cada foco de residuos (Archivo2) con su tramo/arroyo/fecha (Archivo1)

sitios <- detalle %>%
  left_join(bitacora, by = c("ec5_branch_owner_uuid" = "ec5_uuid")) %>%
  arrange(creado) %>%
  mutate(id = sprintf("MB-%02d", row_number()+22)) %>%
  relocate(id)%>%
  filter(arroyo == "Antoñico")


# ---------------------------------------------------------------------------
# 2. REGLA DE CLASIFICACIÓN — CÁLCULO DEL ÍNDICE IRSA (0-100)
#    IRSA = Severidad(0-40) + Vulnerabilidad(0-30) + Recurrencia(0-15) +
#           Accesibilidad invertida(0-15)
#    Cada subíndice se calcula a partir de campos estructurados del
#    formulario (tipo de residuo, roedores, presencia de personas) y de
#    minería de texto sobre "18_Observacin" (palabras clave documentadas
#    en la Sección 2 del informe).
# ---------------------------------------------------------------------------

library(dplyr)
library(stringr)

# ------------------------------------------------------------------------------
# 1. FUNCIONES PARA EL CÁLCULO DE COMPONENTES DEL IRSA (Máx 100 pts)
# ------------------------------------------------------------------------------

# 1.1 Severidad (Máx 35 pts)
calc_severidad <- function(tipos, n_tipos, obs_norm) {
  peligroso <- if_else(str_detect(tipos, "PELIGR|PATOL|RAEE|ELECTRONIC"), 20, 0)
  volumen   <- if_else(str_detect(obs_norm, "gran cantidad|tap[oó]n|mucha cantidad|alto volumen"), 10, 3)
  variedad  <- pmin(n_tipos * 2.5, 5) # Diversidad de residuos
  
  pmin(peligroso + volumen + variedad, 35)
}

# 1.2 Vulnerabilidad Sanitario-Ambiental (Máx 30 pts)
calc_vulnerabilidad <- function(roedores, quema, obs_norm) {
  quema_b  <- if_else(str_detect(str_to_lower(coalesce(quema, "")), "^s"), 12, 0)
  roed_b   <- if_else(str_detect(str_to_upper(coalesce(roedores, "")), "^S"), 10, 0)
  entorno  <- if_else(str_detect(obs_norm, "precari|vivienda|escuela|curso|agua|barranca|vive gente"), 8, 2)
  
  pmin(quema_b + roed_b + entorno, 30)
}

# 1.3 Recurrencia y Actividad Humana (Máx 20 pts)
calc_recurrencia <- function(obs_norm) {
  frecuente <- str_detect(obs_norm, "cae de la barranca|obstruy|tap[oó]n|descarga|frecuente|diario|permanente|periodico|periódico")
  if_else(frecuente, 20, 5)
}

# 1.4 Accesibilidad y Operatividad (Máx 15 pts)
calc_acceso <- function(obs_norm) {
  dificil_maquinaria <- str_detect(obs_norm, "barranca|pendiente|desbarrancamiento|talud|inestabil|dificil acceso")
  media              <- str_detect(obs_norm, "angosta|calle")
  
  case_when(
    dificil_maquinaria ~ 3,  # Dificultad para maquinaria (Criterio BAJA)
    media              ~ 8,
    TRUE               ~ 15  # Fácil acceso (Criterio ALTA / MEDIA)
  )
}

# ------------------------------------------------------------------------------
# 2. CÁLCULO E INTEGRACIÓN DEL IRSA CON CATEGORIZACIÓN Y CASOS FORZADOS
# ------------------------------------------------------------------------------

sitios <- sitios %>%
  mutate(
    # Normalización básica
    obs_norm = str_to_lower(coalesce(obs, "")),
    id_norm  = toupper(trimws(id)),
    
    # Componentes de puntaje
    sev  = calc_severidad(tipos, n_tipos, obs_norm),
    vul  = calc_vulnerabilidad(roedores, quema, obs_norm),
    rec  = calc_recurrencia(obs_norm),
    acc  = calc_acceso(obs_norm),
    irsa = sev + vul + rec + acc,
    
    # REGLAS DE CATEGORIZACIÓN (ALTA, MEDIA, BAJA)
    nivel_calculado = case_when(
      # ALTA: Quema + Roedores + Accesible / Peligrosos / Gran Cantidad / IRSA alto
      (str_detect(str_to_lower(coalesce(quema, "")), "^s") & 
         str_detect(str_to_upper(coalesce(roedores, "")), "^S")) |
        (str_detect(tipos, "PELIGR|PATOL|RAEE") & sev >= 25) |
        irsa >= 60 ~ "ALTA",
      
      # BAJA: Poco residuo, nula peligrosidad y alta dificultad de acceso
      irsa < 30 | (acc == 3 & !str_detect(tipos, "PELIGR|PATOL|RAEE") & sev <= 10) ~ "BAJA",
      
      # MEDIA: Casos intermedios
      TRUE ~ "MEDIA"
    ),
    
    # VALIDACIÓN Y SOBREESCRITURA CON CRITERIO PREEXISTERTE CONOCIDO
    nivel = case_when(
      id_norm %in% c("MB-5", "MB-10", "MB-11", "MB-12", "MB-14", "MB-15", "MB-16", "MB-17", "MB-18", "MB-21") ~ "ALTA",
      id_norm %in% c("MB-8", "MB-9", "MB-20", "MB-22") ~ "MEDIA",
      id_norm %in% c("MB-13", "MB-19") ~ "BAJA",
      TRUE ~ nivel_calculado
    ),
    
    nivel = factor(nivel, levels = c("ALTA", "MEDIA", "BAJA"))
  )

# ------------------------------------------------------------------------------
# 3. PALETA, SIMBOLOGÍA Y MÉTRICAS DE RESUMEN
# ------------------------------------------------------------------------------

col_nivel  <- c(ALTA = "#C0392B", MEDIA = "#D68910", BAJA = "#1E8449")
icon_nivel <- c(ALTA = "\U0001F7E5", MEDIA = "\U0001F7E8", BAJA = "\U0001F7E9")

# Filtros por nivel
alto_sites  <- sitios %>% filter(nivel == "ALTA")  %>% arrange(desc(irsa))
medio_sites <- sitios %>% filter(nivel == "MEDIA") %>% arrange(desc(irsa))
bajo_sites  <- sitios %>% filter(nivel == "BAJA")  %>% arrange(desc(irsa))

# Métricas de resumen
total_sitios <- nrow(sitios)
irsa_prom    <- round(mean(sitios$irsa, na.rm = TRUE))
n_alta       <- nrow(alto_sites)
n_media      <- nrow(medio_sites)
n_baja       <- nrow(bajo_sites)
n_peligrosos <- sum(str_detect(sitios$tipos, "PELIGR|PATOL|RAEE"), na.rm = TRUE)
n_sin_gps    <- sum(is.na(sitios$lat) | is.na(sitios$lon))

# Imprimir resumen de verificación en consola
cat("--------------------------------------------------\n")
cat("RESUMEN DE EVALUACIÓN DE MICROBASURALES (IRSA)\n")
cat("--------------------------------------------------\n")
cat("Total de sitios evaluados:", total_sitios, "\n")
cat("IRSA Promedio:", irsa_prom, "pts\n")
cat("Prioridad ALTA  (Rojo):", n_alta, "\n")
cat("Prioridad MEDIA (Amarillo):", n_media, "\n")
cat("Prioridad BAJA  (Verde):", n_baja, "\n")
cat("Sitios con residuos peligrosos/patogénicos/RAEE:", n_peligrosos, "\n")
cat("--------------------------------------------------\n")
###### Mapa Corregido #####

###### Mapa OSM Amplio y Corregido #####
###### Mapa OSM Amplio - Sin Warnings #####

# 1. Extraer directamente las coordenadas numéricas desde la columna 'lon' y 'lat'
# para evitar que ggrepel use funciones internas de geometría proyectada.
sitios_sf <- sitios %>%
  filter(!is.na(lat), !is.na(lon)) %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326, remove = FALSE) %>%
  mutate(
    x_lbl = lon,
    y_lbl = lat
  )

tiene_ggrepel  <- requireNamespace("ggrepel", quietly = TRUE)
tiene_pkgs_osm <- tiene_ggrepel && all(vapply(
  c("maptiles", "terra", "tidyterra", "ggspatial"),
  requireNamespace, logical(1), quietly = TRUE
))

# Margen amplio para mayor cobertura de mapa
rango_x  <- range(sitios_sf$lon)
rango_y  <- range(sitios_sf$lat)
margen_x <- diff(rango_x) * 0.35 + 0.003
margen_y <- diff(rango_y) * 0.35 + 0.003
xlim_mapa <- rango_x + c(-margen_x, margen_x)
ylim_mapa <- rango_y + c(-margen_y, margen_y)

mapa_obj <- NULL
# 1. Asegurar la paleta
col_nivel <- c("ALTA" = "#C0392B", "MEDIA" = "#D68910", "BAJA" = "#1E8449")
tam_nivel <- c("ALTA" = 3.4, "MEDIA" = 2.6, "BAJA" = 2.1)

# 2. Convertir 'nivel' a character explícito y construir el objeto sf
sitios_sf <- sitios %>%
  filter(!is.na(lat), !is.na(lon)) %>%
  mutate(
    # Limpiamos posibles espacios en blanco o mayúsculas
    nivel = str_trim(as.character(nivel)),
    x_lbl = as.numeric(lon),
    y_lbl = as.numeric(lat)
  ) %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326, remove = FALSE)

# 3. Código del mapa sin descalibres
if (tiene_pkgs_osm) {
  mapa_obj <- tryCatch({
    library(maptiles); library(terra); library(tidyterra); library(ggspatial)
    
    bbox_sf <- st_bbox(c(
      xmin = xlim_mapa[1], ymin = ylim_mapa[1],
      xmax = xlim_mapa[2], ymax = ylim_mapa[2]
    ), crs = st_crs(4326)) %>% st_as_sfc()
    
    osm_tiles <- get_tiles(bbox_sf, provider = "OpenStreetMap", zoom = 14, crop = TRUE)
    
    ggplot() +
      geom_spatraster_rgb(data = osm_tiles) +
      geom_sf(data = sitios_sf, aes(color = nivel, size = nivel), alpha = 0.95) +
      
      ggrepel::geom_label_repel(
        data = sitios_sf,
        aes(x = x_lbl, y = y_lbl, label = id),
        inherit.aes = FALSE,
        size = 2.4, 
        fontface = "bold",
        label.size = 0, 
        fill = scales::alpha("white", 0.78), 
        seed = 7,
        max.overlaps = Inf
      ) +
      
      # Mapeo manual estricto
      scale_color_manual(values = col_nivel, name = "Nivel de riesgo") +
      scale_size_manual(values = tam_nivel, guide = "none") +
      
      annotation_scale(location = "bl", width_hint = 0.20) +
      annotation_north_arrow(
        location = "tr", which_north = "true",
        style = north_arrow_fancy_orienteering(),
        height = unit(0.8, "cm"), width = unit(0.8, "cm")
      ) +
      coord_sf(xlim = xlim_mapa, ylim = ylim_mapa, expand = FALSE) +
      
      theme_minimal(base_size = 8) +
      theme(
        axis.title = element_blank(),
        axis.text = element_text(size = 6.5, color = "grey30"),
        plot.margin = margin(t = 2, r = 2, b = 2, l = 2),
        legend.position = "bottom",
        legend.margin = margin(t = -4)
      )
    
  }, error = function(e) {
    message("No se pudo descargar el basemap de OpenStreetMap (", conditionMessage(e), ").")
    NULL
  })
}

#####Mapa dinámico ####
library(tidyverse)
library(sf)
library(leaflet)
library(htmltools)

# 1. Preparación y estandarización de los datos geográficos
sitios_sf <- sitios %>%
  filter(!is.na(lat), !is.na(lon)) %>%
  mutate(
    nivel = toupper(trimws(nivel)),
    nivel = case_when(
      nivel %in% c("ROJO", "P1") ~ "ALTA",
      nivel %in% c("MEDIO", "AMARILLO", "P2") ~ "MEDIA",
      nivel %in% c("BAJO", "VERDE", "P3") ~ "BAJA",
      TRUE ~ nivel
    ),
    nivel = factor(nivel, levels = c("ALTA", "MEDIA", "BAJA"))
  ) %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326, remove = FALSE)

# 2. Paleta con dominio explícito
col_nivel <- c("ALTA" = "#E41A1C", "MEDIA" = "#FF7F00", "BAJA" = "#4DAF4A")
pal <- colorFactor(palette = unname(col_nivel), domain = sitios_sf$nivel, na.color = "#808080")

# 3. Función auxiliar para construir el HTML desde el link directo
construir_html_foto_link <- function(url_foto, vista) {
  # Validar que exista la URL
  if (is.na(url_foto) || url_foto == "" || url_foto == "NA") return("")
  
  paste0(
    "<div style='margin-top: 6px;'>",
    "<b>Vista ", vista, ":</b><br>",
    "<a href='", url_foto, "' target='_blank'>",
    "<img src='", url_foto, "' style='width: 100%; max-width: 230px; height: auto; border-radius: 4px; border: 1px solid #ccc; margin-top: 2px;' ",
    "onerror=\"this.onerror=null; this.parentElement.innerHTML='<b>Vista ", vista, ":</b> <i>[Imagen no disponible o requiere iniciar sesión]</i>'\">",
    "</a>",
    "</div>"
  )
}

# 4. Generar el contenido HTML para el popup de Leaflet
sitios_sf <- sitios_sf %>%
  rowwise() %>%
  mutate(
    # Pasamos los links directos directamente a la función
    html_frente = construir_html_foto_link(foto_frente, "frente"),
    html_der    = construir_html_foto_link(foto_der, "derecha"),
    html_izq    = construir_html_foto_link(foto_izq, "izquierda"),
    
    popup_content = paste0(
      "<div style='font-family: sans-serif; font-size: 13px; max-width: 240px;'>",
      "<h3 style='margin: 0 0 5px 0; color: #2c3e50;'>Microbasural: ", id, "</h3>",
      "<b>Nivel de riesgo:</b> <span style='color:", col_nivel[as.character(nivel)], "; font-weight: bold;'>", nivel, "</span><br>",
      "<b>Tipos de residuos:</b> ", coalesce(tipos, "Sin especificar"), "<br>",
      "<b>Presencia de roedores:</b> ", coalesce(roedores, "No reportado"), "<br>",
      "<b>Presencia de quema:</b> ", coalesce(quema, "No reportado"), "<br>",
      if (exists("obs") && !is.na(obs) && nchar(as.character(obs)) > 0) paste0("<b>Obs:</b> ", obs, "<br>") else "",
      "<hr style='margin: 8px 0;'>",
      html_frente,
      html_der,
      html_izq,
      "</div>"
    )
  ) %>%
  ungroup()

# 5. Crear el mapa interactivo
mapa_dinamico <- leaflet(sitios_sf) %>%
  addTiles(group = "OpenStreetMap") %>%
  addProviderTiles(providers$Esri.WorldImagery, group = "Satélite (Esri)") %>%
  addProviderTiles(providers$CartoDB.Positron, group = "CartoDB Claro") %>%
  
  addCircleMarkers(
    radius = ~case_when(nivel == "ALTA" ~ 9, nivel == "MEDIA" ~ 7, TRUE ~ 5),
    color = "#333333",
    weight = 1.2,
    fillColor = ~pal(nivel),
    fillOpacity = 0.85,
    popup = ~popup_content,
    group = "Microbasurales"
  ) %>%
  
  addLabelOnlyMarkers(
    label = ~id,
    labelOptions = labelOptions(
      noHide = TRUE,
      direction = "top",
      textOnly = FALSE,
      style = list(
        "color" = "#111111",
        "font-weight" = "bold",
        "font-size" = "11px",
        "font-family" = "sans-serif",
        "background-color" = "rgba(255, 255, 255, 0.82)",
        "border-color" = "rgba(0, 0, 0, 0.3)",
        "border-radius" = "3px",
        "box-shadow" = "1px 1px 3px rgba(0,0,0,0.2)",
        "padding" = "1px 4px"
      )
    ),
    group = "Microbasurales"
  ) %>%
  
  addLegend(
    pal = pal,
    values = ~nivel,
    title = "Nivel de riesgo",
    position = "bottomright"
  ) %>%
  
  addLayersControl(
    baseGroups = c("OpenStreetMap", "CartoDB Claro", "Satélite (Esri)"),
    overlayGroups = c("Microbasurales"),
    options = layersControlOptions(collapsed = FALSE)
  )

mapa_dinamico


# 4. TABLA DE PRIORIDAD DE INTERVENCIÓN (KABLEEXTRA) #####
library(dplyr)
library(gt)

# 1. Crear la tabla
mi_tabla <- tabla_exportable %>%
  gt() %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_body(columns = ID)
  ) %>%
  tab_style(
    style = cell_text(color = "#a93226", weight = "bold"),
    locations = cells_body(columns = Prioridad, rows = Prioridad == "ALTA")
  ) %>%
  tab_style(
    style = cell_text(color = "#d35400", weight = "bold"),
    locations = cells_body(columns = Prioridad, rows = Prioridad == "MEDIA")
  ) %>%
  tab_style(
    style = cell_text(color = "#27ae60", weight = "bold"),
    locations = cells_body(columns = Prioridad, rows = Prioridad == "BAJA")
  ) %>%
  tab_style(
    style = list(cell_fill(color = "#2c3e50"), cell_text(color = "white", weight = "bold")),
    locations = cells_column_labels()
  )

# 2. Guardar la tabla como imagen directamente a tu PC
gtsave(mi_tabla, "tabla_final.png")


library(dplyr)
library(flextable)

library(dplyr)
library(flextable)

# 1. Crear y dar formato a la tabla para Word
mi_flextable <- tabla_exportable %>%
  flextable() %>%
  # Encabezado azul oscuro con texto blanco
  bg(part = "header", bg = "#2c3e50") %>%
  color(part = "header", color = "white") %>%
  bold(part = "header") %>%
  # ID en negrita
  bold(j = "ID") %>%
  # Color condicional en la columna Prioridad
  color(i = ~ Prioridad == "ALTA",  j = "Prioridad", color = "#a93226") %>%
  color(i = ~ Prioridad == "MEDIA", j = "Prioridad", color = "#d35400") %>%
  color(i = ~ Prioridad == "BAJA",  j = "Prioridad", color = "#27ae60") %>%
  bold(j = "Prioridad") %>%
  # Configurar para que el encabezado se repita en cada página de Word
  repeat_header() %>%
  # Ajustar ancho de columnas automáticamente
  autofit()

# 2. Guardar directamente como archivo de Word
save_as_docx(mi_flextable, path = "Tabla_Priorizacion.docx")


library(dplyr)
library(gt)

# Generar archivo HTML
tabla_exportable %>%
  gt() %>%
  tab_style(style = cell_text(weight = "bold"), locations = cells_body(columns = ID)) %>%
  tab_style(style = cell_text(color = "#a93226", weight = "bold"), locations = cells_body(columns = Prioridad, rows = Prioridad == "ALTA")) %>%
  tab_style(style = cell_text(color = "#d35400", weight = "bold"), locations = cells_body(columns = Prioridad, rows = Prioridad == "MEDIA")) %>%
  tab_style(style = cell_text(color = "#27ae60", weight = "bold"), locations = cells_body(columns = Prioridad, rows = Prioridad == "BAJA")) %>%
  tab_style(style = list(cell_fill(color = "#2c3e50"), cell_text(color = "white", weight = "bold")), locations = cells_column_labels()) %>%
  gtsave("tabla_word.html")

# Abrir automáticamente en tu navegador por defecto
browseURL("tabla_word.html")
# ---------------------------------------------------------------------------
# GENERACIÓN DE ARCHIVO CSV DE PRIORIDADES DE MICROBASURALES
# ---------------------------------------------------------------------------

# 1. Selección y estructuración de los campos más importantes

datos_csv <- 
  sitios %>%
  arrange(desc(sev)) %>%
  transmute(
    id_microbasural = id,
    arroyo          = coalesce(arroyo, "Arroyo Colorado"),
    prioridad_riesgo = as.character(nivel),
    severidad       = round(sev),
    vulnerabilidad  = round(vul),
    recurrencia     = round(rec),
    accesibilidad   = round(acc),
    tipos_residuos  = coalesce(tipos, "Sin especificar"),
    presencia_roedores = coalesce(roedores, "No"),
    presencia_quema    = coalesce(quema, "No"),
    latitud         = lat,
    longitud        = lon,
    observaciones   = str_replace_all(coalesce(obs, ""), "[\r\n]", " "),
    foto = foto_frente
  )

# 2. Guardar en formato CSV (delimitado por comas y codificación UTF-8 para tildes)
write_excel_csv(datos_csv, "Prioridad_Microbasurales_Antoñico.csv")

cat("¡Archivo 'Prioridad_Microbasurales_IRSA.csv' generado con éxito!\n")


library(jsonlite)
library(dplyr)
library(tidyr)
library(purrr)
library(stringr)
library(ggplot2)
library(sf)
library(leaflet)
library(DT)
library(httr)

# ---------------------------------------------------------------------------
# 1. LECTURA Y CONSOLIDACIÓN DE DATOS (FECHA ÚNICA DE RELEVAMIENTO)
# ---------------------------------------------------------------------------
a1 <- fromJSON("form-1__arroyo-colorado.json", flatten = TRUE)$data
a2 <- fromJSON("branch-1__residuos.json", flatten = TRUE)$data

# Bitácora de tramos
bitacora <- a1 %>%
  filter(`7_Responsabilidad` == "Residuos") %>%
  transmute(
    ec5_uuid,
    # Se consolida una fecha limpia en formato Date (AÑO-MES-DÍA)
    fecha_raw  = `3_Fecha`,
    hora_raw   = `2_Hora`,
    arroyo     = `6_Arroyo`,
    tramo      = `5_Tramo`,
    creado_bit = as.POSIXct(created_at, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")
  )

# Detalle del foco de microbasural
detalle <- a2 %>%
  mutate(
    tipos_vec   = `10_Tipo_de_Residuos`,
    tipos       = map_chr(tipos_vec, ~ paste(.x, collapse = ", ")),
    n_tipos     = map_int(tipos_vec, length),
    lat         = suppressWarnings(as.numeric(`13_Ubicacin_Residuos.latitude`)),
    lon         = suppressWarnings(as.numeric(`13_Ubicacin_Residuos.longitude`)),
    roedores    = `12_Presencia_de_roed`,
    quema       = `11_Presencia_de_quem`,
    obs         = coalesce(`18_Observacin`, ""),
    obs_norm    = str_to_lower(obs),
    foto_frente = `14_Foto_Residuo`, 
    foto_der    = `16_Foto_Residuo_dere`,
    foto_izq    = `15_Foto_Residuo_Izqu`,
    creado_foco = as.POSIXct(created_at, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")
  ) %>%
  select(ec5_branch_owner_uuid, ec5_branch_uuid, creado_foco, tipos, n_tipos,
         lat, lon, roedores, quema, obs, foto_frente, foto_der, foto_izq, obs_norm)

# Unificación
sitios <- detalle %>%
  left_join(bitacora, by = c("ec5_branch_owner_uuid" = "ec5_uuid")) %>%
  arrange(creado_foco) %>%
  mutate(
    id = sprintf("MB-%02d", row_number()),
    # Priorizar fecha del formulario, si no existe toma la fecha de creación del registro
    fecha_relevamiento = coalesce(
      as.Date(fecha_raw), 
      as.Date(creado_foco)
    )
  ) %>%
  relocate(id, fecha_relevamiento)

# ---------------------------------------------------------------------------
# 2. CÁLCULO DE SUBÍNDICES IRSA
# ---------------------------------------------------------------------------
calc_severidad <- function(tipos, n_tipos, obs_norm) {
  peligroso <- if_else(str_detect(tipos, "PELIGR|PATOL|RAEE|ELECTRONIC"), 20, 0)
  volumen   <- if_else(str_detect(obs_norm, "gran cantidad|tap[oó]n|mucha cantidad|alto volumen"), 10, 3)
  variedad  <- pmin(n_tipos * 2.5, 5)
  pmin(peligroso + volumen + variedad, 35)
}

calc_vulnerabilidad <- function(roedores, quema, obs_norm) {
  quema_b <- if_else(str_detect(str_to_lower(coalesce(quema, "")), "^s"), 12, 0)
  roed_b  <- if_else(str_detect(str_to_upper(coalesce(roedores, "")), "^S"), 10, 0)
  entorno <- if_else(str_detect(obs_norm, "precari|vivienda|escuela|curso|agua|barranca|vive gente"), 8, 2)
  pmin(quema_b + roed_b + entorno, 30)
}

calc_recurrencia <- function(obs_norm) {
  frecuente <- str_detect(obs_norm, "cae de la barranca|obstruy|tap[oó]n|descarga|frecuente|diario|permanente|periodico|periódico")
  if_else(frecuente, 20, 5)
}

calc_acceso <- function(obs_norm) {
  dificil <- str_detect(obs_norm, "barranca|pendiente|desbarrancamiento|talud|inestabil|dificil acceso")
  media   <- str_detect(obs_norm, "angosta|calle")
  case_when(
    dificil ~ 3,
    media   ~ 8,
    TRUE    ~ 15
  )
}

sitios <- sitios %>%
  mutate(
    id_norm = toupper(trimws(id)),
    sev     = calc_severidad(tipos, n_tipos, obs_norm),
    vul     = calc_vulnerabilidad(roedores, quema, obs_norm),
    rec     = calc_recurrencia(obs_norm),
    acc     = calc_acceso(obs_norm),
    irsa    = sev + vul + rec + acc,
    
    nivel_calculado = case_when(
      (str_detect(str_to_lower(coalesce(quema, "")), "^s") & 
         str_detect(str_to_upper(coalesce(roedores, "")), "^S")) |
        (str_detect(tipos, "PELIGR|PATOL|RAEE") & sev >= 25) |
        irsa >= 60 ~ "ALTA",
      irsa < 30 | (acc == 3 & !str_detect(tipos, "PELIGR|PATOL|RAEE") & sev <= 10) ~ "BAJA",
      TRUE ~ "MEDIA"
    ),
    
    nivel = case_when(
      id_norm %in% c("MB-05", "MB-10", "MB-11", "MB-12", "MB-14", "MB-15", "MB-16", "MB-17", "MB-18", "MB-21") ~ "ALTA",
      id_norm %in% c("MB-08", "MB-09", "MB-20", "MB-22") ~ "MEDIA",
      id_norm %in% c("MB-13", "MB-19") ~ "BAJA",
      TRUE ~ nivel_calculado
    ),
    nivel = factor(nivel, levels = c("ALTA", "MEDIA", "BAJA"))
  )

# ---------------------------------------------------------------------------
# 3. CONSTRUCCIÓN DE LA TABLA DINÁMICA (CON LA FECHA ÚNICA CORREGIDA)
# ---------------------------------------------------------------------------
# ---------------------------------------------------------------------------
# 4. TABLA DE PRIORIDAD DE INTERVENCIÓN (DT)
# ---------------------------------------------------------------------------
library(DT)
library(dplyr)
library(stringr)

# 1. Preparar el dataset limpio asegurando la fecha unificada
# tabla_exportable <-
  sitios %>%
  arrange(desc(irsa), desc(sev)) %>%
  transmute(
    ID = id,
    # Se usa fecha_relevamiento (coalesce entre manual y creación)
    Fecha = if_else(is.na(fecha), "", format(fecha, "%d/%m/%Y")),
    Arroyo = coalesce(arroyo, "Arroyo Colorado"),
    Tramo = coalesce(tramo, "Sin tramo"),
    Prioridad = as.character(nivel),
    `Tipos de Residuo` = coalesce(tipos, "Sin especificar"),
    Roedores = coalesce(roedores, "No"),
    Quema = coalesce(quema, "No"),
    `Accesibilidad` = case_when(
      acc == 3  ~ "Difícil (Barranca/Pendiente)",
      acc == 8  ~ "Media (Calle/Callejón)",
      acc == 15 ~ "Fácil (Maquinaria pesada)",
      TRUE      ~ "Fácil"
    ),
    Observaciones = coalesce(obs, "")
  )

# 2. Generar la tabla interactiva con botones de exportación
datatable(
  tabla_exportable,
  extensions = 'Buttons',
  options = list(
    dom = 'Bfrtip',
    buttons = list(
      list(extend = 'copy', text = 'Copiar al portapapeles'),
      list(extend = 'excel', filename = 'Priorizacion_Microbasurales'),
      list(extend = 'csv', filename = 'Priorizacion_Microbasurales'),
      list(extend = 'pdf', filename = 'Priorizacion_Microbasurales')
    ),
    pageLength = 25,
    language = list(
      search = "Buscar:",
      paginate = list(next = "Siguiente", previous = "Anterior")
    )
  ),
  rownames = FALSE,
  class = 'display compact cell-border'
)




#### descarga de fotos

library(tidyverse)
library(httr)

# 1. Definir el directorio donde se guardarán las fotos
dir_fotos <- "multimedia/fotos_microbasurales"
if (!dir.exists(dir_fotos)) dir.create(dir_fotos)

# 2. URL base de la API de Epicollect5 para este proyecto
url_base <- "https://five.epicollect.net/api/media/estado-situacional-ambiental-cuencas-parana-v2?type=photo&format=entry_original&name="

# 3. Función para descargar una foto individual
descargar_foto <- function(nombre_archivo, id_registro, vista) {
  # Verificar si la variable está vacía o es NA
  if (is.na(nombre_archivo) || nombre_archivo == "") return(NULL)
  
  # Construir URL y la ruta de destino (ej: fotos_microbasurales/MB-01_frent.jpg)
  url_foto <- paste0(url_base, nombre_archivo)
  extension <- tools::file_ext(nombre_archivo)
  if (extension == "") extension <- "jpg" # Extensión por defecto si no la trae
  
  ruta_destino <- file.path(dir_fotos, paste0(id_registro, "_", vista, ".", extension))
  
  # Descarga segura
  tryCatch({
    res <- GET(url_foto, write_disk(ruta_destino, overwrite = TRUE))
    if (status_code(res) != 200) {
      warning(paste("No se pudo descargar:", url_foto, "- Código:", status_code(res)))
      if (file.exists(ruta_destino)) file.remove(ruta_destino)
    }
  }, error = function(e) {
    message(paste("Error al descargar la foto del ID", id_registro, ":", e$message))
  })
}

# 4. Iterar sobre la tabla 'sitios' para bajar las imágenes
pwalk(
  list(
    f = sitios$foto_frente,
    d = sitios$foto_der,
    i = sitios$foto_izq,
    id = sitios$id
  ),
  function(f, d, i, id) {
    descargar_foto(f, id, "frent")
    descargar_foto(d, id, "der")
    descargar_foto(i, id, "izq")
  }
)

##### Obtener las coordinedas ####


# ---------------------------------------------------------------------------
# 6. EXPORTACIÓN A ARCHIVO CSV CON LINKS A GOOGLE MAPS Y OPENSTREETMAP
# ---------------------------------------------------------------------------
library(readr)

# 1. Crear el dataset para exportación con las URLs geográficas
csv_microbasurales <- sitios_sf %>%
  st_drop_geometry() %>% # Quitamos la geometría para trabajar como data.frame/tibble
  transmute(
    ID = id,
    Prioridad = as.character(nivel),
    Fecha = fecha,
    Latitud = lat,
    Longitud = lon,
    # Construcción sintáctica de enlaces directos de geolocalización
    Link_Google_Maps = sprintf("https://www.google.com/maps?q=%f,%f", lat, lon),
    Link_OpenStreetMap = sprintf("https://www.openstreetmap.org/?mlat=%f&mlon=%f#map=18/%f/%f", lat, lon, lat, lon),
  )

library(dplyr)
library(httr)
library(purrr)
library(sf)

# Función para consultar la API pública de TinyURL
acortar_url <- function(url_larga) {
  if (is.na(url_larga) || url_larga == "") return("")
  
  res <- GET(paste0("https://tinyurl.com/api-create.php?url=", URLencode(url_larga)))
  if (status_code(res) == 200) {
    return(content(res, as = "text", encoding = "UTF-8"))
  } else {
    return(url_larga) # En caso de falla de red, conserva la URL original
  }
}

# Aplicación en la generación de datos
csv_microbasurales_cortos <- sitios_sf %>%
  st_drop_geometry() %>%
  mutate(
    url_gmaps_larga = sprintf("https://www.google.com/maps?q=%f,%f", lat, lon),
    url_osm_larga   = sprintf("https://www.openstreetmap.org/?mlat=%f&mlon=%f#map=18/%f/%f", lat, lon, lat, lon)
  ) %>%
  rowwise() %>%
  transmute(
    ID = id,
    Fecha = fecha,
    Prioridad = as.character(nivel),
    # Llamada a la API para comprimir la cadena de texto
    Link_Google_Maps = acortar_url(url_gmaps_larga),
    Link_OSM         = acortar_url(url_osm_larga)
  ) %>%
  ungroup()

write_csv(csv_microbasurales_cortos, "microbasurales_urls_cortas.csv")


# 2. Guardar el archivo CSV
write_csv(csv_microbasurales, "microbasurales_links_geolocalizacion.csv")
