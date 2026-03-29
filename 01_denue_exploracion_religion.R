###############################################################################
# DESCARGA AUTOMÁTICA DE DENUE                                                #
# Asociaciones y organizaciones religiosas (SCIAN 813210)                     #
###############################################################################

# ¿Qué hace este script?:
# - Descarga registros del DENUE (SCIAN 813210) para una o varias entidades
# - Permitir uso amigable sin editar parámetros dentro del script
# - Imputa información de religión con precisión de entre 60% y 70%
# - Exportar CSV y RData si la persona usuaria así lo elige
# - Generar identificadores analíticos para trabajo a nivel colonia

# MODO DE USO:
# - Ejecutar el script completo
# - Responder las preguntas en consola

#### 1. PAQUETES ----
# El bloque está blindado, descarga en automático los paquetes que no estén instalados

paquetes <- c("tidyverse", "janitor", "httr2", "glue", "fs", "pacman")

instalar_si_falta <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, quiet = TRUE)
  }
}

invisible(lapply(paquetes, instalar_si_falta))

library(pacman)

p_load(tidyverse, janitor, httr2, glue, fs)

#### 2. PARÁMETROS TÉCNICOS GENERALES ----

# Código SCIAN para asociaciones y organizaciones religiosas
SCIAN_RELIGION <- "813210"

# Pausa breve entre llamadas para no saturar la API, modificar hacia arriba si se traba mucho
PAUSA_ENTRE_LLAMADAS <- 1

# Mostrar mensajes de avance en el código, sirve para saber en qué momento de la ejecución va
VERBOSE_DESCARGA <- TRUE

# Generar identificadores analíticos de colonia por default. Construye un ID de colonia
GENERAR_IDS_COLONIA <- TRUE

#### 3. CATÁLOGO DE ENTIDADES ----

catalogo_entidades <- tibble::tribble(~cve_ent, ~entidad,
                                      "01", "Aguascalientes",
                                      "02", "Baja California",
                                      "03", "Baja California Sur",
                                      "04", "Campeche",
                                      "05", "Coahuila de Zaragoza",
                                      "06", "Colima",
                                      "07", "Chiapas",
                                      "08", "Chihuahua",
                                      "09", "Ciudad de México",
                                      "10", "Durango",
                                      "11", "Guanajuato",
                                      "12", "Guerrero",
                                      "13", "Hidalgo",
                                      "14", "Jalisco",
                                      "15", "México",
                                      "16", "Michoacán de Ocampo",
                                      "17", "Morelos",
                                      "18", "Nayarit",
                                      "19", "Nuevo León",
                                      "20", "Oaxaca",
                                      "21", "Puebla",
                                      "22", "Querétaro",
                                      "23", "Quintana Roo",
                                      "24", "San Luis Potosí",
                                      "25", "Sinaloa",
                                      "26", "Sonora",
                                      "27", "Tabasco",
                                      "28", "Tamaulipas",
                                      "29", "Tlaxcala",
                                      "30", "Veracruz de Ignacio de la Llave",
                                      "31", "Yucatán",
                                      "32", "Zacatecas")

#### 4. FUNCIONES AUXILIARES ----
# Estandariza texto para comparaciones robustas.
normalizar_texto <- function(x) {
  x <- as.character(x)
  x <- iconv(x, to = "ASCII//TRANSLIT")
  x <- toupper(x)
  stringr::str_squish(x)
}

# Convierte texto a formato amigable para nombres de archivo.
slug_texto <- function(x) {
  x <- normalizar_texto(x)
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "_", x)
  gsub("^_|_$", "", x)
}

# Estandariza la ruta local para guardar el csv y/o el RData
limpiar_directorio <- function(x) {
  x <- trimws(x)
  x <- gsub('^["\']+|["\']+$', "", x)
  x <- path.expand(x)
  x
}

# Limpia entradas del tipo: Guerrero, Guerrero, Chiapas, c("Guerrero", "Chiapas"), 07, 12
parsear_entrada_vector <- function(x) {
  x <- trimws(x)
  
  if (x == "") {
    return(character(0))
  }
  
  x <- gsub("^c\\s*\\(", "", x, ignore.case = TRUE)
  x <- gsub("\\)$", "", x)
  x <- gsub("[\"']", "", x)
  
  partes <- strsplit(x, ",")[[1]]
  partes <- trimws(partes)
  partes[partes != ""]
}

# Muestra el catálogo de entidades válidas por si se ingresa una entidad que no se reconoce
mostrar_catalogo_entidades <- function(catalogo = catalogo_entidades) {
  cat("\nEntidades válidas en el catálogo:\n")
  cat(paste0("- ", catalogo$entidad), sep = "\n")
  cat("\n")
}

# Pregunta sí/no con validación.
solicitar_si_no <- function(pregunta, default = TRUE) {
  repeat {
    sufijo <- if (default) " [S/n]: " else " [s/N]: "
    respuesta <- tolower(trimws(readline(paste0(pregunta, sufijo))))
    
    if (respuesta == "") {
      return(default)
    }
    
    if (respuesta %in% c("s", "si", "sí", "y", "yes")) {
      return(TRUE)
    }
    
    if (respuesta %in% c("n", "no")) {
      return(FALSE)
    }
    
    cat("Respuesta no válida. Escribe S o N.\n")
  }
}

# Pregunta texto libre con valor por default opcional.
solicitar_texto <- function(pregunta, default = NULL, obligatorio = FALSE) {
  repeat {
    prompt <- if (!is.null(default)) {
      paste0(pregunta, " [", default, "]: ")
    } else {
      paste0(pregunta, ": ")
    }
    
    respuesta <- trimws(readline(prompt))
    
    if (respuesta == "" && !is.null(default)) {
      return(default)
    }
    
    if (respuesta == "" && obligatorio) {
      cat("Este campo no puede quedar vacío.\n")
      next
    }
    
    return(respuesta)
  }
}

# Convierte una lista de entidades (códigos o nombres) a claves oficiales.
resolver_entidades <- function(entidades, catalogo = catalogo_entidades) {
  if (length(entidades) == 1) {
    valor_unico <- normalizar_texto(entidades)
    if (valor_unico %in% c("NACIONAL", "TODAS", "TODOS", "TODA", "TODO", "TODA LA REPUBLICA", "REPUBLICA", "MEXICO")) {
      return(catalogo$cve_ent)
    }
  }
  
  salida <- character(0)
  no_encontradas <- character(0)
  
  for (ent in entidades) {
    ent_limpia <- stringr::str_squish(as.character(ent))
    ent_norm <- normalizar_texto(ent_limpia)
    
    if (grepl("^\\d{1,2}$", ent_limpia)) {
      codigo <- stringr::str_pad(ent_limpia, width = 2, side = "left", pad = "0")
      
      if (codigo %in% catalogo$cve_ent) {
        salida <- c(salida, codigo)
      } else {
        no_encontradas <- c(no_encontradas, ent_limpia)
      }
      
    } else {
      idx <- match(ent_norm, normalizar_texto(catalogo$entidad))
      
      if (!is.na(idx)) {
        salida <- c(salida, catalogo$cve_ent[[idx]])
      } else {
        no_encontradas <- c(no_encontradas, ent_limpia)
      }
    }
  }
  
  salida <- unique(salida)
  
  if (length(no_encontradas) > 0) {
    warning(
      paste(
        "No se reconocieron estas entidades:",
        paste(no_encontradas, collapse = ", ")
      )
    )
  }
  
  salida
}

# Prepara la extracción de municipios y localidades a partir de "ubicacion" y "area_geo"
derivar_geografia_denue <- function(df) {
  if (is.null(df) || nrow(df) == 0) {
    return(df)
  }
  
  df %>%
    tidyr::separate(col = ubicacion,
                    into = c("nombre_localidad", "nombre_municipio", "nombre_entidad"),
                    sep = ",\\s*",
                    fill = "right",
                    extra = "merge",
                    remove = FALSE) %>%
    dplyr::mutate(nombre_localidad = stringr::str_squish(nombre_localidad),
                  nombre_municipio = stringr::str_squish(nombre_municipio),
                  nombre_entidad   = stringr::str_squish(nombre_entidad),
                  cve_entidad      = substr(area_geo, 1, 2),
                  cve_municipio    = substr(area_geo, 3, 5),
                  cve_localidad    = substr(area_geo, 6, 9))
      
}

# Construye el nombre del archivo consolidado con base en las entidades elegidas.
construir_nombre_consolidado <- function(codigos_entidad,
                                         catalogo = catalogo_entidades,
                                         prefijo = "denue_religion") {
  
  nombres_entidad <- catalogo$entidad[match(codigos_entidad, catalogo$cve_ent)]
  nombres_slug <- slug_texto(nombres_entidad)
  
  sufijo <- if (length(codigos_entidad) == nrow(catalogo)) {
    "toda_la_republica"
  } else {
    paste(nombres_slug, collapse = "_")
  }
  
  paste0(prefijo, "_", sufijo, ".csv")
}

# Nombres de archivo sin extensión
construir_nombre_base <- function(codigos_entidad,
                                  catalogo = catalogo_entidades,
                                  prefijo = "denue_religion") {
  
  nombres_entidad <- catalogo$entidad[match(codigos_entidad, catalogo$cve_ent)]
  nombres_slug <- slug_texto(nombres_entidad)
  
  sufijo <- if (length(codigos_entidad) == nrow(catalogo)) {
    "toda_la_republica"
  } else {
    paste(nombres_slug, collapse = "_")
  }
  
  paste0(prefijo, "_", sufijo)
}

construir_nombre_consolidado <- function(codigos_entidad,
                                         catalogo = catalogo_entidades,
                                         prefijo = "denue_religion") {
  paste0(construir_nombre_base(codigos_entidad = codigos_entidad,
                               catalogo = catalogo,
                               prefijo = prefijo),".csv")
}

#### 5. MANEJO DEL TOKEN INEGI ----
# Busca el token en ~/.Renviron.
# Si no existe, ofrece abrir el archivo y la página donde se pide para configurarlo.
asegurar_token_inegi <- function() {
  token <- Sys.getenv("TOKEN_INEGI")
  
  while (!nzchar(token)) {
    cat("\nNo se encontró TOKEN_INEGI en las variables de entorno.\n")
    cat("Para utilizar este script es necesario contar con un token personal de INEGI.\n\n")
    cat("Se abrirán dos elementos:\n")
    cat("1) La página oficial para solicitar el token\n")
    cat("2) El archivo ~/.Renviron para registrarlo\n\n")
    cat("Instrucciones:\n")
    cat("  a) Solicita el token en la página oficial usando tu correo electrónico\n")
    cat("  b) Copia el token recibido por correo\n")
    cat("  c) Registra en ~/.Renviron una línea con el siguiente formato:\n")
    cat("     TOKEN_INEGI=tu_token_aqui\n")
    cat("  d) Guarda el archivo\n")
    cat("  e) Regresa a R y presiona Enter para continuar\n\n")
    cat("Nota:\n")
    cat("  - No deben usarse comillas\n")
    cat("  - No debe usarse el operador <-\n\n")
    
    abrir <- solicitar_si_no("¿Quieres abrir ahora la página de solicitud y ~/.Renviron?",
                             default = TRUE)
      
    if (!abrir) {
      stop("Proceso cancelado. Solicita tu token, guárdalo en ~/.Renviron ",
           "y vuelve a ejecutar el script.")
    }
    
    # Abrir página oficial para solicitar el token
    utils::browseURL("https://www.inegi.org.mx/app/api/denue/v1/tokenVerify.aspx")
    
    # Abrir archivo de variables de entorno
    file.edit("~/.Renviron")
    
    cat("\nCuando ya hayas solicitado y guardado el token, presiona Enter para continuar.")
    invisible(readline())
    
    # Recargar .Renviron sin reiniciar R
    readRenviron("~/.Renviron")
    token <- Sys.getenv("TOKEN_INEGI")
    
    if (!nzchar(token)) {
      cat("\nAún no se detecta TOKEN_INEGI.\n")
      cat("Verifica que en ~/.Renviron exista una línea con este formato exacto:\n")
      cat("TOKEN_INEGI=tu_token_aqui\n\n")
      cat("Importante:\n")
      cat("- No uses comillas\n")
      cat("- No uses <-\n")
      cat("- Guarda el archivo antes de volver a intentar\n\n")
    }
  }
  
  cat("\nTOKEN_INEGI detectado correctamente.\n")
  token
}

#### 6. FUNCIONES DE CONSULTA A LA API DENUE ----
# Cuantifica cuántos registros existen para un área geográfica.
cuantificar_denue <- function(area_codigo,
                              token,
                              scian = SCIAN_RELIGION,
                              estrato = "0") {
  
  url <- glue::glue("https://www.inegi.org.mx/app/api/denue/v1/consulta/Cuantificar/",
                    "{scian}/",
                    "{area_codigo}/",
                    "{estrato}/",
                    "{token}")
    
  httr2::request(url)  %>%
    httr2::req_timeout(60) %>%
    httr2::req_perform() %>%
    httr2::resp_body_json(simplifyVector = TRUE) %>%
    tibble::as_tibble() %>%
    janitor::clean_names() %>%
    dplyr::mutate(total = as.integer(total))
}

# Consulta un bloque de registros usando BuscarAreaAct.
# Esta función permite trabajar por: entidad, municipio, localidad, AGEB, manzana
# En esta versión la automatización principal se hace a nivel entidad y por bloques de hasta 1000 registros.
consultar_denue_api <- function(estado_codigo,
                                token,
                                municipio_codigo = "0",
                                localidad_codigo = "0",
                                ageb_codigo = "0",
                                manzana_codigo = "0",
                                scian = SCIAN_RELIGION,
                                reg_ini = 1,
                                reg_fin = 1000,
                                nombre = "0",
                                id_establecimiento = "0",
                                max_intentos = 4,
                                pausa_reintento = 2) {
  
  url <- glue::glue("https://www.inegi.org.mx/app/api/denue/v1/consulta/BuscarAreaAct/",
                    "{estado_codigo}/",
                    "{municipio_codigo}/",
                    "{localidad_codigo}/",
                    "{ageb_codigo}/",
                    "{manzana_codigo}/",
                    "0/",
                    "0/",
                    "0/",
                    "{scian}/",
                    "{nombre}/",
                    "{reg_ini}/",
                    "{reg_fin}/",
                    "{id_establecimiento}/",
                    "{token}")
  
  intento <- 1
  
  while (intento <= max_intentos) {
    resultado <- tryCatch({
      respuesta <- httr2::request(url) %>%
        httr2::req_timeout(90) %>%
        httr2::req_perform()
      
      datos <- httr2::resp_body_json(respuesta, simplifyVector = TRUE)
      
      if (is.null(datos) || length(datos) == 0) {
        return(NULL)
      }
      
      tibble::as_tibble(datos) %>%
        janitor::clean_names() %>%
        dplyr::mutate(estado_consulta    = estado_codigo,
                      municipio_consulta = municipio_codigo,
                      localidad_consulta = localidad_codigo,
                      ageb_consulta      = ageb_codigo,
                      manzana_consulta   = manzana_codigo,
                      scian_consulta     = scian,
                      reg_ini_consulta   = reg_ini,
                      reg_fin_consulta   = reg_fin)
      
    }, error = function(e) {
      # Acá se manejan warnings para identificar si la conexión falló y no se completó la descarga
      if (intento < max_intentos) {
        warning(glue::glue("Intento {intento}/{max_intentos} falló para ",
                           "estado={estado_codigo}, municipio={municipio_codigo}, ",
                           "localidad={localidad_codigo}, rango={reg_ini}-{reg_fin}. ",
                           "Reintentando... Detalle: {e$message}"))
          
        Sys.sleep(pausa_reintento)
       
         return("REINTENTAR")
      } else {
        warning(glue::glue("Error definitivo en consulta: estado={estado_codigo}, ",
                           "municipio={municipio_codigo}, localidad={localidad_codigo}, ",
                           "rango={reg_ini}-{reg_fin}. Detalle: {e$message}"))
          
        return(NULL)
      }
    })
    
    if (!is.character(resultado) || resultado != "REINTENTAR") {
      return(resultado)
    }
    
    intento <- intento + 1
  }
  
  NULL
}

# Descarga todos los registros de una entidad, en bloques sucesivos.
# Nota metodológica: Esta función garantiza cobertura por entidad, pero todavía no implementa una partición territorial fina municipio -> localidad. Es decir, no genera bucles por municipio ni por localidad
descargar_denue_entidad <- function(estado_codigo,
                                    token,
                                    scian = SCIAN_RELIGION,
                                    lote = 1000,
                                    pausa = PAUSA_ENTRE_LLAMADAS,
                                    verbose = VERBOSE_DESCARGA) {
  
  conteo <- cuantificar_denue(area_codigo = estado_codigo,
                              token = token,
                              scian = scian)
    
  total_registros <- conteo$total[[1]]
  
  if (is.na(total_registros) || total_registros == 0) {
    warning(glue::glue("No hay registros para la entidad {estado_codigo}"))
    return(NULL)
  }
  
  if (verbose) {
    message(glue::glue(
      "Entidad {estado_codigo}: {total_registros} registros detectados."
    ))
  }
  
  inicios <- seq(1, total_registros, by = lote)
  resultados <- vector("list", length(inicios))
  
  for (i in seq_along(inicios)) {
    reg_ini <- inicios[i]
    reg_fin <- min(reg_ini + lote - 1, total_registros)
    
    if (verbose) {
      message(glue::glue("Descargando bloque {i}/{length(inicios)}: {reg_ini}-{reg_fin}"))
      }
    
    
    resultados[[i]] <- consultar_denue_api(estado_codigo = estado_codigo,
                                           token = token,
                                           scian = scian,
                                           reg_ini = reg_ini,
                                           reg_fin = reg_fin)
      
    Sys.sleep(pausa)
  }
  
  salida <- dplyr::bind_rows(resultados) %>%
    dplyr::distinct(id, .keep_all = TRUE)
  
  if (verbose) {
    message(glue::glue("Descarga completa: {nrow(salida)} filas únicas recuperadas."))
    }
  
  salida
}

#### 7. PREPARACIÓN ANALÍTICA Y EXPORTACIÓN ----
# Genera identificadores útiles para trabajo a nivel colonia.
# Importante: id_colonia NO es una clave oficial de INEGI, es una llave analítica construida (usa estado + municipio + localidad + colonia estandarizada)
# También se genera id_microzona usando AGEB y manzana.
obtener_columna <- function(df, candidatos, default = NA_character_) {
  candidatos_encontrados <- intersect(candidatos, names(df))
  
  if (length(candidatos_encontrados) > 0) {
    return(df[[candidatos_encontrados[1]]])
  }
  
  rep(default, nrow(df))
}

preparar_denue_colonia <- function(df) {
  if (is.null(df) || nrow(df) == 0) {
    return(df)
  }
  
  estado_base <- obtener_columna(df,
                                 c("nombre_entidad", "entidad", "nom_ent", "estado", "entidad_nombre"),
                                 default = NA_character_)
    
  
  municipio_base <- obtener_columna(df,
                                    c("nombre_municipio", "municipio", "nom_mun", "nom_mpio", "mpio"),
                                    default = NA_character_)
    
  
  localidad_base <- obtener_columna(df,
                                    c("nombre_localidad", "localidad", "nom_loc"),
                                    default = NA_character_)
    
  colonia_base <- obtener_columna(df,
                                  c("colonia"),
                                  default = NA_character_)
    
  ageb_base <- obtener_columna(df,
                               c("ageb"),
                               default = NA_character_)
    
  manzana_base <- obtener_columna(df,
                                  c("manzana"),
                                  default = NA_character_)
    
  df %>%
    dplyr::mutate(estado_base = estado_base,
                  municipio_base = municipio_base,
                  localidad_base = localidad_base,
                  colonia_base = colonia_base,
                  ageb_base = ageb_base,
                  manzana_base = manzana_base,
                  estado_std = normalizar_texto(estado_base),
                  municipio_std = normalizar_texto(municipio_base),
                  localidad_std = normalizar_texto(localidad_base),
                  colonia_std = normalizar_texto(colonia_base),
                  id_colonia = dplyr::if_else(is.na(colonia_base) | colonia_std == "",
                                              NA_character_,
                                              paste(cve_entidad,
                                                    cve_municipio,
                                                    cve_localidad,
                                                    colonia_std,
                                                    sep = "_")),
                  id_microzona = paste(cve_entidad,
                                       cve_municipio,
                                       cve_localidad,
                                       dplyr::coalesce(as.character(ageb_base), "SIN_AGEB"),
                                       dplyr::coalesce(as.character(manzana_base), "SIN_MANZANA"),
                                       sep = "_"))
}

# Clasificación del tipo de religión
clasificar_religion_tentativa <- function(df) {
  
  if (is.null(df) || nrow(df) == 0) return(df)
  
  # Normalizar cada campo por separado (NO combinarlos)
  nombre_std <- normalizar_texto(dplyr::coalesce(df$nombre, ""))
  razon_std  <- normalizar_texto(dplyr::coalesce(df$razon_social, ""))
  
  patron_mariano <- paste(c("NUESTRA\\s+SENORA",
                            "NTRA\\.?\\s*SRA\\.?",
                            "N\\.?\\s*SRA\\.?",
                            "VIRGEN\\s+DE(LA|L)?",
                            "INMACULADA\\s+CONCEPCION",
                            "MARIA\\s+AUXILIADORA"),
                          collapse = "|")
    
  patron_catolico_nombre <- paste(c("PARROQUIA",
                                    "CAPILLA CATOLIC",
                                    "DIOCESIS",
                                    "CATEDRAL",
                                    "BASILICA",
                                    "SANTUARIO",
                                    "SEMINARIO CATOLIC",
                                    "TEMPLO CATOLIC",
                                    "TEMPLO EXPIATORIO",
                                    "IGLESIA CATOLIC",
                                    "RECTORIA",
                                    "PRELATURA",
                                    "VICARIA",
                                    patron_mariano), 
                                  collapse = "|")
    
  patron_catolico_razon <- paste(c("CATOLIC",
                                   "PARROQUIA",
                                   "DIOCESIS",
                                   "CATEDRAL",
                                   patron_mariano),
                                 collapse = "|")
    
  df %>%
    dplyr::mutate(
      # Clasificación basada en nombre del establecimiento
      .religion_por_nombre = dplyr::case_when(stringr::str_detect(nombre_std, "TESTIGOS DE JEHOVA|SALON DEL REINO") ~
                                                "Testigos de Jehová",
                                              stringr::str_detect(nombre_std, "SANTOS DE LOS ULTIMOS DIAS|JESUCRISTO DE LOS SANTOS|MORMON") ~ "Santos de los Últimos Días", stringr::str_detect(nombre_std, patron_catolico_nombre) ~
                                                "Católica",
                                              
                                              stringr::str_detect(nombre_std, "CAPILLA") ~
                                                "Católica (probable)",
                                              
                                              stringr::str_detect(nombre_std, "ADVENTISTA") ~
                                                "Adventista",
                                              
                                              stringr::str_detect(nombre_std, "LUZ DEL MUNDO|IGLESIA DE DIOS VIVO|HERMOSA PROVINCIA") ~ "Luz del Mundo",
                                              
                                              stringr::str_detect(nombre_std, "SAN JUAN BAUTISTA|CAPILLA DE SAN JUAN BAUTISTA|PARROQUIA DE SAN JUAN BAUTISTA") ~ "Católica",
                                              
                                              # Protestantes/Evangélicos — categoría agregada del censo INEGI
                                              # (incluye antes: Presbiteriana, Metodista, Bautista, Pentecostal, Cristiana evangélica)
                                              stringr::str_detect(
                                                nombre_std,
                                                "PRESBITER|METODIST|BAUTIST|PENTECOST|ASAMBLEA DE DIOS|ASAMBLEAS DE DIOS|EVANGELICA|EVANGELICO|CRISTIANA|CRISTIANO|JESUCRISTO|CARISMAT|TEMPLO CRISTIANO|TEMPLO EVANGELICO|TEMPLO PENTECOST|MINISTERIO|CENTRO CRISTIANO|CASA DE ORACION"
                                              ) ~ "Protestante/Evangélica",
                                            
                                              stringr::str_detect(nombre_std, "SINAGOGA|JUDIA|JUDIO|HEBRE") ~ "Judía",
                                              
                                              stringr::str_detect(nombre_std, "MEZQUITA|ISLAMICA|ISLAMICO|MUSLIM") ~ "Islámica",
                                              
                                              stringr::str_detect(nombre_std, "TEMPLO") ~ "Templo (sin denominación clara)",
                                              
                                              stringr::str_detect(nombre_std, "IGLESIA") ~ "Iglesia (sin denominación clara)",
                                              TRUE ~ NA_character_),
        
      # Clasificación de respaldo por razón social
      .religion_por_razon = dplyr::case_when(stringr::str_detect(razon_std, "TESTIGOS DE JEHOVA") ~
                                               "Testigos de Jehová",
                                             
                                             stringr::str_detect(razon_std,
                                                                 "SANTOS DE LOS ULTIMOS DIAS|MORMON") ~ "Santos de los Últimos Días",
                                             stringr::str_detect(razon_std, patron_catolico_razon) ~  "Católica",
                                             
                                             stringr::str_detect(razon_std,"SAN JUAN BAUTISTA|CAPILLA DE SAN JUAN BAUTISTA|PARROQUIA DE SAN JUAN BAUTISTA") ~ "Católica",
                                             
                                             stringr::str_detect(razon_std, "ADVENTISTA") ~ "Adventista",
                                             
                                             stringr::str_detect(razon_std, "LUZ DEL MUNDO|IGLESIA DE DIOS VIVO|HERMOSA PROVINCIA") ~ "Luz del Mundo",
                                             
                                             stringr::str_detect(razon_std,
                                               "PRESBITER|METODIST|BAUTIST|PENTECOST|ASAMBLEA DE DIOS|ASAMBLEAS DE DIOS|EVANGELICA|EVANGELICO|CRISTIANA|CRISTIANO|JESUCRISTO|CARISMAT|TEMPLO CRISTIANO|TEMPLO EVANGELICO|TEMPLO PENTECOST|MINISTERIO|CENTRO CRISTIANO|CASA DE ORACION"
                                             ) ~ "Protestante/Evangélica",
                                             
                                             stringr::str_detect(razon_std, "SINAGOGA|JUDIA|JUDIO") ~ "Judía",
                                             
                                             stringr::str_detect(razon_std, "ISLAMICA|ISLAMICO|MUSLIM") ~ "Islámica",
                                             
                                             TRUE ~ NA_character_),
      
      religion_inferida = dplyr::case_when(!is.na(.religion_por_nombre) ~ .religion_por_nombre,
                                           !is.na(.religion_por_razon)  ~ .religion_por_razon,
                                           TRUE ~ "No identificable"),
        
      fuente_clasificacion = dplyr::case_when(!is.na(.religion_por_nombre) ~ "nombre",
                                              !is.na(.religion_por_razon)  ~ "razon_social",
                                              TRUE ~ "sin_clasificar"),
        
      religion_inferida_confianza = dplyr::case_when(fuente_clasificacion == "nombre" &
                                                       religion_inferida %in% c("Testigos de Jehová",
                                                                                "Santos de los Últimos Días",
                                                                                "Adventista",
                                                                                "Luz del Mundo",
                                                                                "Judía",
                                                                                "Islámica") ~ "alta",
                                                     fuente_clasificacion == "nombre" & religion_inferida %in% c("Católica", "Protestante/Evangélica") ~ "media_alta",
                                                     fuente_clasificacion == "nombre" & religion_inferida == "Católica (probable)" ~ "media",
                                                     fuente_clasificacion == "nombre" & religion_inferida %in% c("Templo (sin denominación clara)",
                                                                                                                 "Iglesia (sin denominación clara)") ~ "baja",
                                                     fuente_clasificacion == "razon_social" ~ "baja",
                                                     TRUE ~ "muy_baja")) %>%
    dplyr::select(-dplyr::starts_with(".religion_por_"))
}

# Escapa texto para HTML simple
escape_html <- function(x) {
  x <- as.character(x)
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  x
}

# Convierte un data.frame a una tabla HTML básica
tabla_a_html <- function(df, titulo = "Tabla de revisión") {
  if (is.null(df)) df <- data.frame()
  
  encabezados <- paste0(
    "<tr>",
    paste(sprintf("<th>%s</th>", escape_html(names(df))), collapse = ""),
    "</tr>"
  )
  
  filas <- if (nrow(df) > 0) {
    apply(df, 1, function(fila) {
      paste0(
        "<tr>",
        paste(sprintf("<td>%s</td>", escape_html(fila)), collapse = ""),
        "</tr>"
      )
    })
  } else {
    "<tr><td colspan='100%'><em>Sin registros para mostrar</em></td></tr>"
  }
  
  paste0(
    "<!DOCTYPE html>",
    "<html><head><meta charset='UTF-8'>",
    "<title>", escape_html(titulo), "</title>",
    "<style>",
    "body{font-family:Arial,Helvetica,sans-serif;margin:24px;}",
    "h1{font-size:20px;margin-bottom:16px;}",
    "table{border-collapse:collapse;width:100%;font-size:14px;}",
    "th,td{border:1px solid #ccc;padding:8px;text-align:left;vertical-align:top;}",
    "th{background:#f5f5f5;position:sticky;top:0;}",
    "tr:nth-child(even){background:#fafafa;}",
    "</style></head><body>",
    "<h1>", escape_html(titulo), "</h1>",
    "<table>",
    encabezados,
    paste(filas, collapse = "\n"),
    "</table></body></html>"
  )
}

# Abre una tabla en visor de RStudio si existe; si no, abre HTML en navegador
abrir_tabla_diagnostico <- function(df, titulo, metodo = c("auto", "viewer", "browser")) {
  metodo <- match.arg(metodo)
  
  if (!interactive()) {
    return(invisible(FALSE))
  }
  
  usar_viewer <- FALSE
  
  if (metodo == "viewer") {
    usar_viewer <- TRUE
  }
  
  if (metodo == "auto") {
    usar_viewer <- requireNamespace("rstudioapi", quietly = TRUE) &&
      isTRUE(tryCatch(rstudioapi::isAvailable(), error = function(e) FALSE))
  }
  
  if (usar_viewer) {
    ok <- tryCatch({
      utils::View(df, title = titulo)
      TRUE
    }, error = function(e) FALSE)
    
    if (ok) {
      return(invisible(TRUE))
    }
  }
  
  archivo_html <- tempfile(
    pattern = paste0(gsub("[^A-Za-z0-9]+", "_", titulo), "_"),
    fileext = ".html"
  )
  
  writeLines(tabla_a_html(df, titulo = titulo), archivo_html, useBytes = TRUE)
  utils::browseURL(archivo_html)
  
  invisible(TRUE)
}

diagnosticar_clasificacion_religion <- function(df,
                                                n_muestra = 30,
                                                confianza_minima = NULL,
                                                abrir_ventanas = TRUE,
                                                metodo_apertura = c("browser", "auto", "viewer")) {
  
  metodo_apertura <- match.arg(metodo_apertura)
  
  if (!all(c("religion_inferida", "fuente_clasificacion",
             "religion_inferida_confianza") %in% names(df))) {
    stop("El dataframe no tiene las columnas de clasificación esperadas.")
  }
  
  distribucion_denominacion <- df %>%
    dplyr::count(religion_inferida, sort = TRUE) %>%
    dplyr::mutate(pct = round(n / sum(n) * 100, 1))
  
  distribucion_confianza <- df %>%
    dplyr::count(religion_inferida_confianza, sort = TRUE) %>%
    dplyr::mutate(pct = round(n / sum(n) * 100, 1))
  
  distribucion_fuente <- df %>%
    dplyr::count(fuente_clasificacion, sort = TRUE) %>%
    dplyr::mutate(pct = round(n / sum(n) * 100, 1))
  
  subconjunto <- df
  
  if (!is.null(confianza_minima)) {
    niveles_validos <- c("alta", "media_alta", "media", "baja", "muy_baja")
    
    if (!confianza_minima %in% niveles_validos) {
      stop("confianza_minima debe ser una de: ",
           paste(niveles_validos, collapse = ", "))
    }
    
    idx_min <- match(confianza_minima, niveles_validos)
    niveles_filtro <- niveles_validos[seq_len(idx_min)]
    
    subconjunto <- dplyr::filter(df,
                                 religion_inferida_confianza %in% niveles_filtro)
      
  }
  
  muestra_revision <- subconjunto %>%
    dplyr::select(nombre,
                  razon_social,
                  religion_inferida,
                  fuente_clasificacion,
                  religion_inferida_confianza) %>%
    dplyr::slice_sample(n = min(n_muestra, nrow(subconjunto)))
      
  
  salida <- list(distribucion_denominacion = distribucion_denominacion,
                 distribucion_confianza = distribucion_confianza,
                 distribucion_fuente = distribucion_fuente,
                 muestra_revision = muestra_revision)
    
  if (abrir_ventanas && interactive()) {
    abrir_tabla_diagnostico(
      distribucion_denominacion,
      titulo = "Distribución por denominación inferida",
      metodo = metodo_apertura
    )
    
    abrir_tabla_diagnostico(
      distribucion_confianza,
      titulo = "Distribución por nivel de confianza",
      metodo = metodo_apertura
    )
    
    abrir_tabla_diagnostico(
      distribucion_fuente,
      titulo = "Distribución por fuente de clasificación",
      metodo = metodo_apertura
    )
    
    abrir_tabla_diagnostico(
      muestra_revision,
      titulo = "Muestra para revisión manual",
      metodo = metodo_apertura
    )
  }
  
  invisible(salida)
}

resumir_calidad_base <- function(df) {
  
  if (is.null(df) || nrow(df) == 0) {
    return(NULL)
  }
  
  columnas_requeridas <- c("religion_inferida",
                           "religion_inferida_confianza",
                           "id_colonia")
    
  faltantes <- setdiff(columnas_requeridas, names(df))
  if (length(faltantes) > 0) {
    stop("Faltan columnas requeridas en df: ", paste(faltantes, collapse = ", "))
  }
  
  colonia_ref <- dplyr::case_when("colonia_base" %in% names(df) ~ df$colonia_base,
                                  "colonia" %in% names(df) ~ df$colonia,
                                  TRUE ~ rep(NA_character_, nrow(df)))
    
  valores_colonia_invalidos <- c("", "SIN DATO", "SIN DATOS", "SIN INFORMACION", "SIN INFORMACIÓN",
                                 "NO ESPECIFICADO", "NO ESPECIFICADA", "NO IDENTIFICADO",
                                 "NO IDENTIFICADA", "SE DESCONOCE", "DESCONOCIDO",
                                 "DESCONOCIDA", "N/A", "NA", "NULL")
    
  base_eval <- df %>%
    dplyr::mutate(colonia_ref = colonia_ref,
                  colonia_ref_std = normalizar_texto(colonia_ref),
                  religion_inferida_valida = !is.na(religion_inferida) &
                    religion_inferida != "No identificable",
                  religion_confianza_baja = religion_inferida_confianza %in% c("baja", "muy_baja"),
                  colonia_bien_identificada = !is.na(id_colonia) &
                    id_colonia != "" &
                    !is.na(colonia_ref) &
                    colonia_ref_std != "" &
                    !colonia_ref_std %in% valores_colonia_invalidos)
      
  resumen_global <- base_eval %>%
    dplyr::summarise(total_registros = dplyr::n(),
                     religion_inferida_n = sum(religion_inferida_valida, na.rm = TRUE),
                     religion_inferida_pct = round(100 * religion_inferida_n / total_registros, 1),
                     religion_baja_n = sum(religion_confianza_baja, na.rm = TRUE),
                     religion_baja_pct = round(100 * religion_baja_n / total_registros, 1),
                     colonia_bien_identificada_n = sum(colonia_bien_identificada, na.rm = TRUE),
                     colonia_bien_identificada_pct = round(100 * colonia_bien_identificada_n / total_registros, 1))
      
  resumen_por_entidad <- base_eval %>%
    dplyr::group_by(entidad_codigo, entidad_nombre) %>%
    dplyr::summarise(total_registros = dplyr::n(),
                     religion_inferida_n = sum(religion_inferida_valida, na.rm = TRUE),
                     religion_inferida_pct = round(100 * religion_inferida_n / total_registros, 1),
                     religion_baja_n = sum(religion_confianza_baja, na.rm = TRUE),
                     religion_baja_pct = round(100 * religion_baja_n / total_registros, 1),
                     colonia_bien_identificada_n = sum(colonia_bien_identificada, na.rm = TRUE),
                     colonia_bien_identificada_pct = round(100 * colonia_bien_identificada_n / total_registros, 1),
                     .groups = "drop")
      
  list(resumen_global = resumen_global,
       resumen_por_entidad = resumen_por_entidad)
    
}

# Exporta un CSV por entidad.
exportar_csv_entidad <- function(df,
                                 estado_codigo,
                                 dir_salida,
                                 prefijo = "denue_religion",
                                 catalogo = catalogo_entidades) {
  
  fs::dir_create(dir_salida)
  
  entidad_nombre <- catalogo$entidad[match(estado_codigo, catalogo$cve_ent)]
  
  archivo <- fs::path(dir_salida,
                      paste0(prefijo, "_",
                             estado_codigo, "_",
                             slug_texto(entidad_nombre),
                             ".csv"))
  
  readr::write_csv(df, archivo, na = "")
  invisible(archivo)
}

#### 8. FUNCIÓN PRINCIPAL DE DESCARGA ----
# Orquesta el flujo completo de descarga y exportación.
descargar_denue_parametrizado <- function(entidades,
                                          token,
                                          scian = SCIAN_RELIGION,
                                          pausa = PAUSA_ENTRE_LLAMADAS,
                                          verbose = VERBOSE_DESCARGA,
                                          exportar_csv = TRUE,
                                          dir_salida_csv = "salidas_denue",
                                          archivo_unico = TRUE,
                                          prefijo = "denue_religion",
                                          preparar_colonia = GENERAR_IDS_COLONIA) {
  
  codigos_entidad <- resolver_entidades(entidades)
  
  if (length(codigos_entidad) == 0) {
    stop("No se resolvió ninguna entidad válida.")
  }
  
  if (exportar_csv) {
    fs::dir_create(dir_salida_csv)
  }
  
  resultados <- vector("list", length(codigos_entidad))
  rutas_csv <- character(0)
  
  for (i in seq_along(codigos_entidad)) {
    estado_codigo <- codigos_entidad[i]
    entidad_nombre <- catalogo_entidades$entidad[
      match(estado_codigo, catalogo_entidades$cve_ent)
    ]
    
    if (verbose) {
      message(glue::glue("Procesando entidad {estado_codigo} - {entidad_nombre} ({i}/{length(codigos_entidad)})"))
      }
    
    df_estado <- descargar_denue_entidad(estado_codigo = estado_codigo,
                                         token = token,
                                         scian = scian,
                                         pausa = pausa,
                                         verbose = verbose)
      
    
    if (!is.null(df_estado) && nrow(df_estado) > 0) {
      df_estado <- df_estado %>%
        dplyr::mutate(entidad_codigo = estado_codigo,
                      entidad_nombre = entidad_nombre)
        
      df_estado <- derivar_geografia_denue(df_estado)
      
      if (preparar_colonia) {
        df_estado <- preparar_denue_colonia(df_estado)
      }
      
      df_estado <- clasificar_religion_tentativa(df_estado)
      resultados[[i]] <- df_estado
      
      if (exportar_csv && !archivo_unico) {
        ruta <- exportar_csv_entidad(
          df = df_estado,
          estado_codigo = estado_codigo,
          dir_salida = dir_salida_csv,
          prefijo = prefijo)
        rutas_csv <- c(rutas_csv, ruta)
      }
      
    } else {
      resultados[[i]] <- NULL
    }
  }
  
  salida <- dplyr::bind_rows(resultados)
  
  if (nrow(salida) == 0) {
    warning("La descarga terminó sin registros.")
    return(NULL)
  }
  
  if (exportar_csv && archivo_unico) {
    nombre_archivo <- construir_nombre_consolidado(codigos_entidad = codigos_entidad,
                                                   catalogo = catalogo_entidades,
                                                   prefijo = prefijo)
      
    
    archivo_unico_path <- fs::path(dir_salida_csv, nombre_archivo)
    readr::write_csv(salida, archivo_unico_path, na = "")
    rutas_csv <- c(rutas_csv, archivo_unico_path)
  }
  
  attr(salida, "archivos_csv") <- rutas_csv
  salida
}

#### 9. CAPA INTERACTIVA DEL CONFIGURACIÓN POR LA USUARIA ----
# Solicita entidades de forma amigable.
solicitar_entidades_interactivo <- function() {
  repeat {
    cat("\n¿Qué entidades quieres descargar?\n")
    cat("Opciones válidas:\n")
    cat("- TODAS\n")
    cat("- Una entidad: Guerrero\n")
    cat("- Varias entidades separadas por coma: Guerrero, Chiapas\n")
    cat("- También puedes usar claves: 12, 07\n\n")
    
    entrada <- readline("Entidades: ")
    entidades <- parsear_entrada_vector(entrada)
    
    if (length(entidades) == 0) {
      cat("No escribiste ninguna entidad.\n")
      next
    }
    
    codigos <- resolver_entidades(entidades)
    
    if (length(codigos) == 0) {
      cat("\nNo se reconoció ninguna entidad de la entrada capturada.\n")
      mostrar_catalogo_entidades()
      next
    }
    
    nombres <- catalogo_entidades$entidad[match(codigos, catalogo_entidades$cve_ent)]
      
    cat("\nSe reconocieron estas entidades:\n")
    cat(paste0("- ", nombres), sep = "\n")
    cat("\n")
    
    confirmar <- solicitar_si_no("¿Estas entidades son correctas?", default = TRUE)
    
    if (confirmar) {
      return(codigos)
    }
  }
}

# Solicita todos los parámetros relevantes para la ejecución.
solicitar_parametros_interactivos <- function() {
  token <- asegurar_token_inegi()
  
  repeat {
    codigos_entidad <- solicitar_entidades_interactivo()
    
    exportar_csv <- solicitar_si_no("¿Quieres exportar los resultados a CSV?",
                                    default = TRUE)
      
    if (exportar_csv) {
      dir_salida_csv <- solicitar_texto("Directorio de salida para CSV (escribe la ruta sin comillas)",
                                        default = "salidas_denue",
                                        obligatorio = TRUE)
        
      dir_salida_csv <- limpiar_directorio(dir_salida_csv)
      
      archivo_unico <- solicitar_si_no("¿Quieres un solo CSV consolidado?",
                                        default = TRUE)
       
      prefijo <- solicitar_texto("Prefijo para el nombre del archivo",
                                 default = "denue_religion",
                                 obligatorio = TRUE)
        
    } else {
      dir_salida_csv <- "salidas_denue"
      archivo_unico <- TRUE
      prefijo <- "denue_religion"
    }
    
    guardar_rdata <- solicitar_si_no("¿Quieres guardar también el objeto final en RData?",
                                     default = TRUE)
      
    if (guardar_rdata) {
      dir_salida_rdata <- solicitar_texto("Directorio de salida para RData (escribe la ruta sin comillas)",
                                          default = if (exportar_csv) dir_salida_csv else "salidas_denue",
                                          obligatorio = TRUE)
      dir_salida_rdata <- limpiar_directorio(dir_salida_rdata)
        
    } else {
      dir_salida_rdata <- NULL
    }
    
    preparar_colonia <- solicitar_si_no("¿Generar identificadores analíticos para colonia?",
                                        default = TRUE)
      
    nombres_entidad <- catalogo_entidades$entidad[match(codigos_entidad, catalogo_entidades$cve_ent)]
      
    cat("\n============================================================\n")
    cat("Resumen de parámetros seleccionados\n")
    cat("============================================================\n")
    cat("Entidades: ", paste(nombres_entidad, collapse = ", "), "\n", sep = "")
    cat("Exportar CSV: ", ifelse(exportar_csv, "Sí", "No"), "\n", sep = "")
    cat("Guardar RData: ", ifelse(guardar_rdata, "Sí", "No"), "\n", sep = "")
    cat("Generar ids de colonia: ", ifelse(preparar_colonia, "Sí", "No"), "\n", sep = "")
    
    if (exportar_csv) {
      cat("Directorio CSV: ", dir_salida_csv, "\n", sep = "")
      cat("Tipo de exportación CSV: ",
          ifelse(archivo_unico, "Un solo CSV consolidado", "Un CSV por entidad"),
          "\n",
          sep = "")
        
      cat("Prefijo de archivos: ", prefijo, "\n", sep = "")
    }
    
    if (guardar_rdata) {
      cat("Directorio RData: ", dir_salida_rdata, "\n", sep = "")
    }
    
    cat("============================================================\n\n")
    
    confirmar <- solicitar_si_no("¿Deseas continuar con esta configuración?",
                                 default = TRUE)
      
    if (confirmar) {
      return(list(token = token,
                  entidades = codigos_entidad,
                  exportar_csv = exportar_csv,
                  dir_salida_csv = dir_salida_csv,
                  archivo_unico = archivo_unico,
                  prefijo = prefijo,
                  guardar_rdata = guardar_rdata,
                  dir_salida_rdata = dir_salida_rdata,
                  preparar_colonia = preparar_colonia))
      }
    
    reiniciar <- solicitar_si_no("¿Quieres volver a capturar los parámetros?",
                                 default = TRUE)

    if (!reiniciar) {
      stop("Proceso cancelado por la usuaria.")
    }
  }
}

# Ejecuta el flujo completo de manera interactiva.
ejecutar_denue_interactivo <- function() {
  cat("\n============================================================\n")
  cat("DESCARGA DE DENUE - ASOCIACIONES Y ORGANIZACIONES RELIGIOSAS\n")
  cat("============================================================\n")
  
  parametros <- solicitar_parametros_interactivos()
  
  cat("\nIniciando descarga...\n\n")
  
  denue_resultado <- descargar_denue_parametrizado(entidades = parametros$entidades,
                                                   token = parametros$token,
                                                   exportar_csv = parametros$exportar_csv,
                                                   dir_salida_csv = parametros$dir_salida_csv,
                                                   archivo_unico = parametros$archivo_unico,
                                                   prefijo = parametros$prefijo,
                                                   preparar_colonia = parametros$preparar_colonia)
    
  diagnostico_religion <- NULL
  resumen_calidad <- NULL
  
  if (!is.null(denue_resultado) && nrow(denue_resultado) > 0) {
    diagnostico_religion <- diagnosticar_clasificacion_religion(denue_resultado,
                                                                n_muestra = 30,
                                                                confianza_minima = NULL,
                                                                abrir_ventanas = TRUE,
                                                                metodo_apertura = "browser")
      
      
    resumen_calidad <- resumir_calidad_base(denue_resultado)
    
    attr(denue_resultado, "diagnostico_religion") <- diagnostico_religion
    attr(denue_resultado, "resumen_calidad") <- resumen_calidad
  }
  
  # Guardar RData del objeto final ya enriquecido
  if (!is.null(denue_resultado) && parametros$guardar_rdata) {
    fs::dir_create(parametros$dir_salida_rdata)
    
    nombre_base <- construir_nombre_base(codigos_entidad = parametros$entidades,
                                         catalogo = catalogo_entidades,
                                         prefijo = parametros$prefijo)
      
    ruta_rdata <- fs::path(parametros$dir_salida_rdata,
                           paste0(nombre_base, ".RData"))
      
    save(denue_resultado, file = ruta_rdata)
    attr(denue_resultado, "archivo_rdata") <- ruta_rdata
  }
  
  cat("\n============================================================\n")
  cat("Proceso finalizado correctamente.\n")
  cat("El objeto creado es un tibble llamado 'denue_resultado'.\n")
  
  if (!is.null(resumen_calidad)) {
    rg <- resumen_calidad$resumen_global
    
    cat("Religión inferida: ",
        rg$religion_inferida_n, " de ", rg$total_registros,
        " establecimientos (", rg$religion_inferida_pct, "%).\n",
        sep = "")
      
    cat("Clasificación religiosa con confianza baja o muy baja: ",
        rg$religion_baja_n, " casos (", rg$religion_baja_pct, "%).\n",
        sep = "")
      
    cat("Colonias bien identificadas: ",
        rg$colonia_bien_identificada_n, " de ", rg$total_registros,
        " establecimientos (", rg$colonia_bien_identificada_pct, "%).\n",
        sep = "")
      
    if (nrow(resumen_calidad$resumen_por_entidad) > 1) {
      cat("\nResumen por entidad:\n")
      
      for (i in seq_len(nrow(resumen_calidad$resumen_por_entidad))) {
        fila <- resumen_calidad$resumen_por_entidad[i, ]
        
        cat("- ", fila$entidad_nombre, ": ",
            "religión inferida ", fila$religion_inferida_pct, "%; ",
            "confianza baja/muy baja ", fila$religion_baja_pct, "%; ",
            "colonia bien identificada ", fila$colonia_bien_identificada_pct, "%.\n",
            sep = "")
        }
    }
  }
  
  cat("============================================================\n\n")
  
  denue_resultado
}

#### 10. EJECUCIÓN FINAL ----

denue_resultado <- ejecutar_denue_interactivo()
