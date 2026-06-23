library(igraph)
### Función que recibe un objeto membership de igraph y fusiona todas las
# comunidades con menos de `min_size` vértices en una sola comunidad,
# asignándoles el id de la primera comunidad pequeña encontrada.
fusionar_comunidades_pequeñas <- function(membresia, min_size) {
  
  # Tabla de frecuencias: cuántos vértices tiene cada comunidad
  tamaños <- table(membresia)
  
  # IDs de comunidades pequeñas (menos de min_size vértices)
  ids_pequeñas <- as.integer(names(tamaños[tamaños < min_size]))
  
  # Si no hay comunidades pequeñas, regresar el membership sin cambios
  if (length(ids_pequeñas) == 0) {
    return(membresia)
  }
  
  # ID común: el primero de los ids pequeños encontrados
  id_comun <- 100
  
  # Reasignar: todos los vértices en comunidades pequeñas reciben id_comun
  nueva_membresia <- membresia
  nueva_membresia[membresia %in% ids_pequeñas] <- id_comun
  
  return(nueva_membresia)
}
###Funcion que recibe un objeto membership, crea una carpeta y genera un archivo
#.tree con el formato necesario para el generador aluvial de infomap.
#.tree conserva el nombre de los vértices
formato_treeinfomap <- function(membresia, archivo1, carpeta = "archivos_tree") {
  ruta_completa <- file.path(carpeta, archivo1)
  n          <- length(membresia)
  flujo      <- 1/n
  #Construir dataframe para poder ordenar para formato tree
  red <- data.frame(
    ids_com    = as.integer(membresia),
    nombres_v  = names(membresia),
    vertices_ids = seq_along(membresia),
    stringsAsFactors = FALSE
  )
  #ordenamos por comunidad
  red <- red[order(red$ids_com), ]
  #contador para id dentro de comunidad (formato .tree) 
  red$pos <- integer(n)
  contador <- 1
  for (i in seq_len(n)) {
    if (i > 1 && red$ids_com[i] != red$ids_com[i - 1]) {
      contador <- 1
    }
    red$pos[i] <- contador
    contador <- contador + 1
  }
  lineas <- paste0(
    red$ids_com, ":",
    red$pos, " ",
    flujo, " ",
    '"', red$nombres_v, '" ',
    red$vertices_ids
  )
  con <- file(ruta_completa, open = "wt")
  writeLines(paste("#Formato tree de infomap, Vertices", n), con)
  writeLines(lineas, con)
  close(con)
}

###Funcion que llama de forma iterativa a formato_treeinfomap, una iteracion
#por cada ventana de tiempo, además, nombra al archivo por la fecha de la
#ventana. Recibe la lista con los strings de las fechas, el numero de ventanas
#en formato membership debe coincidir en longitud con la lista de fechas
generar_carpeta_archivos_tree <- function(lista_membresias, 
                              nombres_archivos,
                              carpeta = "archivos_tree") {
  if (length(lista_membresias) != length(nombres_archivos)) {
    stop("'lista_comunidades' y 'nombres_archivos' deben tener la misma longitud.")
  }
  archivos_generados <- character(length(lista_membresias))
  for (i in seq_along(lista_membresias)) {
    nombre_archivo <- paste0(nombres_archivos[i], ".tree")
    formato_treeinfomap(
      membresia = lista_membresias[[i]],
      archivo1  = nombre_archivo,
      carpeta   = carpeta
    )
    archivos_generados[i] <- file.path(carpeta, nombre_archivo)
  }
}

###Uso de funciones
#bajando en una lista las membresias
miLista  <- readRDS("C:/Users/IIEc/Documents/Copia de vector_membresia_por_ventana_fil_080.rds")
listamembresias <- list()
for(i in 1:215){
  listamembresias[[i]] <- fusionar_comunidades_pequeñas(miLista[[i]], 4)
}

#bajando fechas
df <- read.csv("C:/Users/IIEc/Documents/fechas_fil_080.csv", stringsAsFactors = FALSE)
fechas <- as.list(df[, 2])  # columna B = índice 2
generar_carpeta_archivos_tree(listamembresias, fechas , carpeta = "215")




