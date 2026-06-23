###
###Funcion que recibe de una red de igraph sus comunidades (clase memberships) y
#devuleve un archivo final .clu que guarda en un carpeta el
#que recibe infomap en la app de generador aluvial. Los flujos
#del diagrama aluvial son del mismo 
#tamaño para cada vertice, es decir, representan el tamaño del conjunto
#de vértices que se movio a la misma comunidad
formato_cluinfomap <- function(membresia, archivo1, carpeta = "archivos_tree") {
  if (!dir.exists(carpeta)) {
    dir.create(carpeta, recursive = TRUE)
    message("Carpeta creada: ", carpeta)
  }
  ruta_completa <- file.path(carpeta, archivo1)
  
  n          <- length(membresia)
  flujo      <- 1/n
  nombres_vertices  <- names(membresia)
  id_com    <- as.integer(membresia)
  vertice_ids <- seq_along(membresia)
  #ordenamos para el formato tree
  orden <- order(id_com, vertice_ids)
  ids_com_ord   <- id_com[orden]
  nombres_ord   <- nombres_vertices[orden]
  vertex_ids_ord <- vertice_ids[orden]
  # Contador de posición dentro de cada comunidad tras el ordenamiento
  posicion_en_comunidad <- ave(ids_com_ord, ids_com_ord, FUN = seq_along)
  
  lineas <- paste0(
    ids_com_ord, ":",
    posicion_en_comunidad, " ",
    flujo, " ",
    '"', nombres_ord, '" ',
    vertex_ids_ord
  )
  
  con <- file(ruta_completa, open = "wt")
  writeLines(paste("#Vertices", n), con)
  writeLines(lineas, con)
  close(con)
  
  message("Archivo guardado: ", ruta_completa)
}

generar_clu_lista_membresias <- function(lista_comunidades, 
                                         carpeta  = "archivos_tree",
                                         lista_nombres) {
  #Usar nombres de la lista si existen, si no generar nombres automáticos
  nombres <- names(lista_comunidades)
  if (is.null(nombres)) {
    nombres <- paste0(lista_nombres)
  }
  archivos_generados <- character(length(lista_comunidades))
  for (i in seq_along(lista_comunidades)) {
    nombre_archivo <- paste0(nombres[i], ".tree")
    formato_cluinfomap_membresias(
      membresia = lista_comunidades[[i]],
      archivo1  = nombre_archivo,
      carpeta   = carpeta
    )
    
    archivos_generados[i] <- file.path(carpeta, nombre_archivo)
  }
}

###
miLista  <- readRDS("C:/Users/IIEc/Documents/Copia de vector_membresia_por_ventana_fil_080.rds")
listamembresias <- list()
for(i in 1:20){
  listamembresias[[i]] <- miLista[[i]]
}

generar_clu_lista_membresias(listamembresias, prefijo = "Tiempo", carpeta = "ventanas1_20")
