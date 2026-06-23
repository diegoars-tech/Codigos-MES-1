library(igraph)
###Funcion que recibe de una red de igraph sus comunidades (clase comunnities) y
#devuleve un archivo final .clu que guarda en un carpeta, el
#cual recibe infomap en la app de generador aluvial. Los flujos
#del diagrama aluvial son del mismo 
#tamaño para cada vertice, es decir, representan el tamaño del conjunto
#de vértices que se movio a la misma comunidad
formato_cluinfomap <- function(comunidad, archivo1, carpeta = "archivos_clu") {
  # Crear carpeta
  if (!dir.exists(carpeta)) {
    dir.create(carpeta, recursive = TRUE)
    message("Carpeta creada: ", carpeta)
  }
  ruta_completa <- file.path(carpeta, archivo1)
  membresia <- membership(comunidad)
  n <- length(membresia)
  con <- file(ruta_completa, open = "wt")
  writeLines(paste("#Vertices", n), con)
  writeLines(paste(seq_along(membresia), as.integer(membresia), 1/n), con)
  close(con)
}
# Función que recibe una lista donde cada elemento de la lista son las 
#comunidades calculadas para una red en una ventana de tiempo, aplica
#de manera iterativa la funcion formato_cluinfomap
generar_clu_lista <- function(lista_comunidades, 
                              prefijo = "comunidad", 
                              carpeta  = "archivos_clu") {
 #Usar nombres de la lista si existen, si no generar nombres automáticos con el prefijo
  nombres <- names(lista_comunidades)
  if (is.null(nombres)) {
    nombres <- paste0(prefijo, "_", seq_along(lista_comunidades))
  }
  archivos_generados <- character(length(lista_comunidades))
  for (i in seq_along(lista_comunidades)) {
    nombre_archivo <- paste0(nombres[i], ".clu")
    formato_cluinfomap(
      comunidad = lista_comunidades[[i]],
      archivo1  = nombre_archivo,
      carpeta   = carpeta
    )
    
    archivos_generados[i] <- file.path(carpeta, nombre_archivo)
  }
}

###EJEMPLO APLICADO A LA RED DE PRUEBA
###Creamos una lista que guarde las comunidades para cada red a distinto tiempo
#fijando una semilla
set.seed(619)
listacomunidades <- list()
for(i in 1:15){
  comunidades <- cluster_louvain( mi_listaIM15[[i]], weights = E( mi_listaIM15[[i]])$InformaMutua_Norm)
  listacomunidades[[i]] <-  comunidades 
}###creamos la lista bajando los datos del archivo rds
generar_clu_lista(listacomunidades, prefijo = "Tiempo", carpeta = "mi_listaIM15_aluvial")

