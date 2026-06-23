library(igraph)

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

###Funcion que separa en listas cada comunidad de cada ventana
obtenComunidadesPorVentana <- function(obj){
  #Lista que de listas, cada sublista es una comunidad
  comunidadesVentana <- list()
  #obteniendo el numero total de comunidades por ventana
  x <-  length(unique(obj))
  ##Guardando cada comunidad en una lista en la lista grande
  for(j in 1:x){
    comunidad <- list()
    t <- 1
    for(i in 1:296){
      if(obj[i] == j){
        comunidad[[t]] = names(obj[i])
        t <- t+1
      }
    }
    comunidadesVentana[[j]] = comunidad
  }
  return(comunidadesVentana)
}

###funcion que devuelve el indice de Jaccard entre cada pareja de comunidades 
#de dos ventanas distintas
#Devuelve una lista de vectores de dimension 3, la primer entrada es el numero
#de comunidad al tiempo t, la segunda la comunidad en t+1, y la tercer entrada
#el numero de jaccard
jaccardentreVentanas <- function(ventanat, ventanatmas1){
  indicesJ <- list()
  y <- 1
  for(i in 1:length(ventanat)){
    for(j in 1:length((ventanatmas1))){
      x <- length(intersect(ventanat[[i]], ventanatmas1[[j]])) / length(union(ventanat[[i]], ventanatmas1[[j]]))
      v <- c(i, j, x)
      indicesJ[[y]] <- v
      y <- y+1
    }
  }
  return (indicesJ)
}

###Funcion auxiliar de la funcion rastrearComunidad
#Funcion que se encarga de verificar que una comunidad tiene como primera
#aparicion en la ventana dada (nacio en la ventana dada)
nacioComunidad <- function(redes_lista, ventana, id_comunidad, umbral) {
  #si es la ventana 1, concluye que si o si ahi nacio la comunidad
  if (ventana == 1) {
    return(TRUE)
  }
  red_anterior <- redes_lista[[ventana - 1]]
  red_actual   <- redes_lista[[ventana]]
  # Calcular Jaccards entre la ventana anterior y la actual
  jaccard_pares <- jaccardentreVentanas(red_anterior, red_actual)
  #buscamos si algúna comunidad en t+1 tiene un Jaccard >= umbral
  for (par in jaccard_pares) {
    com_destino  <- par[2]   
    valor_jaccard <- par[3]
    if (com_destino == id_comunidad && valor_jaccard >= umbral) {
      return(FALSE)   
    }
  }
  return(TRUE)
}

###funcion que hace el rastreo de comunidades. Rastrea el ciclo de vida de una 
#comunidad desde su nacimiento hasta su muerte,
# detectando continuidad, crecimiento, contracción, unión o división en cada
# ventana de tiempo. Escribe un reporte en un archivo .txt con formato listo
#para un reporte en Latex
#recibe lo sig.:
#"redes_lista", es una lista de listas de listas
#"umbral", es un valor numérico entre [0,1] (umbral de jaccard)
#"id_comunidad", es un índice entero de la comunidad a seguir en su ventana de inicio
#"ventana_inicio", es el numero de la ventana donde se encuentra la comunidad
#"nombres_ventanas", lista de nombres de cada ventana
#"archivo_salida",mpmbre de  ruta del archivo .txt donde se escribirá el reporte
rastrearComunidad <- function(redes_lista,
                              umbral,
                              id_comunidad,
                              ventana_inicio,
                              nombres_ventanas,
                              archivo_salida = "reporte_comunidad.txt",
                              carpeta = "archivos_tree") {
  n_ventanas <- length(redes_lista)
  
  if (ventana_inicio < 1 || ventana_inicio > n_ventanas) {
    stop("ventana_inicio fuera de rango.")
  }
  if (id_comunidad < 1 ||
      id_comunidad > length(redes_lista[[ventana_inicio]])) {
    stop("id_comunidad fuera de rango para la ventana indicada.")
  }
  nacio <- nacioComunidad(redes_lista, ventana_inicio, id_comunidad, umbral)
  
  if (!nacio) {
    message(
      "La comunidad ", id_comunidad,
      " en la ventana '", nombres_ventanas[ventana_inicio],
      "' NO nació en esa ventana. ",
      "Se hace el seguimiento donde nace la comunidad."
    )
    return(invisible(NULL))
  }
  
  ruta_completa <- file.path(carpeta, archivo_salida)
  con <- file(ruta_completa, open = "w")
  on.exit(close(con)) 
  
  # Función auxiliar para escapar caracteres especiales de LaTeX
  sanear_latex <- function(x) {
    x <- gsub("\\", "\\textbackslash ", x, fixed = TRUE)
    x <- gsub("_", "\\_", x, fixed = TRUE)
    x <- gsub("#", "\\#", x, fixed = TRUE)
    x <- gsub("$", "\\$", x, fixed = TRUE)
    x <- gsub("%", "\\%", x, fixed = TRUE)
    x <- gsub("&", "\\&", x, fixed = TRUE)
    x <- gsub("{", "\\{", x, fixed = TRUE)
    x <- gsub("}", "\\}", x, fixed = TRUE)
    x <- gsub("~", "\\textasciitilde ", x, fixed = TRUE)
    x <- gsub("^", "\\textasciicircum ", x, fixed = TRUE)
    x
  }
  comunidad_seguida <- redes_lista[[ventana_inicio]][[id_comunidad]]
  #escribiendo la comunidad con losvértices que la conforman
  nombres_vertices <- unlist(comunidad_seguida) 
  items_latex <- paste0(
    "  \\item ", sapply(nombres_vertices, sanear_latex),
    collapse = "\n"
  )
  writeLines(
    paste0(
      "\\section*{La comunidad a seguir se conforma por los siguientes vértices:}\n",
      "\\begin{itemize}\n",
      items_latex, "\n",
      "\\end{itemize}\n",
      "Tiene como id: \\texttt{", id_comunidad, "}",
      " en la ventana ", ventana_inicio,
      " (", sanear_latex(nombres_ventanas[ventana_inicio]), ").\\\\\n",
      "Umbral de Jaccard: $", umbral, "$.\n"
    ),
    con
  )
  
  com_actual  <- id_comunidad     
  vent_actual <- ventana_inicio
  contador_aux <- 0 
  murio <- FALSE
  
  repeat {
    if (vent_actual >= n_ventanas) {
      writeLines(
        paste0(
          "\n\\textbf{Fin del seguimiento:} la comunidad \\texttt{", com_actual,
          "} continúa en la última ventana (", vent_actual, ") '",
          sanear_latex(nombres_ventanas[vent_actual]),
          "' sin evento de muerte."
        ),
        con
      )
      break
    }
    
    red_actual    <- redes_lista[[vent_actual]]
    red_siguiente <- redes_lista[[vent_actual + 1]]
    tam_A <- length(red_actual[[com_actual]]) 
    nombre_t   <- sanear_latex(nombres_ventanas[vent_actual])
    nombre_t1  <- sanear_latex(nombres_ventanas[vent_actual + 1])
    
    # Calcular Jaccards entre ventana actual y siguiente
    jaccard_pares <- jaccardentreVentanas(red_actual, red_siguiente)
    # Filtrar solo los pares que tienen como origen la comunidad actual
    pares_de_A <- Filter(function(p) p[1] == com_actual, jaccard_pares)
    # Buscamos el par con el Jaccard máximo
    valores_j   <- sapply(pares_de_A, function(p) p[3])
    idx_max     <- which.max(valores_j)
    par_max     <- pares_de_A[[idx_max]]
    com_B       <- par_max[2]              
    jaccard_max <- par_max[3]            
    tam_B       <- length(red_siguiente[[com_B]])   
    
    # Determinar el tipo de evento
    if (jaccard_max >= umbral) {   # Jaccard mayor o igual al umbral
      contador_aux <- contador_aux + 1
      if (tam_B > tam_A) {
        evento <- "creció"
      } else if (tam_A > tam_B) {
        evento <- "se contrajo"
      } else {
        evento <- "continuó"
      }
      linea <- paste0(
        "La comunidad \\texttt{", com_actual, "} en ", nombre_t,
        " ", evento, " en la siguiente ventana ", nombre_t1, " ",
        "(índice de Jaccard $=", round(jaccard_max, 4),
        "$, con $|A| = ", tam_A, "$, $|B| = ", tam_B, "$).\n"
      )
      writeLines(linea, con)
      # Actualizamos a la siguiente ventana
      com_actual  <- com_B
      vent_actual <- vent_actual + 1
    } else {   # Jaccard menor que el umbral → muerte
      if (tam_B > tam_A) {
        evento <- "se unió"
        coms_destino <- c()
        for (par in pares_de_A) {
          if (as.numeric(par[3]) > 0 & as.numeric(par[2] != com_B)) {
            coms_destino <- c(coms_destino, as.integer(par[2]))
          }
        }
        coms_destino <- unique(coms_destino)
        linea <- paste0(
          "\\textbf{Muerte por unión:} la comunidad con ID:  \\texttt{", com_actual,
          "} en la ventana ", nombre_t, " se unió a la comunidad \\texttt{", com_B,
          "} en la ventana ", nombre_t1, " (Jaccard $=", round(jaccard_max, 4),
          "$, $|A| = ", tam_A, "$, $|B| = ", tam_B, "$).\n ",
          ifelse(length(coms_destino) > 0,
                 paste0("El resto de vértices se incorporó a las comunidades con id´s: ",
                        paste0("\\texttt{", coms_destino, "}", collapse = ", "),
                        "."),
                 "No hubo otros destinos con Jaccard positivo.")
        )
      } else {
        evento <- "se dividió"
        fragmentos <- c()
        for (par in pares_de_A) {
          if (as.numeric(par[3]) > 0 & as.numeric(par[2] != com_B)) {
            fragmentos <- c(fragmentos, as.integer(par[2]))
          }
        }
        fragmentos <- unique(fragmentos)
        linea <- paste0(
          "\\textbf{Muerte por división:} la comunidad \\texttt{", com_actual,
          "} en ", nombre_t, " se fragmentó. El mayor fragmento se encuentra en la comunidad ",
          "\\texttt{", com_B, "} en la ventana ", nombre_t1,
          " (Jaccard $=", round(jaccard_max, 4),
          "$, $|A| = ", tam_A, "$, $|B| = ", tam_B, "$).\n ",
          ifelse(length(fragmentos) > 0,
                 paste0("El resto de vértices fue a las comunidades ",
                        paste0("\\texttt{", fragmentos, "}", collapse = ", "),
                        "."),
                 "No hubo otros fragmentos con Jaccard positivo.")
        )
      }
      
      writeLines(linea, con)
      contador_aux <- contador_aux + 1
      murio <- TRUE
      break
    }
  } 
  if (vent_actual != ventana_inicio){ #comparamos primera comunidad con la ultima
    
    red_primera <- redes_lista[[ventana_inicio]]
    red_ultima  <- redes_lista[[vent_actual]]
    jaccards_primera_vs_ultima <- jaccardentreVentanas(red_primera, red_ultima)
    #filtramos jaccards
    pares_original <- Filter(
      function(p) as.integer(p[1]) == id_comunidad,
      jaccards_primera_vs_ultima
    )
    
    if (length(pares_original) > 0) {
      vals_j_orig   <- sapply(pares_original, function(p) as.numeric(p[3]))
      idx_max_orig  <- which.max(vals_j_orig)
      par_max_orig  <- pares_original[[idx_max_orig]]
      com_max_orig  <- as.integer(par_max_orig[2])
      j_max_orig    <- as.numeric(par_max_orig[3])
      
      # Jaccard directo entre la comunidad original y la última rastreada
      pares_vs_seguida <- Filter(
        function(p) as.integer(p[1]) == id_comunidad &&
          as.integer(p[2]) == com_actual,
        jaccards_primera_vs_ultima
      )
      j_vs_seguida <- if (length(pares_vs_seguida) > 0)
        as.numeric(pares_vs_seguida[[1]][3])
      else 0
      
      tam_primera <- length(red_primera[[id_comunidad]])
      tam_ultima  <- length(red_ultima[[com_actual]])
      
      writeLines(
        paste0(
          "\n\\section*{Comparativa primera y última aparición}\n",
          "La comunidad original (id \\texttt{", id_comunidad,
          "} en la ventana ", ventana_inicio,
          " --- ", sanear_latex(nombres_ventanas[ventana_inicio]),
          ", $|A_0| = ", tam_primera, "$ vértices) ",
          "fue seguida hasta la ventana ", vent_actual,
          " --- ", sanear_latex(nombres_ventanas[vent_actual]), ".\\\\\n",
          
          "El índice de Jaccard entre la comunidad original y ",
          "la comunidad seguida en su última ventana ",
          "(id \\texttt{", com_actual, "}, $|A_f| = ", tam_ultima,
          "$ vértices) es $J = ", round(j_vs_seguida, 4), "$.\\\\\n",
          
          "El índice de Jaccard más alto entre la comunidad original y ",
          "cualquier comunidad de la última ventana corresponde a la comunidad ",
          "\\texttt{", com_max_orig, "} con $J = ", round(j_max_orig, 4), "$",
          ifelse(com_max_orig == com_actual,
                 ", que coincide con la comunidad seguida.",
                 paste0(", que \\textbf{no coincide} con la comunidad seguida ",
                        "(id \\texttt{", com_actual,
                        "}), lo que sugiere una posible discontinuidad ",
                        "en el seguimiento (problema del barco de Teseo).")),
          "\n"
        ),
        con
      )
      
    } else {
      writeLines(
        paste0(
          "\n\\section*{Comparativa primera y última aparición}\n",
          "No se encontraron pares con Jaccard positivo entre la comunidad ",
          "original (id \\texttt{", id_comunidad, "} en la ventana ",
          ventana_inicio, ") y las comunidades de la ventana ",
          vent_actual, ". El seguimiento no tiene coherencia verificable ",
          "entre inicio y fin.\n"
        ),
        con
      )
    }
    
  }
  
  message("Seguimiento en el .txt escrito en: ", archivo_salida)
  return(if (murio) contador_aux + 1 else contador_aux)
}

###Función final que realiza todo el proceso que devuelve el texto listo para
#latex y los archivos necesarios para generar los mapas aluviales
reporteRastreo <- function(redes_lista,
                           umbral,
                           id_comunidad,
                           ventana_inicio,
                           nombres_ventanas,
                           archivo_salida = "reporte_comunidad.txt",
                           carpeta = "archivos_tree",
                           listaVentanas){
  if (!dir.exists(carpeta)) {
    dir.create(carpeta, recursive = TRUE)
    message("Carpeta creada: ", carpeta)
  }
  x <- rastrearComunidad(redes_lista, umbral, id_comunidad, ventana_inicio, nombres_ventanas, archivo_salida, carpeta)
  print(paste("La comunidad sobrevivió durante:", (x-1), "ventanas de tiempo."))
  y <- 1
  listamembresias <- list()
  for(i in ventana_inicio:(ventana_inicio + (x-1))){
    listamembresias[[y]] <- listaVentanas[[i]]
    y <- y + 1
  }
  z <- 1
  listafechas <- list()
  for(i in ventana_inicio:(ventana_inicio +  (x-1))){
    listafechas[[z]] <- nombres_ventanas[[i]]
    z <- z+1
  }
  generar_carpeta_archivos_tree(listamembresias, listafechas , carpeta)
} 

###USO DE LAS FUNCIONES
#for que baja todas las ventanas a una lista
setwd("C:/Users/IIEc/Documents/Codigos")
miLista  <- readRDS("Copia de vector_membresia_por_ventana_fil_080.rds")
ventanasrastreo <- list()
for(i in 1:length(miLista)){
  ventanat <- obtenComunidadesPorVentana(miLista[[i]])
  ventanasrastreo[[i]] = ventanat
}
#bajando fechas
df <- read.csv("fechas_fil_080.csv", stringsAsFactors = FALSE)
fechas <- as.list(df[, 2])

####Uso de la funcion: Solo necesita modificarse el umbral, id de lac comunidad
#a seguir, la ventana donde aparece por primera vez y nombre de la carpeta para
#identificar archivos de este seguimiento
reporteRastreo(ventanasrastreo, .8, 8, 211, fechas, archivo_salida = "reporte_comunidad.txt", carpeta = "comunidad8-211", miLista)



