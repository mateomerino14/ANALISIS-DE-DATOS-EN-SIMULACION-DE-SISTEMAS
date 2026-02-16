#PRUEBAS DE DEMOSTRACION DE UNIFORMIDAD Y DEPENDENCIA DE UN ESPACIO MUESTRAL
#NOMBRE: MATEO ALEJANDRO MERINO VIDAL
#FECHA: 26/10/2025

#PRUEBA DE PROMEDIOS/NORMAL (UNIFORMIDAD)

buscarEstadisticoTeorico <- function(nivelSignificanciaBuscado){
  complemento <- (1-(nivelSignificanciaBuscado/2))
  estaditicoTeoricoZo <- qnorm(complemento)
  return(estaditicoTeoricoZo)
}


pruebaPromedios <- function(muestra,nivelSignificancia){
  tamanioMuestral <- length(muestra)
  mediaMuestral <- sum(muestra)/tamanioMuestral
  estadisticoZo <- abs(((mediaMuestral-0.5)*sqrt(tamanioMuestral))/sqrt(1/12))
  estaditicoTeoricoZo <- buscarEstadisticoTeorico(nivelSignificancia/100)
  cat("estadisticoZo:",estadisticoZo,"\n")
  cat("estadisticoTeoricoZo:",estaditicoTeoricoZo,"\n")
  if(estadisticoZo<estaditicoTeoricoZo){
    cat("La muestra proviene de una poblacion uniforme con media igual a 1/2. Por tanto, posee \"uniformidad\"")
  }
  else{
    cat("La muestra proviene de una poblacion no uniforme")
  }
}


#PRUEBA DE FRECUENCIAS O CHI CUADRADO (UNIFORMIDAD)

pruebaFrecuencia<- function(muestra,nivelSignificancia,k){
  tamanioMuestra <- length(muestra)
  frecuenciaEsperada <- (tamanioMuestra/k)
  c<-seq(0,1,length.out=k+1)
  intervalos<-cut(muestra,breaks=c,include.lowest=TRUE,right=FALSE)
  frecuenciasObservadas<-table(intervalos)
  chiCalculado<-sum((frecuenciasObservadas-frecuenciaEsperada)^2/frecuenciaEsperada)
  columna<-(1-(nivelSignificancia/100))
  fila <- k-1
  chiTeorico <- qchisq(columna,df=fila)
  cat("chiCalculado:",chiCalculado,"\n")
  cat("chiTeorico:",chiTeorico,"\n")
  if(chiCalculado<chiTeorico){
    cat("La muestra proviene de una poblacion uniforme. Por tanto, posee \"uniformidad\"")
  }
  else{
    cat("La muestra proviene de una poblacion no uniforme")
  }
}

#PRUEBA DE LAS SERIES (INDEPENDENCIA)
  
pruebaSeries <- function(muestra,nivelSignificancia,k){
    muestraOrdenada <- muestra
    tamanioMuestra <- length(muestraOrdenada)
    pares<-list()
    for(i in 1:(tamanioMuestra-1)){
      pares[[i]]<- c(muestraOrdenada[i],muestraOrdenada[i+1])
    }
    frecuenciaEsperada<-((tamanioMuestra-1)/(k*k))
    factor<-((k*k)/(tamanioMuestra-1))
    cat("factor",factor,"\n")
    c<-seq(0,1,length.out=k+1)
    matriz<-matrix(0,nrow=k,ncol=k) 
    for(par in pares){
      cat("par",par,"\n")
      fila<-findInterval(par[1],c,rightmost.closed=TRUE)
      columna<-findInterval(par[2],c,rightmost.closed=TRUE)
      matriz[fila,columna] <- matriz[fila,columna]+1
    }
    cat(matriz,"\n")
    cat(frecuenciaEsperada,"\n")
    chiCalculado<-factor*sum((matriz-frecuenciaEsperada)^2)
    columna <- (1-(nivelSignificancia/100))
    fila <- ((k*k)-1)
    chiTeorico<-qchisq(columna,df=fila)
    cat("chiCalculado:",chiCalculado,"\n")
    cat("chiTeorico:",chiTeorico,"\n")
    if(chiCalculado<chiTeorico){
      cat("La muestra proviene de una poblacion independiente. Por tanto, posee \"independencia\"")
    }
    else{
      cat("La muestra proviene de una poblacion no independiente")
    }
  }


#PRUEBA DE KOLMOGOROV (UNIFORMIDAD)

obtenerDTeorico <- function(n,alpha){
  tablaKolmogorov <- data.frame(
    n=c(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,25,30,35,40,50,60,70,80,90,100),
    alpha_10 = c(0.950,0.776,0.642,0.564,0.510,0.470,0.438,0.411,0.388,0.368,0.352,0.338,0.352,0.314,0.304,0.295,0.286,0.278,0.272,0.264,0.240,0.220,0.210, rep(NA, 7)),
    alpha_5  = c(0.975,0.842,0.708,0.624,0.563,0.521,0.486,0.457,0.432,0.409,0.391,0.375,0.361,0.349,0.338,0.328,0.318,0.309,0.301,0.294,0.264,0.242,0.230,0.210,0.188,0.172,0.160,0.150,0.141,0.134),
    alpha_1  = c(0.995,0.929,0.829,0.734,0.669,0.618,0.577,0.543,0.514,0.486,0.468,0.450,0.433,0.418,0.404,0.392,0.381,0.371,0.363,0.352,0.317,0.290,0.270,0.252,0.226,0.207,0.192,0.180, rep(NA,2))
  )
  if(n>100){
    if(alpha==0.10){
      return(1.22/sqrt(n))
    } 
    if(alpha==0.05){
      return(1.36/sqrt(n))
    }
    if(alpha==0.01){
      return(1.63/sqrt(n))
    }
  }
  fila<-which(tablaKolmogorov$n==n)
  if(length(fila)==0){
    fila<-max(which(tablaKolmogorov$n<n))
  }
  columna<-switch(as.character(alpha),
                  "0.10"="alpha_10",
                  "0.05"="alpha_5",
                  "0.01"="alpha_1",
                  NA)
  if(is.na(columna)){
    niveles<-c(0.10,0.05,0.01)
    colNames<-c("alpha_10","alpha_5","alpha_1")
    valores<-sapply(colNames,function(col) tablaKolmogorov[fila,col])
    dAprox<-approx(niveles,valores,xout=alpha,rule=2)$y
    return(dAprox)
  }
  return(tablaKolmogorov[fila,columna])
}




pruebaKolmogorov <- function(muestra,nivelSignificancia){
  muestraOrdenada <- sort(muestra)
  tamanioMuestra <- length(muestraOrdenada)
  dMaximo <- -1
  for(i in 1:tamanioMuestra){
    frecuenciaEsperada <- (i/tamanioMuestra)
    diferencia <- abs(frecuenciaEsperada-muestraOrdenada[i])
    dMaximo <- max(dMaximo,diferencia)
  }
  fila <- tamanioMuestra
  columna <- (nivelSignificancia/100)
  dTeorico <- obtenerDTeorico(fila,columna)
  cat("dMaximoObservado:",dMaximo,"\n")
  cat("dTeorico:",dTeorico,"\n")
  if (dMaximo<dTeorico){
    cat("La muestra proviene de una poblacion uniforme. Por tanto, posee \"uniformidad\"")
  }
  else{
    cat("La muestra proviene de una poblacion no uniforme")
  }
}



#PRUEBA DE POKER (INDEPENDENCIA)
clasificar<-function(hand){
  frecuencia<-table(strsplit(hand,"")[[1]])
  maximaFrecuencia<-max(frecuencia)
  if (maximaFrecuencia==5) {
    return("Quintilla")
  }
  if(maximaFrecuencia==4){
    return("Poker")
  }
  if(maximaFrecuencia==3 && length(frecuencia)==2) {
    return("Full")
  }
  if (maximaFrecuencia==3){
    return("Trio")
  }
  if (maximaFrecuencia==2 && sum(frecuencia==2)==2){
    return("Dos pares")
  }
  if (maximaFrecuencia==2){
    return("Pareja")
  }
  if (maximaFrecuencia==1) {
    return("Todos distintos")
  }
}

pruebaPoker<-function(muestra,nivelSignificancia){
  tamanioMuestra<-length(muestra)
  digitos<-sapply(muestra,function(x){
    parteDecimal<-sub("^[0-9]+\\.","",format(x,scientific=FALSE))
    parteDecimal<-gsub("0+$","",parteDecimal)
    if(nchar(parteDecimal)==0) parteDecimal<-"0"
    return(parteDecimal)
  })
  manos<-sapply(digitos,clasificar)
  categorias<-c("Quintilla","Poker","Full","Trio","Dos pares","Pareja","Todos distintos")
  frecuenciasObservadas<-table(factor(manos, levels=categorias))
  frecuenciasObservadas<-as.numeric(frecuenciasObservadas)
  names(frecuenciasObservadas)<-categorias
  frecuenciasEsperadas<-c(
    "Todos distintos"=tamanioMuestra*0.3024,
    "Pareja"=tamanioMuestra*0.504,
    "Dos pares"=tamanioMuestra*0.108,
    "Trio"=tamanioMuestra*0.072,
    "Full"=tamanioMuestra*0.009,
    "Poker"=tamanioMuestra*0.0045,
    "Quintilla"=tamanioMuestra*0.0001
  )
  while(any(frecuenciasEsperadas<5,na.rm=TRUE)){
    if(all(frecuenciasEsperadas<5,na.rm=TRUE)){
      frecuenciasObservadas<-c("Fusionadas"=sum(frecuenciasObservadas))
      frecuenciasEsperadas<-c("Fusionadas"=sum(frecuenciasEsperadas))
      break
    }
    indicesFrecuenciasMenores5<-which(frecuenciasEsperadas<5)
    indicesMayor5<-which(frecuenciasEsperadas>=5)
    if(length(indicesMayor5)==0){
      frecuenciasObservadas<-c("Fusionadas"=sum(frecuenciasObservadas))
      frecuenciasEsperadas<-c("Fusionadas"=sum(frecuenciasEsperadas))
      break
    }
    ultimoMayor5<-tail(indicesMayor5,1) 
    nombreDestino<-names(frecuenciasEsperadas)[ultimoMayor5]
    for(i in rev(indicesFrecuenciasMenores5)){
      nombreFuente<-names(frecuenciasEsperadas)[i]
      if(nombreFuente!=nombreDestino){
        frecuenciasEsperadas[nombreDestino]<-frecuenciasEsperadas[nombreDestino]+frecuenciasEsperadas[nombreFuente]
        if(nombreFuente%in%names(frecuenciasObservadas)){
          frecuenciasObservadas[nombreDestino]<-frecuenciasObservadas[nombreDestino]+frecuenciasObservadas[nombreFuente]
        }
        frecuenciasEsperadas<-frecuenciasEsperadas[names(frecuenciasEsperadas)!=nombreFuente]
        frecuenciasObservadas<-frecuenciasObservadas[names(frecuenciasObservadas)!=nombreFuente]
      }
    }
  }
  frecuenciasObservadas<-frecuenciasObservadas[names(frecuenciasEsperadas)]
  frecuenciasObservadas[is.na(frecuenciasObservadas)]<-0
  cat(frecuenciasObservadas,"\n")
  cat(frecuenciasEsperadas,"\n")
  chiCalculado<-sum((frecuenciasEsperadas-frecuenciasObservadas)^2/frecuenciasEsperadas)
  fila<-length(frecuenciasEsperadas)-1
  columna<-(1-(nivelSignificancia/100))
  chiTeorico<-qchisq(columna,df=fila)
  cat("chiCalculado:",chiCalculado,"\n")
  cat("chiTeorico:",chiTeorico,"\n")
  if(chiCalculado<chiTeorico){
    cat("La muestra proviene de una poblacion independiente. Por tanto, posee \"independencia\"")
  }
  else{
    cat("La muestra proviene de una poblacion no independiente")
  }
}

#FUNCION PRINCIPAL
main <- function() {
  cat("Pruebas Estadisticas \n")
  cat("1:Prueba de promedios/normal(uniformidad) \n")
  cat("2:Prueba de frecuencias/chi-cuadrado(uniformidad) \n")
  cat("3:Prueba de las series(independencia) \n")
  cat("4:Prueba de Kolmogorov (uniformidad) \n")
  cat("5:Prueba de poker (independencia) \n")
  opcion<-as.integer(readline("Elija la prueba que quiere realizar: "))
  elementos<-readline("Ingresa los elementos de la muestra separados por espacios: ")
  #LIMPIEZA DE LA ENTRADA PARA TENER UN FORMATO CORRECTO
  elementos<-gsub(",",".",elementos)
  elementos<-trimws(elementos)    
  elementos<-gsub("\\s+"," ",elementos) 
  muestra<-as.numeric(unlist(strsplit(elementos," ")))
  nivelSignificancia<-as.numeric(readline("Ingresa el nivel de significancia en porcentaje sobre el 100%: "))
  if(opcion==1){
    pruebaPromedios(muestra,nivelSignificancia)
  }
  else{
    if(opcion==2){
      k<-as.integer(readline("Ingresa el numero de intervalos k: "))
      pruebaFrecuencia(muestra,nivelSignificancia,k)
    } 
    else{
      if(opcion==3){
        k<-as.integer(readline("Ingresa el numero de intervalos k: "))
        pruebaSeries(muestra,nivelSignificancia,k)
      } 
      else{
        if(opcion==4){
          pruebaKolmogorov(muestra,nivelSignificancia)
        } 
        else{
          if(opcion==5){
            pruebaPoker(muestra,nivelSignificancia)
          } 
          else{
            cat("Opcion invalida")
          }
        }
      }
    }
  }
}

