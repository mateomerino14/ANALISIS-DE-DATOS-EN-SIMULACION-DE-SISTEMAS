                #CODIGO DE LOS SISTEMAS REPRESENTADOS A LO LARGO DEL PROYECTO 



#-------------------------------------AUTOR-------------------------------------------
#Fecha: 07/09/2025
#Nombre: Mateo Alejandro Merino Vidal
#CodSis:202301308


#-----------------------------PASOS DE EJECUCION---------------------------------------
#1)Ejecutar el metodo main
#2)Seleccionar de las opciones disponibles, el sistema que se desea simular
#3)Ingresar el numero de carreras del programa


#-------------------------------IMPLEMENTACION-----------------------------------------

#FUNCION PARA EL LANZAMIENTO DE UNA MONEDA N VECES

lanzarMoneda<-function(N){
  #Contador del numero de veces que sale cruz o cara 
  frecuencias<-c(0,0)
  
  #Frecuencia relativa acumulada de cada cara de la moneda a largo de los N lanzamientos
  proporcionAcumulada <- matrix(0,nrow=N ,ncol=2)
  
  #Simulacion del lanzamiento de la moneda
  for(i in 1:N){
    resultado <- sample(1:2,1,replace = TRUE)
    frecuencias[resultado] <- frecuencias[resultado] + 1
    proporcionAcumulada[i,] <- frecuencias/i
    
  }
  
  #Frecuencia Absoluta Acumulada de los lados de la moneda despues de los N lanzamientos
  cat("Frecuencia absoluta Acumulada \n")
  cat("Caras :",frecuencias[1],"\n")
  cat("Cruz :",frecuencias[2],"\n")
  
  #Frecuencia Relativa Acumulada de los lados de la moneda despues de los N lanzamientos
  cat("Frecuencia relativa Acumulada \n")
  cat("Caras:", signif(frecuencias[1]/N,3), "\n")
  cat("Cruz:", signif(frecuencias[2]/N,3), "\n")
  
  #Frecuencia Porcentual Obtenida
  cat("Frecuencia Porcentual \n")
  cat("Caras:", signif(frecuencias[1]/N,3)*100, "% \n")
  cat("Cruz:", signif(frecuencias[2]/N,3)*100, "% \n")
  
  #Condicion para expresar las probabilidades en funcion de los graficos
  #Para una mejor observacion en cuanto al comportamiento del sistema
  
  if(N>=500){
    
    #Grafico de convergencia
    colores <- c("blue","red")
    matplot(1:N, proporcionAcumulada, type="l", lty=1, col=colores,
            xlab="Número de lanzamientos", ylab="Proporción acumulada",
            main=paste("Convergencia de la frecuencia relativa de los lados de la moneda en", N, "lanzamientos"))
    legend("topright",           
           legend=c("Cara","Cruz"),  
           col=colores,          
           lty=1,                
           cex=0.8)             
    abline(h=0.5, col="black", lty=2)
    
    
    #Grafico de barras
    barplot(frecuencias,
            col=colores,
            main=paste("Frecuencia absoluta de las caras de la moneda en", N, "lanzamientos"),
            ylab="Frecuencia",
            xlab = "Resultado",
            names.arg=c("Cara", "Cruz"),
            ylim=c(0, max(frecuencias, N/2)*1.1))
    abline(h=N/2, col="black", lty=2)  
  }
  
}

#----------------------------------------------------------------------------

#FUNCION PARA EL LANZAMIENTO DE UN DADO N VECES

lanzarDado<-function(N){
  #Contador del numero de veces en las que sale cada cara del dado
  frecuencias<-c(0,0,0,0,0,0)
  
  #Frecuencia relativa acumulada de cada cara del dado a largo de los N lanzamientos
  proporcionAcumulada <- matrix(0,nrow=N ,ncol=6)
  
  #Simulacion del lanzamiento del dado
  for(i in 1:N){
    resultado <- sample(1:6,1,replace = TRUE)
    frecuencias[resultado] <- frecuencias[resultado] + 1
    proporcionAcumulada[i,] <- frecuencias/i
  }
  
  #Frecuencia Absoluta Acumulada por cada una de las caras del dado despues de los N lanzamientos
  cat("Frecuencia absoluta Acumulada \n")
  cat("Cara 1 :",frecuencias[1],"\n")
  cat("Cara 2 :",frecuencias[2],"\n")
  cat("Cara 3 :",frecuencias[3],"\n")
  cat("Cara 4 :",frecuencias[4],"\n")
  cat("Cara 5 :",frecuencias[5],"\n")
  cat("Cara 6 :",frecuencias[6],"\n")
  
  #Frecuencia Relativa Acumulada por cada una de las caras del dado despues de los N lanzamientos
  cat("Frecuencia relativa Acumulada \n")
  cat("Cara 1 :",signif(frecuencias[1]/N,3),"\n")
  cat("Cara 2 :",signif(frecuencias[2]/N,3),"\n")
  cat("Cara 3 :",signif(frecuencias[3]/N,3),"\n")
  cat("Cara 4 :",signif(frecuencias[4]/N,3),"\n")
  cat("Cara 5 :",signif(frecuencias[5]/N,3),"\n")
  cat("Cara 6 :",signif(frecuencias[6]/N,3),"\n")
  
  #Frecuencia Porcentual Obtenida
  cat("Frecuencia Porcentual \n")
  cat("Cara 1 :",signif((frecuencias[1]/N),3)*100,"% \n")
  cat("Cara 2 :",signif((frecuencias[2]/N),3)*100,"% \n")
  cat("Cara 3 :",signif((frecuencias[3]/N),3)*100,"% \n")
  cat("Cara 4 :",signif((frecuencias[4]/N),3)*100,"% \n")
  cat("Cara 5 :",signif((frecuencias[5]/N),3)*100,"% \n")
  cat("Cara 6 :",signif((frecuencias[6]/N),3)*100,"% \n")
  
  #Condicion para expresar las probabilidades en funcion de los graficos
  #Para una mejor observacion en cuanto al comportamiento del sistema
  if(N>=500){
    
    #Grafico de convergencia
    colores <- c("red", "blue", "green", "orange", "purple", "cyan")
    matplot(1:N, proporcionAcumulada, type="l", lty=1, col=colores,
            xlab="Número de lanzamientos", ylab="Proporción acumulada",
            main=paste("Convergencia de la frecuencia relativa de las caras del dado en", N, "lanzamientos"))
    legend("topright",           
           legend=c("Cara 1","Cara 2","Cara 3","Cara 4","Cara 5","Cara 6"),  
           col=colores,          
           lty=1,                
           cex=0.8)             
    abline(h=1/6, col="black", lty=2)
    
    
    #Grafico de barras
    barplot(frecuencias,
            col=colores,
            main=paste("Frecuencia absoluta de las caras del dado en", N, "lanzamientos"),
            ylab="Frecuencia",
            xlab = "Resultado",
            names.arg=c("Cara 1","Cara 2","Cara 3","Cara 4","Cara 5","Cara 6"),
            ylim=c(0, max(frecuencias, N/6)*1.1))
    abline(h=N/6, col="black", lty=2)  
  }
  
}

#----------------------------------------------------------------------------

#FUNCION PARA EL LANZAMIENTO DE DOS DADOS N VECES

lanzar2Dados<-function(N){
  #Contador del numero de veces en las que sale cada suma de las caras de los dos dados
  frecuencias<-rep(0,11)
  
  #Frecuencia relativa acumulada de la suma de las caras de los dos dados a lo largo de los N lanzamientos
  proporcionAcumulada <- matrix(0,nrow=N ,ncol=11)
  
  #Simulacion del lanzamiento de los dos dados
  for(i in 1:N){
    dado1 <- sample(1:6,1,replace = TRUE)
    dado2 <- sample(1:6,1,replace = TRUE)
    suma <- dado1+dado2
    frecuencias[suma-1] <- frecuencias[suma-1] + 1
    proporcionAcumulada[i,] <- frecuencias/i
  }
  
  #Frecuencia Absoluta Acumulada de la suma generada de los lados de los dados despues de los N lanzamientos
  cat("Frecuencia Absoluta \n")
  for(i in 2:12){
    cat("Suma ",i,": ",frecuencias[i-1],"\n")
  }
  
  
  #Frecuencia Relativa Acumulada de la suma generada de los lados de los dados despues de los N lanzamientos
  cat("Frecuencia relativa \n")
  for(i in 2:12){
    cat("Suma ",i,": ",signif(frecuencias[i-1]/N,3),"\n")
  }
  
  cat("Frecuencia Porcentual \n")
  for(i in 2:12){
    cat("Suma ",i,": ",signif((frecuencias[i-1]/N),3)*100,"% \n")
  }
  
  #Condicion para expresar las probabilidades en funcion de los graficos
  #Para una mejor observacion en cuanto al comportamiento del sistema
  if(N>=500){
    
    probabilidadTeorica <- c(1,2,3,4,5,6,5,4,3,2,1)/36
    
    #Grafico de convergencia
    colores <- rainbow(11)
    matplot(1:N, proporcionAcumulada, type="l", lty=1, col=colores,
            xlab="Número de lanzamientos", ylab="Proporción acumulada",
            main= paste("Convergencia de la frecuencia relativa de las sumas de dos dados en", N, "lanzamientos"))
    for(i in 1:12){
      abline(h=probabilidadTeorica[i], col=colores[i], lty=2)
    }
    legend("topright",legend=paste("Suma",2:12),col=colores,lty=1, cex=0.7)
    
    
    #Grafico de barras
    barplot(frecuencias,col=colores,
            names.arg=paste("Suma",2:12),
            main=paste("Frecuencia absoluta de las sumas de dos dados en", N, "lanzamientos"),
            ylab="Frecuencia",
            xlab="Suma",
            ylim=c(0, max(frecuencias, N/11)*1.1))
    abline(h=N*probabilidadTeorica, col=colores, lty=2)
  }
}


#----------------------------------------------------------------------------

#FUNCION PRINCIPAL DE LA EJECUCION DEL PROGRAMA

main <- function(){
  cat("Elige una opción:\n")
  cat("1. Lanzar moneda\n")
  cat("2. Lanzar dado\n")
  cat("3. Lanzar dos dados\n")
  opcion <- as.integer(readline("Opción: "))
  corridas_input <- readline("Ingrese el número de corridas a los que se someterá el sistema, separados por una coma (ej: 10,20,30):\n")
  corridas <- as.integer(unlist(strsplit(corridas_input, ",")))
  if(length(corridas)==0){
    cat("No se ingresaron valores válidos.Terminando programa.\n")
    return()
  }
  for (N in corridas) {
    cat("\n============================\n")
    cat("Corrida con N =",N,"\n")
    if (opcion==1) {
      lanzarMoneda(N)
    } else if (opcion==2) {
      lanzarDado(N)
    } else if (opcion==3) {
      lanzar2Dados(N)
    } else {
      cat("Opcion invalida \n")
      break
    }
  }
}






