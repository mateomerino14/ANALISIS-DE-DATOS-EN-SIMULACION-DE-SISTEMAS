#TEMA:GENERADOR DE VARIABLES ALEATORIAS
#AUTOR: MATEO ALEJANDRO MERINO VIDAL
#FECHA: 13/11/2025

#-----------------------------------------------------------------


#GENERADOR DE NUMEROS ALEATORIOS

#GENERADOR CONGRUENCIAL MIXTO (Aplicado al Metodo del Rechazo)
GeneradorCongruencialMixto<-setRefClass("GeneradorCongruencialMixto",fields=list(
  semilla="numeric",
  multiplicador="numeric",
  incremento="numeric",
  modulo="numeric"
),
methods=list(generarNumeros=function(cantidad){
  valores<-numeric(cantidad+1)
  valores[1]<-semilla
  for(i in 2:(cantidad+1)){
    valores[i]<-(multiplicador*valores[i-1]+incremento)%%modulo
  }
  return(valores)
}))


#METODOS AUXILIARES

#Calcular la distribucion acumulada local en un intervalo desde LI a X
distribucion_acumulada_local<-function(x,indice_intervalo,funciones_densidad,areas_intervalos,limites_intervalos){
  funcion_intervalo<-funciones_densidad[[indice_intervalo]]
  lim_inferior<-limites_intervalos[indice_intervalo]
  lim_superior<-limites_intervalos[indice_intervalo+1]
  if(x<=lim_inferior){
    return(0)
  }
  if(x>=lim_superior){
    return(1)
  }
  area_parcial<-integrate(funcion_intervalo,lower=lim_inferior,upper=x)$value
  proporcion_parcial<-(area_parcial/areas_intervalos[indice_intervalo])
  return(proporcion_parcial)
}

#Despeje y obtencion de la ecuación que debe resolverse para encontrar el valor de X
ecuacion_raiz<-function(x,indice_intervalo,uniforme_local,funciones_densidad,areas_intervalos,limites_intervalos){
  distribucion_acumulada_local(x,indice_intervalo,funciones_densidad,areas_intervalos,limites_intervalos)-uniforme_local
}

#Obtener densidad global 
densidad_global<-function(valores_x,funciones_densidad,limites_intervalos){
  valores_densidad<-numeric(length(valores_x))
  for(i in 1:length(valores_x)){
    valor_x<-valores_x[i]
    if(valor_x<limites_intervalos[1] ||valor_x>limites_intervalos[length(limites_intervalos)]){
      valores_densidad[i]<-0
    }
    else{
      limites_inf<-limites_intervalos[-length(limites_intervalos)]
      limites_sup<-limites_intervalos[-1]
      indice_intervalo<-max(which(valor_x>=limites_inf & valor_x<=limites_sup))
      funcion_intervalo<-funciones_densidad[[indice_intervalo]]
      valores_densidad[i]<-funcion_intervalo(valor_x)
    }
  }
  valores_densidad
}

#Verificar si una funcion de densidad simple es estadisticamente valida en [li,ls]
validar_densidad_simple<-function(funcion,li,ls,tolerancia=1e-6){
  puntos<-seq(li,ls,length.out=500)
  valores<-funcion(puntos)
  if(any(is.na(valores)|is.infinite(valores))){
    return(FALSE)
  }
  if(any(valores< -tolerancia)){
    return(FALSE)
  }
  area<-integrate(funcion,lower=li,upper=ls)$value
  if(area<=0){
    return(FALSE)
  }
  if(abs(area-1)>tolerancia){
    return(FALSE)
  }
  return(TRUE)
}

#Verificar si un conjunto de subfunciones forma una densidad global valida
validar_densidad_compuesta<-function(funciones_densidad,limites_intervalos,tolerancia=1e-6){
  cantidad_intervalos<-length(funciones_densidad)
  area_total<-0
  for(i in 1:cantidad_intervalos){
    funcion<-funciones_densidad[[i]]
    li<-limites_intervalos[i]
    ls<-limites_intervalos[i+1]
    puntos<-seq(li,ls,length.out=500)
    valores<-funcion(puntos)
    if(any(is.na(valores)|is.infinite(valores))){
      return(FALSE)
    }
    if(any(valores< -tolerancia)){
      return(FALSE)
    }
    area_i<-integrate(funcion,lower=li,upper=ls)$value
    if(area_i<0){
      return(FALSE)
    }
    area_total<-area_total+area_i
  }
  if(abs(area_total-1)>tolerancia){
    return(FALSE)
  }
  return(TRUE)
}

#METODOS GENERADORES DE VARIABLES ALEATORIAS

#Metodo de la transformada inversa
transformada_inversa<-function(cantidad_valores_x,funciones_densidad,limites_intervalos){
  #Calculo de los valores de X
  if(is.function(funciones_densidad)){
    lista_funciones_densidad<-list(funciones_densidad)
    li_global<-limites_intervalos[1]
    ls_global<-limites_intervalos[length(limites_intervalos)]
    es_valida<-validar_densidad_simple(funciones_densidad,li_global,ls_global)
    if(!es_valida){
      cat("La funcion de densidad no es estadisticamente valida para el Metodo de Transformada Inversa.\n")
      invisible(NULL)
      return()
    }
  } 
  else{
    lista_funciones_densidad<-funciones_densidad
    es_valida<-validar_densidad_compuesta(lista_funciones_densidad,limites_intervalos)
    if(!es_valida){
      cat("La funcion de densidad general no es estadisticamente valida para el Metodo de Transformada Inversa.\n")
      invisible(NULL)
      return()
    }
  }
  cantidad_intervalos<-length(lista_funciones_densidad)
  areas_intervalos<-numeric(cantidad_intervalos)
  for(i in 1:cantidad_intervalos){
    funcion<-lista_funciones_densidad[[i]]
    li<-limites_intervalos[i]
    ls<-limites_intervalos[i+1]
    areas_intervalos[i]<-integrate(funcion,lower=li,upper=ls)$value
  }
  area_total<-sum(areas_intervalos)
  probabilidades_intervalos<-areas_intervalos/area_total
  probabilidades_acumuladas<-cumsum(probabilidades_intervalos)
  valores_uniformes<-runif(cantidad_valores_x)
  valores_generados<-numeric(cantidad_valores_x)
  for(k in 1:cantidad_valores_x){
    uniforme_actual<-valores_uniformes[k]
    indice_intervalo<-which(uniforme_actual<=probabilidades_acumuladas)[1]
    if(indice_intervalo==1){
      probabilidad_acumulada_previa<-0
    }
    else{
      probabilidad_acumulada_previa<-probabilidades_acumuladas[indice_intervalo-1]
    }
    probabilidad_intervalo_actual<-probabilidades_intervalos[indice_intervalo]
    uniforme_local<-(uniforme_actual-probabilidad_acumulada_previa)/probabilidad_intervalo_actual
    li<-limites_intervalos[indice_intervalo]
    ls<-limites_intervalos[indice_intervalo+1]
    resultado_raiz<-uniroot(ecuacion_raiz,lower=li,upper=ls,indice_intervalo=indice_intervalo,uniforme_local=uniforme_local,funciones_densidad=lista_funciones_densidad,areas_intervalos=areas_intervalos,limites_intervalos=limites_intervalos)
    x_resultado<-resultado_raiz$root
    valores_generados[k]<-x_resultado
    
    #Impresion de Resultados
    cat("Para U =",round(uniforme_actual,5),"→ X =",round(x_resultado,5),"\n")
  }
  
  #Parte grafica (Histogramas)
  puntos<-seq(limites_intervalos[1],limites_intervalos[length(limites_intervalos)],length.out=500)
  valores_densidad<-densidad_global(puntos,lista_funciones_densidad,limites_intervalos)
  hist(valores_generados,probability=TRUE,main="Histograma de valores de X y densidad teorica",xlab="X",col="lightblue",border="gray")
  lines(puntos,valores_densidad,col="red",lwd=2)
  invisible(NULL)
}

#Metodo del rechazo con generador congruencial mixto
aceptacion_rechazo<-function(cantidad_valores_x,funcion_densidad,limite_inferior,limite_superior,generador){
  #Verificar que la funcion de densidad sea estadisticamente valida
  es_valida<-validar_densidad_simple(funcion_densidad,limite_inferior,limite_superior)
  if(!es_valida){
    cat("La funcion de densidad no es estadisticamente valida para el Metodo de Rechazo.\n")
    invisible(NULL)
    return()
  }
  #Obtener el punto maximo de la funcion
  opt<-optimize(funcion_densidad,interval=c(limite_inferior,limite_superior),maximum=TRUE)
  fmax<-opt$objective
  if(fmax<=0){
    cat("La funcion de densidad no es valida para el Metodo de Rechazo (maximo menor o igual a 0).\n")
    invisible(NULL)
    return()
  }
  k_factor<-10
  cantidad_intentos<-2*cantidad_valores_x*k_factor
  secuencia<-generador$generarNumeros(cantidad_intentos)
  u<-secuencia/generador$modulo
  x_aceptados<-numeric(cantidad_valores_x)
  i<-0
  pos<-1
  while(i<cantidad_valores_x && pos<=length(u)-1){
    R1<-u[pos]
    R2<-u[pos+1]
    pos<-pos+2
    x_propuesta<-limite_inferior+(limite_superior-limite_inferior)*R1
    fx<-funcion_densidad(x_propuesta)
    #Impresion de resultados
    if(R2<=fx/fmax){
      i<-i+1
      x_aceptados[i]<-x_propuesta
      cat("R1 =",round(R1,5),"R2 =",round(R2,5),"X =",round(x_propuesta,5),"→ ACEPTADO\n")
    }
    else{
      cat("R1 =",round(R1,5),"R2 =",round(R2,5),"X =",round(x_propuesta,5),"→ RECHAZADO\n")
    }
  }
  if(i<cantidad_valores_x){
    cat("Advertencia: solo se aceptaron",i,"valores de X.\n")
  } 
  else{
    cat("Total de X aceptados:",i,"\n")
  }
  #Parte grafica(Histograma)
  if(i>0){
    x_usados<-x_aceptados[1:i]
    puntos<-seq(limite_inferior,limite_superior,length.out=500)
    densidad_teorica<-funcion_densidad(puntos)
    hist(x_usados,probability=TRUE,main="Histograma de valores de X y densidad teorica",xlab="X",col="lightblue",border="gray")
    lines(puntos,densidad_teorica,col="red",lwd=2)
  }
  invisible(NULL)
}

#Metodo de Composicion (Empleando partes de las implementaciones anteriores del metodo de integracion inversa y de rechazo)
composicion<-function(cantidad_valores_x,funciones_densidad,limites_intervalos,generador){
  if(is.function(funciones_densidad)){
    lista_funciones_densidad<-list(funciones_densidad)
    li_global<-limites_intervalos[1]
    ls_global<-limites_intervalos[length(limites_intervalos)]
    es_valida<-validar_densidad_simple(funciones_densidad,li_global,ls_global)
    if(!es_valida){
      cat("La funcion de densidad no es estadisticamente valida para el Metodo de Composicion.\n")
      invisible(NULL)
      return()
    }
  } 
  else{
    lista_funciones_densidad<-funciones_densidad
    es_valida<-validar_densidad_compuesta(lista_funciones_densidad,limites_intervalos)
    if(!es_valida){
      cat("La funcion de densidad general no es estadisticamente valida para el Metodo de Composicion.\n")
      invisible(NULL)
      return()
    }
  }
  cantidad_intervalos<-length(lista_funciones_densidad)
  areas_intervalos<-numeric(cantidad_intervalos)
  for(i in 1:cantidad_intervalos){
    funcion<-lista_funciones_densidad[[i]]
    li<-limites_intervalos[i]
    ls<-limites_intervalos[i+1]
    areas_intervalos[i]<-integrate(funcion,lower=li,upper=ls)$value
  }
  area_total<-sum(areas_intervalos)
  probabilidades_intervalos<-areas_intervalos/area_total
  probabilidades_acumuladas<-cumsum(probabilidades_intervalos)
  valores_generados<-numeric(cantidad_valores_x)
  cantidad_uniformes<-2*cantidad_valores_x
  secuencia<-generador$generarNumeros(cantidad_uniformes)
  u<-secuencia/generador$modulo
  pos<-1
  for(k in 1:cantidad_valores_x){
    R1<-u[pos]
    uniforme_local<-u[pos+1]
    pos<-pos+2
    indice_intervalo<-which(R1<=probabilidades_acumuladas)[1]
    li<-limites_intervalos[indice_intervalo]
    ls<-limites_intervalos[indice_intervalo+1]
    resultado_raiz<-uniroot(ecuacion_raiz,lower=li,upper=ls,indice_intervalo=indice_intervalo,uniforme_local=uniforme_local,funciones_densidad=lista_funciones_densidad,areas_intervalos=areas_intervalos,limites_intervalos=limites_intervalos)
    x_resultado<-resultado_raiz$root
    valores_generados[k]<-x_resultado
    cat("R1 =",round(R1,5),"Intervalo",indice_intervalo,"Ulocal =",round(uniforme_local,5),"→ X =",round(x_resultado,5),"\n")
  }
  #Parte grafica (Histograma)
  puntos<-seq(limites_intervalos[1],limites_intervalos[length(limites_intervalos)],length.out=500)
  valores_densidad<-densidad_global(puntos,lista_funciones_densidad,limites_intervalos)
  hist(valores_generados,probability=TRUE,main="Histograma de valores de X (composicion) y densidad teorica",xlab="X",col="lightblue",border="gray")
  lines(puntos,valores_densidad,col="red",lwd=2)
  invisible(NULL)
}


#METODOS PRINCIPAL
main<-function(){
  corridas<-c(1,3,5,10,30,50,100,300,500,1000,3000,5000,10000)
  generador<-GeneradorCongruencialMixto$new(
    semilla=13579,
    multiplicador=1103515245,
    incremento=12345,
    modulo=2^31
  )
  cat("====================================================\n")
  cat(" METODOS PARA LA GENERACION DE VARIABLES ALEATORIAS \n")
  cat("====================================================\n")
  cat("1. Metodo de Transformada Inversa\n")
  cat("2. Metodo de Rechazo\n")
  cat("3. Metodo de Composicion\n")
  cat("====================================================\n")
  opcion<-as.integer(readline("Escoge una metodo: \n"))
  
  #Aplicacion de ejemplo del metodo de transformada Inversa
  if(opcion==1){
    cat("METODO DE TRANSFORMADA INVERSA \n")
    f_inv_1<-function(x){
      resultado<-numeric(length(x))
      for(i in 1:length(x)){
        if(x[i]>=0 && x[i]<2){
          resultado[i]<-x[i]/4
        }
        else{
          resultado[i]<-0
        }
      }
      return(resultado)
    }
    
    f_inv_2<-function(x){
      resultado<-numeric(length(x))
      for(i in 1:length(x)){
        if(x[i]>=2 && x[i]<=4){
          resultado[i]<-(4-x[i])/4
        }
        else{
          resultado[i]<-0
        }
      }
      return(resultado)
    }
    funciones_inv<-list(f_inv_1,f_inv_2)
    limites_inv<-c(0,2,4)
    for(n in corridas){
      cat("----------------------------------------------------\n")
      cat("CANTIDAD DE VALORES:",n,"\n")
      transformada_inversa(n,funciones_inv,limites_inv)
      cat("----------------------------------------------------\n\n")
    }
  }
  
  #Aplicacion de ejemplo del metodo de rechazo
  else if(opcion==2){
    cat("METODO DEL RECHAZO \n")
    f_rechazo<-function(x){
      resultado<-numeric(length(x))
      for(i in 1:length(x)){
        if(x[i]>=0 && x[i]<=1){
          resultado[i]<-6*x[i]*(1-x[i])
        }
        else{
          resultado[i]<-0
        }
      }
      return(resultado)
    }
    for(n in corridas){
      cat("----------------------------------------------------\n")
      cat("CANTIDAD DE VALORES:",n,"\n")
      aceptacion_rechazo(n,f_rechazo,0,1,generador)
      cat("----------------------------------------------------\n\n")
    }
  }
  #Aplicacion de ejemplo del metodo de composicion
  else if(opcion==3){
    cat("METODO DE COMPOSICION \n")
    f1<-function(x){
      resultado<-numeric(length(x))
      for(i in 1:length(x)){
        if(x[i]>=0 && x[i]<1){
          resultado[i]<-(2/7)*x[i]
        }
        else{
          resultado[i]<-0
        }
      }
      return(resultado)
    }
    
    f2<-function(x){
      resultado<-numeric(length(x))
      for(i in 1:length(x)){
        if(x[i]>=1 && x[i]<3){
          resultado[i]<-(2/7)
        }
        else{
          resultado[i]<-0
        }
      }
      return(resultado)
    }
    
    f3<-function(x){
      resultado<-numeric(length(x))
      for(i in 1:length(x)){
        if(x[i]>=3 && x[i]<=5){
          resultado[i]<-((2/7)*(5-x[i])/2)
        }
        else{
          resultado[i]<-0
        }
      }
      return(resultado)
    }
    
    
    funciones_comp<-list(f1,f2,f3)
    limites_comp<-c(0,1,3,5)
    
    for(n in corridas){
      cat("----------------------------------------------------\n")
      cat("CANTIDAD DE VALORES:",n,"\n")
      composicion(n,funciones_comp,limites_comp,generador)
      cat("----------------------------------------------------\n\n")
    }
  }
  else{
    cat("Opcion no disponible \n")
  }
}
