#TEMA:APLICACIONES DE SIMULACION DE SISTEMAS
#AUTOR: MATEO ALEJANDRO MERINO VIDAL
#FECHA: 08/12/2025

#-----------------------------------------------------------------
#Generador Congruencial Mixto
GeneradorCongruencialMixto<-setRefClass(
  "GeneradorCongruencialMixto",
  fields=list(
    semilla="numeric",
    multiplicador="numeric",
    incremento="numeric",
    modulo="numeric"
  ),
  methods = list(
    generarU = function(){
      semilla<<-(multiplicador*semilla +incremento)%%modulo
      return(semilla/modulo)
    }
  )
)


#Ejercicio1

apostar <- function(monto){
  generador<-GeneradorCongruencialMixto$new(
    semilla=runif(1,0,1000),
    multiplicador=runif(1,0,1000),
    incremento=runif(1,0,1000),
    modulo=runif(1,1,1000)
  )
  apuestaAnterior<-10
  while(monto>0 && monto<50){
    r<-generador$generarU()
    if(r>=0.5){
      i<-0
      monto<-monto+apuestaAnterior
    } 
    else{
      i<-1
      monto<-monto-apuestaAnterior
    }
    apuesta<-(i*2*apuestaAnterior)+(10*(1-i))
    if(monto<apuesta){
      apuesta<-monto
    }
    apuestaAnterior<-apuesta
  }
  
  if(monto==0){
    return(0)
  } 
  else{
    return(1)
  }
}

ejercicio1 <- function(n){
  resultados<-numeric(n)
  ganadas<-0
  for(i in 1:n){
    resultado<-apostar(10)
    ganadas<-ganadas+resultado
    resultados[i]<-ganadas/i
  }
  probabilidad_final<-resultados[n]
  cat("Corridas realizadas:",n,"\n")
  cat("Probabilidad experimental final:",probabilidad_final,"\n")
  cat("Probabilidad teorica:",0.5,"\n")
  cat("Diferencia absoluta:",abs(probabilidad_final-0.5),"\n")
  plot(resultados,type="l",col="blue",lwd=2,ylim=c(0,1),main="Convergencia de la probabilidad experimental hacia la teorica",xlab="Número de corridas",ylab="Probabilidad acumulada")
  abline(h=0.2,col="red",lwd=2,lty=2)
  legend("bottomright",legend=c("Experimental","Teórica (0.2)"),col=c("blue","red"), lty=c(1,2), lwd=2)
  invisible(probabilidad_final)
}

#Ejercicio2

ejercicio2<-function(n){
  f<-0
  correctas<-0
  resultados<-numeric(n)
  generador<-GeneradorCongruencialMixto$new(
    semilla=runif(1,0,1000),
    multiplicador=runif(1,0,1000),
    incremento=runif(1,0,1000),
    modulo=runif(1,1,1000)
  )
  while(f<n){
    i<-0
    sumaPesos<-0
    while(i<5){
      r<-generador$generarU()
      if(r<0.5){
        peso<-190+sqrt(800*r)
      }else{
        peso<-230-sqrt(800*(1-r))
      }
      sumaPesos<-sumaPesos+peso
      i<-i+1
    }
    if(sumaPesos<=1000){
      correctas<-correctas+1
    }
    f<-f+1
    resultados[f]<-correctas/f
  }
  
  prob<-correctas/n
  cat("Corridas realizadas:",n,"\n")
  cat("Probabilidad experimental final:",prob,"\n")
  plot(resultados,type="l",col="blue",lwd=2,ylim=c(0,1),main="Convergencia de la probabilidad experimental",xlab="Número de corridas",ylab="Probabilidad acumulada")
  invisible(prob)
}


#Ejercicio3
ejercicio3<-function(n){
  i<-1
  e<-0
  resultados<-numeric(n)
  generador<-GeneradorCongruencialMixto$new(
    semilla=runif(1,0,1000),
    multiplicador=runif(1,0,1000),
    incremento=runif(1,0,1000),
    modulo=runif(1,1,1000)
  )
  while(i<=n){
    r1<-generador$generarU()
    r2<-generador$generarU()
    if(sqrt(r1*r1+r2*r2)<=1){
      e<-e+1
    }
    resultados[i]<-4*(e/i)
    i<-i+1
  }
  pi_est<-resultados[n]
  cat("Corridas realizadas:",n,"\n")
  cat("Valor teorico de pi:",pi,"\n")
  cat("Valor experimental de pi:",pi_est,"\n")
  cat("Diferencia absoluta:",abs(pi-pi_est),"\n")
  plot(resultados,type="l",lwd=2,main="Convergencia del valor experimental de pi",xlab="Numero de corridas",ylab="Valor estimado de pi")
  abline(h=pi,lty=2,lwd=2)
  invisible(pi_est)
}

#Ejercicio4
infl_pesimista<-c(18,22,25,28,28)
infl_mas_prob<-c(15,18,22,25,22)
infl_optimista<-c(12,15,19,22,19)

rtri_inv<-function(a,c,b,u){
  p<-(c-a)/(b-a)
  if(u<=p){
    x<-a+sqrt(u*(b-a)*(c-a))
  }else{
    x<-b-sqrt((1-u)*(b-a)*(b-c))
  }
  x
}

simularTIR<-function(){
  generador<-GeneradorCongruencialMixto$new(
    semilla=runif(1,0,1000),
    multiplicador=runif(1,0,1000),
    incremento=runif(1,0,1000),
    modulo=runif(1,1,1000)
  )
  u1<-generador$generarU()
  u2<-generador$generarU()
  AF<-rtri_inv(-100000,-70000,-60000,u1)
  AC<-rtri_inv(-40000,-30000,-25000,u2)
  X<-numeric(5)
  i<-numeric(5)
  for(t in 1:5){
    ut1<-generador$generarU()
    ut2<-generador$generarU()
    X[t]<-rtri_inv(30000,40000,45000,ut1)
    a_it<-infl_pesimista[t]
    c_it<-infl_mas_prob[t]
    b_it<-infl_optimista[t]
    i[t]<-rtri_inv(a_it,c_it,b_it,ut2)/100
  }
  tasa<-0.5
  D<-0.8*AF/5
  S<-numeric(5)
  infl_acum<-1
  for(t in 1:5){
    infl_acum<-infl_acum*(1+i[t])
    X_nom<-X[t]*(1+i[t])
    U_t<-X_nom-D-AC*i[t]
    Imp_t<-tasa*U_t
    CF_nom<-X_nom-Imp_t
    S[t]<-CF_nom/infl_acum
  }
  VR<-AC+0.2*AF*(1-tasa)
  f<-function(r){
    sum(S/(1+r)^(1:5))+VR/(1+r)^5-AF-AC
  }
  r_TIR<-uniroot(f,c(-0.5,0.5))$root
  r_TIR
}

ejercicio4<-function(n,TREMA=0.15){
  TIRs<-numeric(n)
  for(k in 1:n){
    TIRs[k]<-simularTIR()
  }
  prob<-mean(TIRs>TREMA)
  cat("Corridas realizadas:",n,"\n")
  cat("TREMA:",TREMA,"\n")
  cat("Probabilidad experimental de que TIR > TREMA:",prob,"\n")
  minT<-min(TIRs)
  maxT<-max(TIRs)
  cortes<-seq(minT,maxT,length.out=21)
  h<-hist(TIRs,breaks=cortes,plot=FALSE)
  frec<-h$counts/n
  frec_acum<-cumsum(frec)
  x<-h$breaks[-1]
  plot(x,frec_acum,type="l",lwd=2,xlab="TIR",ylab="F(TIR)",main="Distribucion acumulada de la TIR")
  invisible(list(prob=prob,TIRs=TIRs,limites_inf=h$breaks[-length(h$breaks)],limites_sup=h$breaks[-1],frec=frec,frec_acum=frec_acum))
}

#Ejercicio5
rdiscreta <- function(valores, probabilidades, u) {
  prob_acum <- cumsum(probabilidades)
  indice <- which(u <= prob_acum)[1]
  return(valores[indice])
}

demanda_cant<-35:60
demanda_prob<-c(
  0.010,0.015,0.020,0.020,0.022,0.023,0.027,0.028,0.029,0.035,
  0.045,0.060,0.060,0.070,0.070,0.080,0.080,0.075,0.070,0.065,
  0.060,0.040,0.040,0.035,0.016,0.015
)

factores_estacionales<-c(
  1.20,1.00,0.90,0.85,0.80,0.70,
  0.80,0.90,1.00,1.20,1.30,1.40
)

prob_plazo<-c(0.30,0.40,0.30)

simular_inventario<-function(q,R,generador){
  inventario<-numeric(13)
  faltantes<-numeric(12)
  ordenes<-numeric(12)
  llegadas<-numeric(13)
  inventario[1]<-150
  
  for(mes in 1:12){
    inventario[mes]<-inventario[mes]+llegadas[mes]
    u1<-generador$generarU()
    demanda<-rdiscreta(demanda_cant,demanda_prob,u1)*factores_estacionales[mes]
    
    if(inventario[mes]<R){
      ordenes[mes]<-q
      u2<-generador$generarU()
      plazo<-rdiscreta(c(1,2,3),prob_plazo,u2)
      if(mes+plazo<=12) llegadas[mes+plazo]<-llegadas[mes+plazo]+q
    }
    
    if(inventario[mes]>=demanda){
      inventario[mes+1]<-inventario[mes]-demanda
    }else{
      faltantes[mes]<-demanda-inventario[mes]
      inventario[mes+1]<-0
    }
  }
  
  costo_orden<-100*sum(ordenes>0)
  costo_inventario<-20*sum((inventario[1:12]+inventario[2:13])/2)
  costo_faltantes<-50*sum(faltantes)
  costo_total<-costo_orden+costo_inventario+costo_faltantes
  
  costo_total
}

buscar_optimo<-function(n,q_vals,R_vals){
  generador<-GeneradorCongruencialMixto$new(
    semilla=runif(1,0,1000),
    multiplicador=runif(1,0,1000),
    incremento=runif(1,0,1000),
    modulo=runif(1,1,1000)
  )
  
  tabla<-data.frame(q=integer(),R=integer(),Costo=numeric())
  idx<-1
  
  for(q in q_vals){
    for(R in R_vals){
      costos<-numeric(n)
      for(k in 1:n){
        costos[k]<-simular_inventario(q,R,generador)
      }
      tabla[idx,]<-c(q,R,mean(costos))
      idx<-idx+1
    }
  }
  
  tabla[order(tabla$Costo),]
}

grafico_costos<-function(tabla){
  q_vals<-sort(unique(tabla$q))
  R_vals<-sort(unique(tabla$R))
  z<-matrix(NA,length(R_vals),length(q_vals))
  
  for(i in 1:nrow(tabla)){
    qi<-which(q_vals==tabla$q[i])
    ri<-which(R_vals==tabla$R[i])
    z[ri,qi]<-tabla$Costo[i]
  }
  
  image(q_vals,R_vals,z,xlab="q",ylab="R",main="Mapa de calor del costo promedio")
  contour(q_vals,R_vals,z,add=TRUE)
}

grafico_costos3D<-function(tabla){
  q_vals<-sort(unique(tabla$q))
  R_vals<-sort(unique(tabla$R))
  z<-matrix(NA,length(R_vals),length(q_vals))
  
  for(i in 1:nrow(tabla)){
    qi<-which(q_vals==tabla$q[i])
    ri<-which(R_vals==tabla$R[i])
    z[ri,qi]<-tabla$Costo[i]
  }
  
  persp(q_vals,R_vals,z,theta=40,phi=30,xlab="q",ylab="R",zlab="Costo",ticktype="detailed")
}

ejercicio_inventarios_completo<-function(n,q_vals,R_vals){
  tabla<-buscar_optimo(n,q_vals,R_vals)
  print(tabla)
  grafico_costos(tabla)
  grafico_costos3D(tabla)
  tabla[1,]
}



#Ejercicio6
sumar_dados<-function(g){
  d1<-ceiling(g$generarU()*6);
  d2<-ceiling(g$generarU()*6);
  return(d1+d2)
  }

jugar_711<-function(g){
  s<-sumar_dados(g)
  if(s==7||s==11){return(1)}
  else{
    if(s==2||s==3||s==12){
      return(0)
      }
    else{
      punto<-s
      repeat{
        s<-sumar_dados(g)
        if(s==punto){
          return(1)
          }
        else{
          if(s==7){
            return(0)
            }
        }
      }
    }
  }
}

simular_capital<-function(capital_inicial){
  generador<-GeneradorCongruencialMixto$new(
    semilla=runif(1,0,1000),
    multiplicador=runif(1,0,1000),
    incremento=runif(1,0,1000),
    modulo=runif(1,1,1000)
  )
  capital<-capital_inicial
  pasos<-0
  while(capital>0 && capital<50 && pasos<100){
    r <- jugar_711(generador)
    if(r==1){
      capital<-capital+1
    }else{
      capital<-capital-1
    }
    pasos<-pasos+1
  }
  if(capital==0){
    return(1)
  }else{
    return(0)
  }
}


prob_quiebra_convergencia<-function(n){
  quiebras<-0
  resultados<-numeric(n)
  for(i in 1:n){
    quiebras<-quiebras+simular_capital(20)
    resultados[i]<-quiebras/i
  }
  plot(resultados,type="l",lwd=2,xlab="Numero de corridas",ylab="Probabilidad acumulada de quiebra",main="Convergencia de la probabilidad de quiebra en el juego 7-11")
  prob_final<-resultados[n]
  cat("Corridas realizadas:",n,"\n")
  cat("Probabilidad experimental de quiebra:",prob_final,"\n")
}

#Metodo Principal

main<-function(){
  corridas<-c(10,30,50,100,300,500,1000)
  cat("============================================\n")
  cat("   APLICACIONES DE SIMULACION DE SISTEMAS   \n")
  cat("============================================\n")
  cat("1.Juego de apuestas \n")
  cat("2.Pesos del camion \n")
  cat("3.Estimacion de PI \n")
  cat("4.Proyecto-TIR \n")
  cat("5.Inventarios \n")
  cat("6.Juego 7-11 - Quiebra \n")
  cat("============================================\n")
  opcion<-as.integer(readline("Seleccione un ejercicio: "))
  if(opcion==1){
    cat("\n EJERCICIO 1: Juego de apuestas \n")
    for(n in corridas){
      cat("\n--------------------------------------------\n")
      cat("Corridas=",n,"\n")
      ejercicio1(n)
    }
  }
  else if(opcion==2){
    cat("\n EJERCICIO 2:Pesos del camion \n")
    for(n in corridas){
      cat("\n--------------------------------------------\n")
      cat("Corridas =",n,"\n")
      ejercicio2(n)
    }
  }
  else if(opcion==3){
    cat("\n EJERCICIO 3:Estimacion de PI \n")
    for(n in corridas){
      cat("\n--------------------------------------------\n")
      cat("Corridas =",n,"\n")
      ejercicio3(n)
    }
  }
  else if(opcion==4){
    cat("\n EJERCICIO 4:Proyecto-TIR \n")
    for(n in corridas){
      cat("\n--------------------------------------------\n")
      cat("Corridas=",n,"\n")
      ejercicio4(n,0.15)
    }
  }
  else if(opcion==5){
    cat("\n EJERCICIO 5:Inventarios \n")
    q_vals<-seq(150,250,10)
    R_vals<-seq(80,180,10)
    for(n in corridas){
      cat("\n--------------------------------------------\n")
      cat("Corridas=",n,"\n")
      ejercicio_inventarios_completo(n,q_vals,R_vals)
    }
  }
  else if(opcion==6){
    cat("\n EJERCICIO 6:Juego 7-11-Quiebra \n")
    for(n in corridas){
      cat("\n--------------------------------------------\n")
      cat("Corridas=",n,"\n")
      prob_quiebra_convergencia(n)
    }
  }
  else{
    cat("Opcion invalida \n")
  }
}


