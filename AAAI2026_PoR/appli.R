library(readr)
D <- as.matrix(read.csv("clinical_trial_data.csv"))


#S>H>B
DS<-subset(D,D[,5]=="H")[,c("Thromb.count","ADP","TRAP")]
DH<-subset(D,D[,5]=="S")[,c("Thromb.count","ADP","TRAP")]
DB<-subset(D,D[,5]=="B")[,c("Thromb.count","ADP","TRAP")]


plot(DS[,1],DS[,3],xlim=c(0.5,1.5),ylim=c(0.5,1.5))
par(new=T)
plot(DH[,1],DH[,3],col=2,xlim=c(0.5,1.5),ylim=c(0.5,1.5))



Boot<-1000

R<-numeric(Boot)
R_l<-numeric(Boot)
R_u<-numeric(Boot)



for(boot in 1:Boot){
  
  N0<-length(DS[,1])
  N1<-length(DH[,1])
  N2<-length(DB[,1])
  
  ID0<-sample(1:N0,N0,replace = TRUE)
  ID1<-sample(1:N1,N0,replace = TRUE)
  ID2<-sample(1:N2,N0,replace = TRUE)
  
  DS_s<-DS[ID0,]
  DH_s<-DH[ID1,]
  DB_s<-DB[ID2,]
  
  DS_b<-DS_s[,"Thromb.count"]
  
  DH_b<-numeric(N0)
    for(i in 1:N0){
      DH_b[i]<-DH_s[floor(N0*((i-1)/N0))+1,"Thromb.count"]
    }
  DB_b<-numeric(N0)
  for(i in 1:N0){
    DB_b[i]<-DB_s[min(floor(N0*((i-1)/N0))+1,N2),"Thromb.count"]
  }
  
  
  D0<-DS_b
  D1<-DB_b
  D2<-DH_b
  
  D0u<-DB_s[,"Thromb.count"]
  D1u<-DH_s[,"Thromb.count"]
  D2u<-DS_s[,"Thromb.count"]
  
  
  a<-0
  for(i in 1:N0){
    a<-a+as.numeric(D0[i]>D1[i]&&D1[i]>D2[i])
  }
  
  
  
  D0<-DS_b
  D1<-DH_b
  D2<-DB_b
  
  
  b<-0
  for(i in 1:N0){
    b<-b+as.numeric(D0[i]>D1[i]&&D1[i]>D2[i])
  }
  
  c<-0
  for(i in 1:N0){
    c<-c+as.numeric(D0[i]>D1[i]&&D0[i]>D2[i])
  }
  
  #R[boot]<-a/N0
  #R[boot]<-(a+b)/N0
  R[boot]<-(c)/N0
  
  
  #R[boot]<-mean(as.numeric(DS_s[,"Thromb.count"]))
  
  #a_l<-0
  #for(kk in 1:100){
  #  yy<-runif(2,0,2)
  #  y_1<-max(yy)
  #  y_2<-min(yy)
  #  P_Y10<-mean(D0u>y_1)
  #  P_Y21<-mean(D1u>y_2)
  #  P_Y11<-mean(D1u>y_1)
  #  P_Y22<-mean(D1u>y_2)
  #  a_l<-max(a_l,max(P_Y10+P_Y21-P_Y11-P_Y22-1,0))
  #}
  
  #R_l[boot]<-a_l
  
  
  
  al1<-0
  d1<-0
  d2<-1
  for(kk in 1:100){
    yy<-runif(1,0,2)
    P_Y0<-mean(D0u<yy)
    P_Y1<-mean(D1u<yy)
    al1<-max(al1,max(P_Y1-P_Y0,0))
  }
  
  al2<-0
  d1<-1
  d2<-2
  for(kk in 1:100){
    yy<-runif(1,0,2)
    #P_Y0<-mean(D0u<yy)
    P_Y0<-mean(D1u<yy)
    P_Y1<-mean(D2u<yy)
    al2<-max(al2,max(P_Y1-P_Y0,0))
  }
  
  R_l[boot]<-max(al1+al2-1,0)
  
  
  au1<-0
  d1<-0
  d2<-1
  for(kk in 1:100){
    yy<-runif(1,0,2)
    P_Y0<-mean(D0u<yy)
    P_Y1<-mean(D1u<yy)
    au1<-max(au1,max(P_Y0-P_Y1,0))
  }
  
  au2<-0
  d1<-1
  d2<-2
  for(kk in 1:100){
    yy<-runif(1,0,2)
    P_Y0<-mean(D0u<yy)
    #P_Y0<-mean(D1u<yy)
    P_Y1<-mean(D2u<yy)
    au2<-max(au2,max(P_Y0-P_Y1,0))
  }
  
  R_u[boot]<-min(1-au1,1-au2)
  
# a_u<-0
#  for(d1 in 0:2){
#    for(d2 in 0:2){
 #     for(d3 in 0:2){
#        if(d1==d2){c<-0}
#        else if(d2==d3){c<-0}
  #      else if(d1==0&&d2==1&&d3==2){c<-0}
 #       else{
##          for(kk in 1:100){
 #           c<-0
 #           yy<-runif(2,0,2)
 #           y_1<-max(yy)
 #           y_2<-min(yy)
   #         P_Y10<-mean(D0u>y_1)
 #           P_Y21<-mean(D1u>y_2)
 #           P_Y11<-mean(D2u>y_1)
 #           P_Y22<-mean(D2u>y_2)
  #          c<-max(c,max(P_Y10+P_Y21-P_Y11-P_Y22-1,0))
  #        }
 #         a_u<-a_u+c
 #       }
#      }
 #   }
#  }
#  R_u[boot]<-1-a_u
  
  
}



mean(R)
quantile(R,0.025)
quantile(R,0.975)

mean(R_u)
quantile(R_u,0.025)
quantile(R_u,0.975)

mean(R_l)
quantile(R_l,0.025)
quantile(R_l,0.975)

