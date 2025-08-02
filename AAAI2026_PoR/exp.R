N2<-1000000
X<-sample(c(0,1,2,3,4),N2,replace=TRUE)
U<-runif(N2,-0.5,1)
Y<--(X-4)*U

Y0<-4*U
Y1<-3*U
Y2<-2*U
Y3<-1*U
Y4<-0*U

k<-0
for(i in 1:N2){
  #k<-k+as.numeric(Y0[i]>Y1[i]&&Y1[i]>Y2[i]&&Y2[i]>Y3[i]&&Y3[i]>Y4[i])
  k<-k+as.numeric(Y0[i]>Y1[i]&&Y1[i]>Y2[i])
  #k<-k+as.numeric(Y0[i]>Y1[i]&&Y1[i]>Y2[i])+as.numeric(Y0[i]>Y2[i]&&Y2[i]>Y1[i])
}
k/N2


#N<-1000
Nk<-30
Sim<-100
R<-numeric(Sim)

for(sim in 1:Sim){
  
  
  #X<-sample(c(0,1,2,3,4),N,replace=TRUE)
  #X<-sample(c(0,1,2),N,replace=TRUE)
  X<-c(rep(0,Nk),rep(1,Nk),rep(2,Nk))
  U<-runif(3*Nk,-0.5,1)
  Y<--(X-4)*U

  
  N0<-length(subset(Y,X==0))
  N1<-length(subset(Y,X==1))
  N2<-length(subset(Y,X==2))
  N3<-length(subset(Y,X==3))
  N4<-length(subset(Y,X==4))
  
  
  D0<-numeric(N0)
  for(i in 1:N0){
    D0[i]<-sort(subset(Y,X==0))[i]
  }
  D1<-numeric(N0)
  for(i in 1:N0){
    D1[i]<-sort(subset(Y,X==1))[floor(N1*((i-1)/N0))+1]
  }
  D2<-numeric(N0)
  for(i in 1:N0){
    D2[i]<-sort(subset(Y,X==2))[floor(N2*((i-1)/N0))+1]
  }
  #D3<-numeric(N0)
  #for(i in 1:N0){
  #  D3[i]<-sort(subset(Y,X==3))[floor(N3*((i-1)/N0))+1]
  #}
  #D4<-numeric(N0)
  #for(i in 1:N0){
  #  D4[i]<-sort(subset(Y,X==4))[floor(N4*((i-1)/N0))+1]
  #}
  
  a<-0
  for(i in 1:N0){
    #a<-a+as.numeric(D0[i]>D1[i]&&D1[i]>D2[i]&&D2[i]>D3[i]&&D3[i]>D4[i])
    #a<-a+as.numeric(D0[i]>D1[i]&&D1[i]>D2[i])
    #a<-a+as.numeric(D0[i]>D1[i]&&D1[i]>D2[i])+as.numeric(D0[i]>D2[i]&&D2[i]>D1[i])
    a<-a+as.numeric(D0[i]>D1[i]&&D0[i]>D2[i])
  }
  
  R[sim]<-a/N0
  
  #R[sim]<-mean(subset(Y,X==0))
  
}

quantile(R,0.025)
mean(R)
quantile(R,0.975)

median(R)


