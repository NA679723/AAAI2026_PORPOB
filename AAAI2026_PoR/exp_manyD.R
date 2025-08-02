N2<-100000
X<-sample(c(0,1,2,3,4),N2,replace=TRUE)
U<-runif(N2,-1,1)
#U2<-runif(N2,-0.2,0.2)
#Y<--(X-4)*U

K<-3


Y<-matrix(0,N2,K)
for(k in 1:K){
  #Y[,k]<--(k-K-1)*U
  Y[,k]<--1*(1*k-0)*U
}

#Y0<--4*U
#Y1<--3*U
#Y2<--2*U
#Y3<--1*U
#Y4<--0*U


k<-0
for(i in 1:N2){
  
  a<-1
  for(j in 1:(K-1)){
  a<-a*as.numeric(Y[i,j]>Y[i,(j+1)])
  }
  
  k<-k+a
}

error1<-k/N2


k<-0
for(i in 1:N2){
  
  a<-1
  for(j in 1:(K-1)){
    a<-a*as.numeric(Y[i,1]>Y[i,(j+1)])
  }
  
  k<-k+a
}

error2<-k/N2

#N<-1000
Nk<-30
Sim<-100
R<-numeric(Sim)
R2<-numeric(Sim)

for(sim in 1:Sim){
  
  #X<-sample(1:K,N,replace=TRUE)
  X<-rep(1:K, each = Nk)
  #X<-sample(c(0,1,2,3,4),N,replace=TRUE)
  U<-runif(length(X),-1,1)
  U2<-runif(length(X),-0.2,0.2)
  #Y<--(X-K-1)*U
  Y<--1*(1*X-0)*U
#  Y<--1.5*(X-4)*(1+U2)+U
  
  Na<-numeric(K)
  for(j in 1:K){
    Na[j]<-length(subset(Y,X==j))
  }
  #N0<-length(subset(Y,X==0))
  #N1<-length(subset(Y,X==1))
  #N2<-length(subset(Y,X==2))
  #  N3<-length(subset(Y,X==3))
  # N4<-length(subset(Y,X==4))
  
  
  D<-matrix(0,Na[1],K)
  for(j in 1:K){
  for(i in 1:Na[1]){
    D[i,j]<-sort(subset(Y,X==j))[floor(Na[j]*((i-1)/Na[1]))+1]
  }
  }    
  
  k<-0
  k2<-0
  for(i in 1:Na[1]){
    
    
    a<-1
    for(j in 1:(K-1)){
      a<-a*as.numeric(D[i,j]>D[i,(j+1)])
    }
    
    k<-k+a
    
    b<-1
    for(j in 1:(K-1)){
      b<-b*as.numeric(D[i,1]>D[i,(j+1)])
    }
    
    k2<-k2+b
  }
  
  R[sim]<-abs(error1-k/Na[1])
  
  R2[sim]<-abs(error2-k2/Na[1])
  
  
}



quantile(R,0.025)
mean(R)
quantile(R,0.975)

median(R)



quantile(R2,0.025)
mean(R2)
quantile(R2,0.975)
