N2<-1000000
#X<-sample(c(0,1,2,3,4),N2,replace=TRUE)
X<-sample(c(0,1,2),N2,replace=TRUE)
U<-runif(N2,-1,1)
Y<--(X-4)*U

U<-runif(N2,-1,1)
U2<-runif(N2,-0.2,0.2)
#Y<--(X-4)*U
Y<--1.5*(X-4)*(1+U2)+U

Y0<--1.5*(0-4)*(1+U2)+U
Y1<--1.5*(1-4)*(1+U2)+U
Y2<--1.5*(2-4)*(1+U2)+U
Y3<--1.5*(3-4)*(1+U2)+U
Y4<--1.5*(4-4)*(1+U2)+U

k<-0
for(i in 1:N2){
  #k<-k+as.numeric(Y0[i]>Y1[i]&&Y1[i]>Y2[i]&&Y2[i]>Y3[i]&&Y3[i]>Y4[i])
  k<-k+as.numeric(Y0[i]>Y1[i]&&Y1[i]>Y2[i])
  #k<-k+as.numeric(Y0[i]>Y1[i]&&Y1[i]>Y2[i])+as.numeric(Y0[i]>Y2[i]&&Y2[i]>Y1[i])
}
k/N2

#N<-1000
Nk<-3000
Sim<-100
R_l<-numeric(Sim)
R_u<-numeric(Sim)
R<-numeric(Sim)

for(sim in 1:Sim){
  
  X<-c(rep(0,Nk),rep(1,Nk),rep(2,Nk))
  U<-runif(3*Nk,-1,1)
  U2<-runif(3*Nk,-1,1)
  #X<-sample(c(0,1,2,3,4),N,replace=TRUE)
  #U<-runif(N,-0.5,1)
  #U2<-runif(N,-0.2,0.2)
  #Y<--(X-4)*U
  Y<--1*(X-0)*(0+U2)+U
  
  
  
  N0<-length(subset(Y,X==0))
  N1<-length(subset(Y,X==1))
  N2<-length(subset(Y,X==2))
  #  N3<-length(subset(Y,X==3))
  # N4<-length(subset(Y,X==4))
  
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
  
  a<-0
  for(i in 1:N0){
    #a<-a+as.numeric(D0[i]>D1[i]&&D1[i]>D2[i]&&D2[i]>D3[i]&&D3[i]>D4[i])
    #a<-a+as.numeric(D0[i]>D1[i]&&D1[i]>D2[i])
    a<-a+as.numeric(D0[i]>D1[i]&&D1[i]>D2[i])+as.numeric(D0[i]>D2[i]&&D2[i]>D1[i])
  }
  
  R[sim]<-a/N0
  
  
  
  al1<-0
  d1<-0
  d2<-1
  for(kk in 1:100){
    yy<-runif(1,1,8)
    P_Y0<-mean(subset(Y<yy,X==0))
    P_Y1<-mean(subset(Y<yy,X==d2))
    al1<-max(al1,max(P_Y1-P_Y0,0))
  }
  
  al2<-0
  d1<-1
  d2<-2
  for(kk in 1:100){
    yy<-runif(1,1,8)
    P_Y0<-mean(subset(Y<yy,X==0))
    P_Y1<-mean(subset(Y<yy,X==d2))
    al2<-max(al2,max(P_Y1-P_Y0,0))
  }
  
  R_l[sim]<-max(al1+al2-1,0)
  
  
  au1<-0
  d1<-0
  d2<-1
  for(kk in 1:100){
    yy<-runif(1,1,8)
    P_Y0<-mean(subset(Y<yy,X==0))
    P_Y1<-mean(subset(Y<yy,X==d2))
    au1<-max(au1,max(P_Y0-P_Y1,0))
  }
  
  au2<-0
  d1<-1
  d2<-2
  for(kk in 1:100){
    yy<-runif(1,1,8)
    P_Y0<-mean(subset(Y<yy,X==0))
    P_Y1<-mean(subset(Y<yy,X==d2))
    au2<-max(au2,max(P_Y0-P_Y1,0))
  }
  
  R_u[sim]<-min(1-au1,1-au2)
  
  
  
  #al<-0
  #d1<-0
  #d2<-1
  #d3<-2
  #for(kk in 1:100){
    #yy<-runif(2,-4,4)
  #  yy<-runif(2,1,8)
    #yy<-runif(2,9,20)
  #  y_1<-max(yy)
   # y_2<-min(yy)
  #  P_Y10<-mean(subset(Y>y_1,X==d1))
  #  P_Y20<-mean(subset(Y>y_2,X==d1))
  #  P_Y11<-mean(subset(Y>y_1,X==d2))
  #  P_Y22<-mean(subset(Y>y_2,X==d3))
  #  al<-max(a_l,max(P_Y10+P_Y21-P_Y11-P_Y22-1,0))
  #}
  
  
  
  #a_l<-0
  #d1<-0
  #d2<-1
  #d3<-2
  #for(kk in 1:100){
    #yy<-runif(2,-4,4)
  #  yy<-runif(2,1,8)
    #yy<-runif(2,9,20)
  #  y_1<-max(yy)
  #  y_2<-min(yy)
  #  P_Y10<-mean(subset(Y>y_1,X==d1))
  #  P_Y21<-mean(subset(Y>y_2,X==d2))
  #  P_Y11<-mean(subset(Y>y_1,X==d2))
  #  P_Y22<-mean(subset(Y>y_2,X==d3))
  #  a_l<-max(a_l,max(P_Y10+P_Y21-P_Y11-P_Y22-1,0))
  #}
  #R_l[sim]<-al
  
  
  
  #a_l2<-0
  #d1<-0
  #d2<-2
  #d3<-1
  #for(kk in 1:100){
    #yy<-runif(2,-4,4)
  #  yy<-runif(2,1,8)
    #yy<-runif(2,9,20)
  #  y_1<-max(yy)
  #  y_2<-min(yy)
  #  P_Y10<-mean(subset(Y>y_1,X==d1))
  #  P_Y21<-mean(subset(Y>y_2,X==d2))
  #  P_Y11<-mean(subset(Y>y_1,X==d2))
  #  P_Y22<-mean(subset(Y>y_2,X==d3))
  #  a_l2<-max(a_l2,max(P_Y10+P_Y21-P_Y11-P_Y22-1,0))
  #}
  
  #R_l[sim]<-a_l+a_l2
  
  
  #a_u<-0
  #d1<-0
  #d2<-1
  #d3<-2
  #for(d1 in 0:2){
  #  for(d2 in 0:2){
  #    for(d3 in 0:2){
  #      if(d1==d2){c<-0}
  #      else if(d2==d3){c<-0}
  #      else if(d1==0&&d2==1&&d3==2){c<-0}
  #      else{
  #        for(kk in 1:100){
  #          c<-0
            #yy<-runif(2,-4,4)
  #          yy<-runif(2,1,8)
            #yy<-runif(2,9,20)
  #          y_1<-max(yy)
  #          y_2<-min(yy)
  #          P_Y10<-mean(subset(Y>y_1,X==d1))
  #          P_Y21<-mean(subset(Y>y_2,X==d2))
  #          P_Y11<-mean(subset(Y>y_1,X==d2))
  #          P_Y22<-mean(subset(Y>y_2,X==d3))
  #          c<-max(c,max(P_Y10+P_Y21-P_Y11-P_Y22-1,0))
  #        }
   #       a_u<-a_u+c
  #      }
  #    }
  #  }
  #}
  
  
 # a_u2<-0
 # d1<-0
 # d2<-2
#  d3<-1
 # for(d1 in 0:2){
 #   for(d2 in 0:2){
#      for(d3 in 0:2){
#        if(d1==d2){c<-0}
#        else if(d2==d3){c<-0}
#        else if(d1==0&&d2==1&&d3==2){c<-0}
#        else{
#          for(kk in 1:100){
#            c<-0
            #yy<-runif(2,-4,4)
#            yy<-runif(2,1,8)
            #yy<-runif(2,9,20)
#            y_1<-max(yy)
 #           y_2<-min(yy)
#            P_Y10<-mean(subset(Y>y_1,X==d1))
 #           P_Y21<-mean(subset(Y>y_2,X==d2))
  #          P_Y11<-mean(subset(Y>y_1,X==d2))
  #          P_Y22<-mean(subset(Y>y_2,X==d3))
   #         c<-max(c,max(P_Y10+P_Y21-P_Y11-P_Y22-1,0))
  #        }
   #       a_u2<-a_u2+c
  #      }
   #   }
  #  }
  #}
  
  
#  au1<-0
#  d1<-1
#  d2<-0
 # d3<-2
#  for(kk in 1:100){
    #yy<-runif(2,-4,4)
#    yy<-runif(2,1,8)
    #yy<-runif(2,9,20)
 #   y_1<-max(yy)
 #   y_2<-min(yy)
 #   P_Y10<-mean(subset(Y>y_1,X==d1))
 #   P_Y20<-mean(subset(Y>y_2,X==d1))
 #   P_Y11<-mean(subset(Y>y_1,X==d2))
  #  P_Y22<-mean(subset(Y>y_2,X==d3))
 #   au1<-max(a_l,max(P_Y10+P_Y21-P_Y11-P_Y22-1,0))
  #}
  
#  au2<-0
#  d1<-2
#  d2<-0
#  d3<-1
#  for(kk in 1:100){
    #yy<-runif(2,-4,4)
#    yy<-runif(2,1,8)
    #yy<-runif(2,9,20)
#    y_1<-max(yy)
#    y_2<-min(yy)
#    P_Y10<-mean(subset(Y>y_1,X==d1))
#    P_Y20<-mean(subset(Y>y_2,X==d1))
 #   P_Y11<-mean(subset(Y>y_1,X==d2))
 #   P_Y22<-mean(subset(Y>y_2,X==d3))
 #   au2<-max(a_l,max(P_Y10+P_Y21-P_Y11-P_Y22-1,0))
 # }
 # 
 # R_u[sim]<-1-au1+au2
  
  
}



quantile(R,0.025)
mean(R)
quantile(R,0.975)

median(R)




quantile(R_l,0.025)
mean(R_l)
quantile(R_l,0.975)

median(R_l)



quantile(R_u,0.025)
mean(R_u)
quantile(R_u,0.975)

median(R_u)


