#!/usr/bin/Rscript

#sets global var radius used by other functions
getRadius<-function(lat){
  assign("rad",6371*cos(lat),envir=.GlobalEnv)
  return(6371*cos(lat))
}

#flat
#for testing
euclideanDist<-function(x1,x2,y1,y2){
  return(sqrt((x1-x2)^2+(y1-y2)^2))
}

#most accurate, but slowest
haversineDist<-function(x1,y1,x2,y2){
  dLon=x2-x1
  dLat=y2-y1
  a=sin(dLat/2)^2+cos(y1)*cos(y2)*sin(dLon/2)^2
  b=2*atan2(sqrt(a),sqrt(1-a))
  return(rad*b)
}


#fastest/least accurate
euclidProjection<-function(x1,y1,x2,y2){
  return(rad*sqrt((x1-x2)^2+(y1-y2)^2))
}


#normal binary search
bs<-function(arr,val){
  a=1
  b=length(v)
  m=0
  while(a<=b && m<=length(v)){
    m=floor((a+b)/2)
    if(v[m]==val)return(m)
    if(v[m]>val){
      b=m-1
    }else{
      a=m+1
    }
  }
  return(-1)
}


#midpoint on great circle path
midPoint<-function(x1,y1,x2,y2){
  bx=cos(y2)*cos(x2-x1)
  by=cos(y2)*sin(x2-x1)
  yAv=atan2(sin(y1)+sin(y2),sqrt((cos(y1)+bx)^2+by^2))
  xAv=x1+atan2(by,cos(y1)+bx)
  mp=NULL
  mp$x=xAv
  mp$y=yAv
  return(mp)
}

#expects long and lat in radians
getAcres<-function(x2,y2,d){
  ch=chull(x2,y2)
  x=x2[ch]
  y=y2[ch]
  sum=0
  j=length(x)
  wall=min(x)
  for(i in 1:length(x)){
    mp=midPoint(x[j],y[j],x[i],y[i])
    avX=mp$x
    avY=mp$y
    h=d(avX,y[j],avX,y[i])
    w=d(wall,avY,avX,avY)
    if(y[j]<y[i]){
      #print(paste("-",h,w))
      sum=sum-h*w
    }else{
      #print(paste("+",h,w))
      sum=sum+h*w
    }
    j=i
  }
  return(sum*247.105)
}


#returns the closest member in v to val if val is absent
getClosestVal<-function(v,val){ 
  if(length(v)==0){
    return(0)
  }
  if(val<=v[1])
    return(1)
  if(val>=v[length(v)])
    return(length(v))
  
  a=1
  b=length(v)
  m=0
  while(a<=b && m<=length(v)){
    m=floor((a+b)/2)
    if(v[m]==val)return(m)
    if(v[m]>val){
      b=m-1
    }else{
      a=m+1
    }
  }
  c=m
  if(v[m]-val>0 && m>1){#check under
    if(abs(v[m-1]-val)<=abs(v[m]-val)){
      return(m-1)
    }
  }else if(m<length(v)-1){#check over
    if(abs(v[m+1]-val)<abs(v[m]-val)){
      return(m+1)
    }
  }
  return(m)
}


removeDupes<-function(points){
  ord=order(points$x)
  x=points$x[ord]
  y=points$y[ord]
  
  curX=124124124
  curY=124123123

  r=0
  for(i in 1:length(points$x)){
    if(curX==x[i] && curY==y[i]){
      r=append(r,i)
    }else{
      curX=x[i]
      curY=y[i]
    }
  }
  print(paste('Removed',length(r),'duplicates'))
  points$x=x[-r]
  points$y=y[-r]
  return(points)
}

#returns first and last index of each value
#in a sorted array
#example: arr=[1,1,1,1,2,2,2,3,3,3,3,4]
#returns [1,4,5,7,8,11,12,12]
getValBounds<-function(arr){
  if(is.null(arr))
    return(NULL)
  val=arr[1];
  vals=1
  for(i in 1:length(arr)){
    if(!arr[i]==val){
      if(length(vals)>=1)
        vals=c(vals,i-1)
      vals=c(vals,i)
      val=arr[i]
    }
  }
  vals=c(vals,length(arr))
  return(vals)
}

#uses ray casting
#inconsistant on boundary cases
inside<-function(x,y,p){
  j=length(p$x)
  odd=FALSE
  for(i in 1:length(p$x)){
    if(p$y[i]<=y && p$y[j]>=y || p$y[j]<=y && p$y[i]>=y){
      if(p$x[i]+(y-p$y[i])/(p$y[j])*(p$x[j]-p$x[i])<x){
        odd=!odd
      }
    }
  }
  return(odd)
}

#slightly slower/more accurate
#used in merging leftover groups
insideHull<-function(x,y,p){
  x2=p$x
  y2=p$y
  ch=chull(p)
  x2=c(x2,x)
  y2=c(y2,y)
  ch2=chull(x2,y2)
  return(length(ch)==length(ch2) && 
          all(x2[ch]%in%x2[ch2] && 
          all(y2[ch]%in%y2[ch2])))
}



#attempt to cluster points by the number of neighbors
#that it has within a range(km)
neighborClusters<-function(points,range,count,dis){
  ord=order(points$x,points$y)
  x=points$x[ord]
  y=points$y[ord]
  counts=rep(1,length(x))
  rem=rep(TRUE,length(x)) 
  for(i in 1:(length(x))){#each point
    if(i%%1000==0)print(paste(i,"/",length(x)))
    j=i+1
    while(j<=length(x)){
      if(dis(x[i],y[i],x[j],y[i])>range){#outside of x+range
        break
      }
      
      if(counts[j] < count && dis(x[i],y[i],x[j],y[j])<=range){
        counts[i]=counts[i]+1
        counts[j]=counts[j]+1
        if(counts[i]>=count)
          rem[i]=FALSE
        if(counts[j]>=count)
          rem[j]=FALSE
         
      }
      j=j+1
    }
  }
#print('removing ',sum(rem),'points')
  print(sum(rem))
  x=x[!rem]
  y=y[!rem]
  
  p$x=x
  p$y=y
  return(p)
}

#used for comparing fastcluster vs slow cluster
clusterComparisonTest<-function(numTests){
  for(i in 1:numTests){
    t=tt=NULL
    t$x=sample(1:100,100,replace=TRUE)
    t$y=sample(1:100,100,replace=TRUE)
    
    t=fastLinkClusters(t,10,d)
    tt=linkClusters(t,10,d)
    if(!all(t$gR==tt$gR)){
      print("inconsistant results")
      vis(t)
      vis(tt)
      print("")
      print(t$g)
      print(tt$g)
      return()
    }
  }
  print("results show correctness")
}


fastLinkClusters<-function(points,thresh,dis){
  ord=order(points$x,points$y)
  x=points$x[ord]
  y=points$y[ord]
  
  xValBounds=getValBounds(x) 
  groups=1:length(x)
  groupRep=1:length(x)
  
  curX=x[1]                     #
  startIndex=1
  offSet=0
  off=0

  for(i in 1:(length(x))){
    if(i%%1000==0)print(paste(i,"/",length(x)))
    s=e=0
    toMerge=numeric()
   
    if(curX!=x[i]){
      curX=x[i]
      startIndex=startIndex+2 
    }else{
      #advance current x lower bound in xValBounds
      xValBounds[startIndex]=xValBounds[startIndex]+1
    }
           
    endIndex=startIndex+1
    while(endIndex<=length(xValBounds) && 
        dis(x[i],y[i],x[xValBounds[endIndex]],y[i])<=thresh){#finds
      endIndex=endIndex+2
    }
    
    if(!dis(x[i],y[i],x[xValBounds[endIndex]],y[i])<=thresh)
      endIndex=endIndex-2

    s=xValBounds[startIndex]
    e=xValBounds[endIndex]

    
    j=startIndex
    while(j<=endIndex-1){     
      offSet=xValBounds[j]-1
 
     if(xValBounds[j]==xValBounds[j+1] && j!=length(xValBounds)-1){
      j=j+2
     }
     x2=x[xValBounds[j]:xValBounds[j+1]]
     y2=y[xValBounds[j]:xValBounds[j+1]]

     midY=getClosestVal(y2,y[i])

     if(dis(x[i],y[i],x2[midY],y2[midY])<=thresh){
      top=midY
      while(top+1<=length(x2) && dis(x[i],y[i],x2[top+1],y2[top+1])<=thresh)
        top=top+1

      bot=midY
      while(bot-1>=1 && dis(x[i],y[i],x2[bot-1],y2[bot-1])<=thresh)
        bot=bot-1
 
      #cat("\tmerging (",x[i],',',y[i],') and (',x2[midY],', from: ',y2[bot],', to: ',y2[top],')\n',sep="")

      toAdd=offSet+bot:top
      newG=min(groupRep[groups[toAdd]],groupRep[groups[i]]) 
      groupRep[groups[i]]=groupRep[groups[toAdd]]=newG
      groups[toAdd]=groups[i]=newG    
     }

     j=j+2
    } 
 }
  #merge groups  
  for(i in length(groups):1){
    groups[i]=groupRep[groups[i]]
  }

  print("post merging")
  print(paste(length(unique(groups)),"groups"))
  p$g=groups
  p$gR=groupRep
  p$x=x
  p$y=y
  return(p)
}



linkClusters<-function(points,thresh,dis){
  #sort points by x,y
  ord=order(points$x,points$y)
  x=points$x[ord]
  y=points$y[ord]
  groups=1:length(x)
  groupRep=1:length(x)
  mergeS=mergeL=NULL
  m=0
  g=1
  maxL=-1
  numComp=0
  numDist = 0
  same=1
  
  for(i in 1:(length(x))){#each point
    if(i%%1000==0)print(paste(i,"/",length(x)))
    
    j=i+1
    while(j<=length(x)){
      if(dis(x[i],y[i],x[j],y[i])>thresh){
        break
      }
   
      if(groupRep[groups[i]]!= groupRep[groups[j]] && dis(x[i],y[i],x[j],y[j])<=thresh){
        #merge groups
        if(groupRep[groups[i]] < groupRep[groups[j]]){ 
           #two initialized groups. rep must change
           groupRep[groups[j]]=groupRep[groups[i]]
           groups[j]=groupRep[groups[i]]
        }else if(groupRep[groups[i]] > groupRep[groups[j]]){
          groupRep[groups[i]]=groupRep[groups[j]]
          groups[i]=groupRep[groups[j]]
        } 
      }

      j=j+1
    }
  }

  #merge groups  
  for(i in length(groups):1){
    groups[i]=groupRep[groups[i]]
  }
  print("post merging")
  
  print(paste(length(unique(groups)),"groups"))
  p$g=groups
  p$gR=groupRep
  p$x=x
  p$y=y
  return(p)
}


remSmallGroups<-function(p,thresh){
  groups=p$g
  ord=NULL
  if(!is.null(groups)){
    ord=order(-groups)
  }else{
    ord=order(p$x)
  }
  groups=groups[ord]
  p$x=p$x[ord]
  p$y=p$y[ord]
  i=j=1
  rem=NULL
  while(i<=length(p$x)){
    count=1
    while(j<=length(p$x) && groups[j]==groups[i]){
      count=count+1
      j=j+1
    }
    if(count<thresh){
      rem=c(rem,i:j-1)
    }
    i=j
  }
  if(is.null(rem))return(p)
  p$x=p$x[-rem]
  p$y=p$y[-rem]
  p$g=groups[-rem]
  return(p)
}

plotFieldGroups<-function(p,bounds){
  ord=order(p$gR)
  groups=p$gR[ord]
  p$x=p$x[ord]
  p$y=p$y[ord]
  g=groups[1]
  s=1
  e=1
  for(i in 1:length(unique(groups))){
    g=unique(groups)[i]
    while(e<length(groups) && g==groups[e]){
      e=e+1
    }
    if(e-s>40){
      minX=min(p$x[s:(e-1)])
      maxX=max(p$x[s:(e-1)])
      minY=min(p$y[s:(e-1)])
      w=d2(minX,minY,maxX,minY)
      dev.new()
      plot(p$x[s:(e-1)]*180/pi,p$y[s:(e-1)]*180/pi,
          col=c("blue","red","black","cyan","orange","green")[(i%%6)+1],
          main=paste(field,w),xlab="Longitude",ylab="Latitude")
    }
    s=e
  }
}



vis<-function(p){
  colors=c("blue","red","black","orange","green",
            "blueviolet")
  dev.new()
  plot(p$x*180/pi,p$y*180/pi,col=colors[(p$g%%6)+1],
       main=paste(length(unique(p$g)),"groups"),
       xlab="Longitude",ylab="Latitude")

}


cluster<-function(p){
  p=removeDupes(p)
  assign("rad",getRadius((min(p$y)+max(p$y))/2),envir=.GlobalEnv)
  print(paste("rad=",rad,sep=""))
  p=linkClusters(p,.0062,haversineDist)
  
  p=remSmallGroups(p,100)#50,20
  p=remSkinnyGroups(p,.03,haversineDist) 

  vis(p)
}
cluster(p1)
cluster(p2)
cluster(p3)
cluster(p4)
cluster(p5)
cluster(p6)

