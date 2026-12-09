
#QUE COSAS FALTAN?

# 1) backtesting --> LISTA 
# 2) get_trade   --> LISTA
# 3) get_performance --> LISTA 
# 4) get_account  --> LISTA 
# 5) get_portfolio --> LISTA
# 6) get_drawdown --> LISTA 
# 7) signal --> LISTA
# 8) strategy --> LISTA
# 9) indicators --> LISTA 
# 10) ml_base --> LISTA
# 11) ml_performance ml --> LISTA

#vamos por las pruebas!!!

setClass('bkt', representation('list'))

setMethod('show','bkt',function(object){
  cat('\n')  
  cat(object$name,':\n')
  cat('\n')    
  cat('-------------------','\n')
  cat('Backtesting Result','\n')
  cat('-------------------','\n')
  cat('init date:', as.character(object$account[1,1]),'\n')
  cat('final date:', as.character(object$account[nrow(object$account),1]),'\n','\n')
  cat('init equity:', object$account[1,2],'\n')
  cat('final equity:', object$account[nrow(object$account),ncol(object$account)],'\n','\n')
})

setMethod('summary','bkt',function(object){
  cat('\n')  
  cat(object$name,':\n')
  cat('\n')  
  cat('-------------------','\n')
  cat('Backtesting Result','\n')
  cat('-------------------','\n')
  cat('init date:', as.character(object$account[1,1]),'\n')
  cat('final date:', as.character(object$account[nrow(object$account),1]),'\n')
  ans=object$account
  dat=ans[,(pmatch('ret.',substring(colnames(ans),1,4))-3):(ncol(ans)-1)]
  dat=data.frame(c(init.eq=ans[1,2],colSums(dat),end.eq=tail(ans[,ncol(ans)],1)))
  colnames(dat)=''
  print(dat)  
  cat('\n')
  cat('-------------------','\n')
  cat('   Performance     ','\n')
  cat('-------------------','\n')  
  equity=100*(tail(cumprod((object$account$end.eq)/(object$account$ini.eq)),1)^(252/nrow(object$account))-1)
  equity.sd=100*sd((object$account$end.eq)/(object$account$ini.eq)-1)*sqrt(252)
  cat('Annualized Return:', paste(round(equity,2),'%',sep=''),'\n')
  cat('Annualized Std Dev:', paste(round(equity.sd,2),'%',sep=''),'\n','\n')  
  
})

setMethod('plot',signature(x='bkt',y = "missing"),function(x,col=1,ylim=NULL){
  plot(as.Date(x$account$date),(x$account$end.eq/x$account[1,2]-1),type='l',xlab='',ylab='',main =paste('Annualized Return ',round(100*(tail(cumprod((x$account$end.eq)/(x$account$ini.eq)),1)^(252/nrow(x$account))-1),2),'%',sep=''),col=col,ylim=ylim)
  grid()
  abline(h=0)
})

setMethod('lines',signature(x='bkt'),function(x,col=1){
  lines(as.Date(x$account$date),(x$account$end.eq/x$account[1,2]-1),col=col)
})
  
#######################################
# FUNCION BACKTESTING

backtesting=function(strategy,initEq=10000,interest=0,transaction.fee=0,advisory.fee=0,max.position,initDate,endDate,name,trace=TRUE){
  
  if (!inherits(strategy,'stg')) {
    stop("object strategy must be class 'stg' ", call. = FALSE)
  }
  
  price=strategy$price
  position=strategy$position
  
  if (missing(max.position)){
    max.position=rep(1,ncol(price))/ncol(price)
  }
  
  if (!is.numeric(max.position)) {
    stop("max.position must be numeric ", call. = FALSE)
  }  
  
  if (length(max.position)>ncol(price)){
    warning(paste0("max.position has ", length(max.position), " weights but the strategy has ",
                   ncol(price), " assets; only the first ", ncol(price), " are used"), call. = FALSE)
    max.position=max.position[1:ncol(price)]
  }
  if (length(max.position)<ncol(price)){
    warning(paste0("max.position has ", length(max.position), " weights but the strategy has ",
                   ncol(price), " assets; weight 0 is used for: ",
                   paste(colnames(price)[-(1:length(max.position))], collapse=", ")), call. = FALSE)
    max.position=c(max.position,rep(0,ncol(price)-length(max.position)))
  }
  
  if (missing(initDate)){
    initDate=head(time(price),1)
  }
  if (missing(endDate)){
    endDate=tail(time(price),1)
  }
  if (missing(position)){
    position=xts(matrix(1,nrow=nrow(price),ncol=ncol(price)), order.by = time(price))
  }

  if (missing(name)){
    name='Portfolio'
  }
  
  if (sum(max.position)>1){
    max.position=max.position/sum(max.position)
  }
  
  if (!is.numeric(initEq)) {
    stop("initEq must be numeric, the default value was used ", call. = FALSE)
    initEq=10000
  }
  
  if (!is.numeric(interest)) {
    warning("interest must be numeric, the default value was used ", call. = FALSE)
    interest=0
  }
  
  if (!is.numeric(transaction.fee)) {
    warning("transaction.fee must be numeric, the default value was used ", call. = FALSE)
    transaction.fee=0
  }
  
  if (!is.numeric(advisory.fee)) {
    warning("advisory.fee must be numeric, the default value was used", call. = FALSE)
    advisory.fee=0
  }
  
  price=price[paste(initDate,endDate,sep="/"),max.position>0]      
  position=position[paste(initDate,endDate,sep="/"),max.position>0]
  
  if (anyNA(price) || anyNA(position)) {
    stop("prices or positions have missing values", call. = FALSE)}
  
  max.position=max.position[max.position>0]
  
  symbol=colnames(price)
  colnames(position)=symbol
  
  account=data.frame()  
  portfolio=data.frame()
  oper=data.frame(date=character(), symbol=character(), qty=numeric(), price=numeric())
  
  initDate=as.character(index(price)[1])
  account[1,1]=initDate
  portfolio[1,1]=initDate
  account[1,2]=initEq
  
  for (i in 1:length(symbol)){
    account[1,ncol(account)+1]=ifelse(as.numeric(position[1,i])==1,floor(max.position[i]*initEq/(as.numeric(price[1,i])*(1+transaction.fee))),
                                      ifelse(as.numeric(position[1,i])==-1,-floor(max.position[i]*initEq/(as.numeric(price[1,i])*(1+transaction.fee))),0))       
    portfolio[1,ncol(portfolio)+1]=account[1,ncol(account)]*as.numeric(price[1,i])
    
    if(as.numeric(position[1,i])!=0){
      oper[nrow(oper)+1,1]=initDate
      oper[nrow(oper),2]=symbol[i]
      oper[nrow(oper),3]=account[1,ncol(account)]
      oper[nrow(oper),4]=as.numeric(price[1,i])
      if(trace==TRUE){
        cat('\n')
        #cat(paste(oper[nrow(oper),],sep=' '))
        cat(paste(cbind(as.character(oper[nrow(oper),1]),oper[nrow(oper),-1]),sep=' '))
        cat('\n')
      } } else {
        if(trace==TRUE){ 
          cat('.') }}
  }
  
  
  
  account[1,ncol(account)+1]=account[1,2]-sum(account[,-c(1:2)]*as.vector(price[1,]))-sum(abs(account[,-c(1:2)])*as.vector(price[1,]))*transaction.fee
  portfolio[1,ncol(portfolio)+1]=account[1,ncol(account)]
  account[1,ncol(account)+1]=-sum(abs(account[,-c(1:2,ncol(account))])*as.vector(price[1,]))*transaction.fee
  
  account[1,ncol(account)+1:(2+length(symbol))]=0
  
  account[1,ncol(account)+1]=sum(account[1,2+(1:length(symbol))]*as.vector(price[1,]))+account[1,2+length(symbol)+1]
  portfolio[1,ncol(portfolio)+1]=account[1,ncol(account)]
  
  for(i in 2:length(index(price))){    #
    
    account[i,1]=as.character(index(price)[i])
    portfolio[i,1]=as.character(index(price)[i])
    
    account[i,2]=account[i-1,ncol(account)]
    
    account[i,(2+length(symbol)+3)]=account[i-1,(2+length(symbol)+1)]*((1+interest)^((as.numeric(as.Date(account[i,1], format="%Y-%m-%d")-as.Date(account[i-1,1], format="%Y-%m-%d")))/365)-1)
    account[i,(2+length(symbol)+4)]=-account[i,2]*((1+advisory.fee)^((as.numeric(as.Date(account[i,1], format="%Y-%m-%d")-as.Date(account[i-1,1], format="%Y-%m-%d")))/365)-1)
    
    for (j in 1:length(symbol)){
      
      account[i,2+j]= ifelse(as.numeric(position[i,j])==as.numeric(position[i-1,j]),account[i-1,2+j],
                             ifelse(as.numeric(position[i,j])==1,floor(max.position[j]*  account[i,2]/(as.numeric(price[i,j])*(1+transaction.fee))),       
                                    ifelse(as.numeric(position[i,j])==-1,-floor(max.position[j]*  account[i,2]/(as.numeric(price[i,j])*(1+transaction.fee))),0)))
      portfolio[i,1+j]=account[i,2+j]*as.numeric(price[i,j])
      account[i,6+length(symbol)+j]=ifelse(account[i-1,2+j]==account[i,2+j],portfolio[i,1+j]-portfolio[i-1,1+j],account[i-1,2+j]*as.numeric(price[i,j])-portfolio[i-1,1+j])
      
      if(as.numeric(as.numeric(position[i,j]))!=as.numeric(position[i-1,j])){
        oper[nrow(oper)+1,1]=account[i,1]
        oper[nrow(oper),2]=symbol[j]
        oper[nrow(oper),3]=account[i,2+j]-account[i-1,2+j]
        oper[nrow(oper),4]=as.numeric(price[i,j])
        if(trace==TRUE){
          cat('\n')
          #cat(paste(oper[nrow(oper),],sep=' '))
          cat(paste(cbind(as.character(oper[nrow(oper),1]),oper[nrow(oper),-1]),sep=' '))
          cat('\n')
        } } else {
          if(trace==TRUE){ 
            cat('.') }}
    }
    account[i,(2+length(symbol)+2)]= -sum(abs(account[i-1,2+1:length(symbol)]-account[i,2+1:length(symbol)])*as.numeric(price[i,]))*transaction.fee
    account[i,ncol(account)]=sum(account[i,(3+length(symbol)+1):(ncol(account)-1)])+account[i,2]
    portfolio[i,ncol(portfolio)]=account[i,ncol(account)]
    portfolio[i,ncol(portfolio)-1]=portfolio[i,ncol(portfolio)]-sum(portfolio[i,(1:length(symbol))+1])
    account[i,(2+length(symbol)+1)]=portfolio[i,ncol(portfolio)-1]
    
  }
  if(trace) cat('\n')
  colnames(oper)=c('date','symbol','qty','price')
  colnames(account)=c('date','ini.eq',paste('nom',symbol,sep='.'),'cash','fees','interest','advisory.fee',paste('ret',symbol,sep='.'),'end.eq')
  colnames(portfolio)=c('date',symbol,'cash','end.eq')
  new('bkt',list(account=account,portfolio=portfolio,oper=oper,price=price,position=position,param=data.frame(initEq,interest,transaction.fee,advisory.fee,initDate,endDate),name=name))
}

get_trades=function(a,verbose=TRUE){
  
  if (!inherits(a,'bkt')) {
    stop("object a must be class 'bkt' ", call. = FALSE)
  }
  
  if (nrow(a$oper)==0) {
    warning("the backtest has no trades", call. = FALSE)
    return(invisible(list(trades=data.frame(), stat=NULL)))
  }
  
  symbol=unique(a$oper$symbol)
  trades=data.frame()
  stat=data.frame()
  
  d1=function(x,price){if(!is.na(x[,5])){min(price[paste(x[,1],x[,5],sep="/"),colnames(price)==x[,2]])}else{NA}}
  d2=function(x,price){if(!is.na(x[,5])){max(price[paste(x[,1],x[,5],sep="/"),colnames(price)==x[,2]])}else{NA}}  
  
  for (i in symbol) {
    oper=a$oper[a$oper$symbol==i,]
    oper[,ncol(oper)+1]=c(head(oper$date[2:(length(oper$date))],nrow(oper)-1),tail(a$account$date,1))
    oper[,ncol(oper)+1]=c(head(oper$price[2:(length(oper$price))],nrow(oper)-1),tail(a$price[,colnames(a$price)==i],1))
    oper[,ncol(oper)+1]=ifelse(oper$qty>0,'long','short')
    oper[,ncol(oper)+1]=cumsum(oper$qty)
    oper[,ncol(oper)+1]=oper[,8]*(oper[,6]-oper[,4])-abs(oper[,8])*(ifelse(oper[,5]== tail(a$account$date,1),0,oper[,6])+oper[,4])*a$param$transaction.fee
    oper[,ncol(oper)+1]=ifelse(oper[,9]>0,'positive','negative')
    oper[,ncol(oper)+1]=as.numeric(as.Date(oper[,5], format="%Y-%m-%d")-as.Date(oper[,1], format="%Y-%m-%d"))

    
    for (j in 1:nrow(oper)){
      oper[j,12]=d1(oper[j,],a$price)
      oper[j,13]=d2(oper[j,],a$price)
    }
    oper[,14]=ifelse(is.na(oper[,5]),NA,ifelse(oper[,7]=='long',(oper[,12]-oper[,4])/oper[,4],-(oper[,13]-oper[,4])/oper[,4]))
    oper[,15]=ifelse(is.na(oper[,5]),NA,ifelse(oper[,7]=='long',(oper[,13]-oper[,4])/oper[,4],-(oper[,12]-oper[,4])/oper[,4]))
    oper[,16]=ifelse(is.na(oper[,5]),NA,oper[,9]/(abs(oper[,8])*oper[,4]*(1+a$param$transaction.fee)))
    oper[,17]=ifelse(is.na(oper[,5]),NA,oper[,8]*(oper[,6]-oper[,4]))
    oper[,18]=ifelse(is.na(oper[,5]),NA,abs(oper[,8])*(ifelse(oper[,5]== tail(a$account$date,1),0,oper[,6])+oper[,4])*a$param$transaction.fee)
    oper=oper[oper[,8]!=0,]  
    trades=rbind(trades,oper)
  }
  trades=trades[,c(7,2,8,1,5,4,13,12,6,17,18,9,16,14,15,11,10)]
  colnames(trades)=c('type','symbol','qty','open.day','close.day','open.price','max.price','min.price','close.price','gross.result','fee','net.result','perform','mae','mfe','duration','result')
  
  oper=na.omit(trades)
  
  y_win=ifelse(oper$net.result>0,1,0)
  x_win=rle(y_win)
  y_loss=ifelse(oper$net.result<0,1,0)
  y_even=ifelse(oper$net.result==0,1,0)
  
  n=nrow(stat)+1
  stat[n,'Net_Profit']=sum(oper$net.result)
  stat[n,'Fee']=sum(oper$fee)  
  stat[n,'Gross_Profit']=sum(oper$gross.result)    
  stat[n,'Gross_Win']=sum(ifelse(oper$gross.result>0,oper$gross.result,0))  
  stat[n,'Gross_Loss']=sum(ifelse(oper$gross.result<0,oper$gross.result,0))   
  stat[n,'Gross_Profit_Factor']=round(ifelse(stat[n,'Gross_Loss']==0,100,-stat[n,'Gross_Win']/stat[n,'Gross_Loss']),2)     
  stat[n,'num_trades']=nrow(oper)
  stat[n,'prof_trades']=round(sum(y_win)/nrow(oper)*100,2)
  stat[n,'win_trades']=sum(y_win)
  stat[n,'loss_trades']=sum(y_loss)
  stat[n,'even_trades']=sum(y_even)
  stat[n,'max_consecutive_win_trades']=ifelse(length(x_win$lengths[x_win$values==1])==0,0,max(x_win$lengths[x_win$values==1]))
  stat[n,'max_consecutive_loss_trades']=ifelse(length(x_win$lengths[x_win$values==0])==0,0,max(x_win$lengths[x_win$values==0]))
  stat[n,'avg_trades_profit']=stat[n,'Net_Profit']/stat[n,'num_trades']
  stat[n,'avg_win_trades']=ifelse(stat[n,'win_trades']==0,0,sum(oper$net.result[oper$net.result>0])/stat[n,'win_trades'])
  stat[n,'avg_loss_trades']=ifelse(stat[n,'loss_trades']==0,0,sum(oper$net.result[oper$net.result<0])/stat[n,'loss_trades'])
  stat[n,'ratio_avg_win/loss_trade']=round(ifelse(stat[n,'avg_loss_trades']==0,100,-stat[n,'avg_win_trades']/stat[n,'avg_loss_trades']),2)
  stat[n,'mean_mae']=round(100*mean(oper$mae),2)
  stat[n,'mean_mfe']=round(100*mean(oper$mfe),2)
  stat[n,'mean_duration']=round(mean(oper$duration),1)
  
  symbol=unique(trades$symbol)
  
  for (j in symbol) {
    oper=na.omit(trades[trades$symbol==j,])
    
    y_win=ifelse(oper$net.result>0,1,0)
    x_win=rle(y_win)
    y_loss=ifelse(oper$net.result<0,1,0)
    y_even=ifelse(oper$net.result==0,1,0)
    
    n=nrow(stat)+1
    stat[n,'Net_Profit']=sum(oper$net.result)
    stat[n,'Fee']=sum(oper$fee)  
    stat[n,'Gross_Profit']=sum(oper$gross.result)    
    stat[n,'Gross_Win']=sum(ifelse(oper$gross.result>0,oper$gross.result,0))  
    stat[n,'Gross_Loss']=sum(ifelse(oper$gross.result<0,oper$gross.result,0))   
    stat[n,'Gross_Profit_Factor']=round(ifelse(stat[n,'Gross_Loss']==0,100,-stat[n,'Gross_Win']/stat[n,'Gross_Loss']),2)     
    stat[n,'num_trades']=nrow(oper)
    stat[n,'prof_trades']=round(sum(y_win)/nrow(oper)*100,2)
    stat[n,'win_trades']=sum(y_win)
    stat[n,'loss_trades']=sum(y_loss)
    stat[n,'even_trades']=sum(y_even)
    stat[n,'max_consecutive_win_trades']=ifelse(length(x_win$lengths[x_win$values==1])==0,0,max(x_win$lengths[x_win$values==1]))
    stat[n,'max_consecutive_loss_trades']=ifelse(length(x_win$lengths[x_win$values==0])==0,0,max(x_win$lengths[x_win$values==0]))
    stat[n,'avg_trades_profit']=stat[n,'Net_Profit']/stat[n,'num_trades']
    stat[n,'avg_win_trades']=ifelse(stat[n,'win_trades']==0,0,sum(oper$net.result[oper$net.result>0])/stat[n,'win_trades'])
    stat[n,'avg_loss_trades']=ifelse(stat[n,'loss_trades']==0,0,sum(oper$net.result[oper$net.result<0])/stat[n,'loss_trades'])
    stat[n,'ratio_avg_win/loss_trade']=round(ifelse(stat[n,'avg_loss_trades']==0,100,-stat[n,'avg_win_trades']/stat[n,'avg_loss_trades']),2)
    stat[n,'mean_mae']=round(100*mean(oper$mae),2)
    stat[n,'mean_mfe']=round(100*mean(oper$mfe),2)
    stat[n,'mean_duration']=round(mean(oper$duration),1)
    
  }
  rownames(stat)=c(a$name,symbol)
  if (verbose) print(t(stat))
  return(list(trades=trades,stat=t(stat)))
}

get_performance=function(a,...,rf=NULL,plot=TRUE){
  
  if (!inherits(a,'bkt')) {
    stop("object a must be class 'bkt' ", call. = FALSE)
  }
  
  equityp=(a$account$end.eq/a$account[1,2]-1)
  
  max_x=max(equityp)
  mim_x=min(equityp)
  names=a$name
  col=1
  dot=list(...)
  
  rf=ifelse(is.null(rf),0,rf)  
  equity=100*(tail(cumprod((a$account$end.eq)/(a$account$ini.eq)),1)^(252/nrow(a$account))-1)
  equity.sd=100*sd((a$account$end.eq)/(a$account$ini.eq)-1)*sqrt(252)
  sharpe=(equity-100*rf)/equity.sd
  ans=data.frame(a=c(equity,equity.sd,sharpe))
  
  rownames(ans)=c("Annualized Return", "Annualized Std Dev", 
                  paste("Annualized Sharpe (rf=",round(100*rf,2), "%)", sep = ""))
  colnames(ans)=a$name
  
  v=vapply(dot, function(z) if (is(z,'bkt')) 'bkt' else if (is(z,'sig')) 'sig' else 'other', character(1))
  if (any(v=='other')) {
    warning(paste(sum(v=='other'), "object(s) in ... ignored (wrong class)"), call. = FALSE)
  } 
  
  if(length(v)>0){
    for (i in 1:length(v)){
      if(v[i]=='bkt'){
        
        equityb=100*(tail(cumprod((dot[[i]]$account$end.eq)/(dot[[i]]$account$ini.eq)),1)^(252/nrow(dot[[i]]$account))-1)
        equity.sdb=100*sd((dot[[i]]$account$end.eq)/(dot[[i]]$account$ini.eq)-1)*sqrt(252)
        sharpeb=(equityb-100*rf)/equity.sdb
        ans=cbind(ans,c(equityb,equity.sdb,sharpeb))
        colnames(ans)[ncol(ans)]=dot[[i]]$name
        
        equitybp=(dot[[i]]$account$end.eq/dot[[i]]$account[1,2]-1)      
        max_x=ifelse(max(equitybp)>max_x,max(equitybp),max_x)
        mim_x=ifelse(min(equitybp)<mim_x,min(equitybp),mim_x)
      }
    }
  }
  
  if(plot==TRUE){
    ylim=c(mim_x-abs(mim_x)/10,max_x+abs(max_x)/100)
    
    plot(a,ylim=ylim)
    if(length(v)>0){
      for (i in 1:length(v)){
        if(v[i]=='bkt'){  
          lines(dot[[i]],col=i+1)
          col=c(col,i+1)
          names=c(names,dot[[i]]$name)
        }
      }
    }
    legend('topleft', legend=names, inset=.02,
           cex=0.8,fill =col, box.lty=0,bty = "n")
    
  }
  return(round(ans,2))
}

get_account=function(a,verbose=TRUE){
  
  if (!inherits(a,'bkt')) {
    stop("object a must be class 'bkt' ", call. = FALSE)
  }
  
  ans=a$account
  dat=ans[,(pmatch('ret.',substring(colnames(ans),1,4))-3):(ncol(ans)-1)]
  dat=data.frame(c(init.eq=ans[1,2],colSums(dat),end.eq=tail(ans[,ncol(ans)],1)))
  colnames(dat)=''
  if (verbose) {
    cat('\n')  
    cat(a$name,':\n')
    cat('\n') 
    print(dat) }
  ans$date=as.Date(ans$date)
  ans=as.xts(ans)
  return(ans)
}

get_portfolio=function(a,verbose=TRUE){

  if (!inherits(a,'bkt')) {
    stop("object a must be class 'bkt' ", call. = FALSE)
  }  
  ans=a$portfolio
  dat=data.frame(head(round(100*(ans[,-c(1,ncol(ans))])/ans[,ncol(ans)],2),1))
  dat=rbind(dat,tail(round(100*(ans[,-c(1,ncol(ans))])/ans[,ncol(ans)],2),1))
  rownames(dat)=c('open.date','last.date')
  if (verbose) {
  cat('\n')  
  cat(a$name,':\n')
  cat('\n') 
  print(dat) }
  ans$date=as.Date(ans$date)
  ans=as.xts(ans)
  return(ans)
}

get_drawdown=function(a, digits=2,top=5,verbose=TRUE){
  
  if (!inherits(a,'bkt')) {
    stop("object a must be class 'bkt' ", call. = FALSE)
  }
  
  serie=data.frame(return=(a$account$end.eq)/(a$account$ini.eq)-1)
  row.names(serie)=as.Date(a$account$date)
  serie=as.xts(serie)
  
  serie$min[1]=min(1+as.numeric(serie$return[1]),1)
  serie$draw[1]=as.numeric(serie$min[1])-1
  serie$signal[1]=ifelse(as.numeric(serie$draw[1])==0,0,1)
  
  for (i in 2:nrow(serie)){
    
    serie$min[i]=min((1+as.numeric(serie$return[i]))*as.numeric(serie$min[i-1]),1)
    serie$draw[i]=as.numeric(serie$min[i]-1)
    serie$signal[i]=ifelse(serie$draw[i-1]==0 && serie$draw[i]<0,1,ifelse(serie$draw[i]==0 && serie$draw[i-1]<0,-1,0))
    
  }
  
  from=index(serie[serie$signal==1])
  to=index(serie[serie$signal==-1])
  
  if (length(from)==0) {
    if (verbose) cat('\n', a$name, ': no drawdowns in the period\n\n')
    draw=data.frame(From=character(), Trough=character(), To=character(),
                    Drawdown=numeric(), Length=integer(),
                    'To Trough'=integer(), Recovery=integer(), check.names=FALSE)
    return(invisible(list(draw=draw, serie=serie)))
  }
  
  if(length(from)>length(to)){
    to=c(to,tail(index(serie),1))
  }
  
  draw=data.frame(from,to)
  
  for (j in 1:nrow(draw)){
    
    datos=serie[paste(draw[j,1],draw[j,2],sep='/')]
    draw$draw[j]=min(as.numeric(datos$draw))
    draw$trough[j]=as.character(index(datos[datos$draw==draw$draw[j],]))
    draw$length[j]=nrow(datos)
    datos1=serie[paste(draw[j,1],draw[j,4],sep='/')]
    draw$to_trough[j]=nrow(datos1)
    datos1=serie[paste(draw[j,4],draw[j,2],sep='/')]
    draw$recovery[j]=nrow(datos1)-1  
  }
  
  draw=draw[,c(1,4,2,3,5:7)]
  draw <- draw[order(draw$draw),]
  rownames(draw)=1:nrow(draw)
  draw$draw=-round(100*draw$draw,digits = digits)
  colnames(draw)=c("From","Trough","To","Drawdown","Length","To Trough","Recovery")
  if (verbose) {
    cat('\n')  
    cat(a$name,':\n')
    cat('\n') 
    print(head(draw,top))}
  return(list(draw=draw,serie=serie))
}

get_relativeperformance=function(x,y,col=1){
  
  if (!inherits(x,'bkt')) {
    stop("object x must be class 'bkt' ", call. = FALSE)
  }
  
  if (!inherits(y,'bkt')) {
    stop("object y must be class 'bkt' ", call. = FALSE)
  }
  
  ex=xts(x$account$end.eq, order.by=as.Date(x$account$date))
  ey=xts(y$account$end.eq, order.by=as.Date(y$account$date))
  m=merge(ex, ey, join='inner')
  if (nrow(m)==0) {
    stop("x and y have no dates in common", call. = FALSE)
  }
  if (nrow(m)==nrow(ex) && nrow(m)==nrow(ey)) {
    dif=as.numeric(m[,1]/m[,2])                  
  } else {
    warning(paste0("x and y cover different periods; only the ", nrow(m),
                   " common days are used (both rebased to 1 on ", start(m), ")"), call. = FALSE)
    dif=as.numeric((m[,1]/as.numeric(m[1,1]))/(m[,2]/as.numeric(m[1,2])))
  }
  
  names=paste(x$name,y$name,sep='-')
  
  plot(index(m),dif,type='l',xlab='',ylab='',main ='Relative Performance',col= col)
  grid()
  abline(h=1,lty = 2)
  legend('topleft', legend=names, inset=.02,
         cex=0.8,fill =col, box.lty=0,bty = "n")
}

################################################################################
# SEÑALES 
#Serie, indicador técnico, type=c(1,2,3),  

setClass('sig', representation('list'))

setMethod('show','sig',function(object){
  a=index(object$X)
  cat('-------------------','\n')
  cat('Signal Analysis:',colnames(object$X),'\n')
  cat('-------------------','\n')
  cat('init date:', as.character(a[1]),'\n')
  cat('final date:', as.character(tail(a,1)),'\n','\n')
})

setMethod('summary','sig',function(object){
  a=index(object$X)
  cat('-------------------','\n')
  cat('Signal Analysis:',colnames(object$X),'\n')
  cat('-------------------','\n')
  cat('init date:', as.character(a[1]),'\n')
  cat('final date:', as.character(tail(a,1)),'\n','\n')
  signal=object$signal
  signal=ifelse(signal==-1,'short', ifelse(signal==1, 'long','neutral'))
  table(signal)
})

setMethod('plot',signature(x='sig',y='missing'),function(x){
  plot(index(x$X),x$X,type='l',xlab='',ylab='',)
  grid()
  points(index(x$X)[x$signal==1],x$X[x$signal==1],pch=24,bg='green',xlab='',ylab='',)
  points(index(x$X)[x$signal==-1],x$X[x$signal==-1],pch=25,bg='red',xlab='',ylab='',)
  legend('topleft', legend=c("buy", "sell"), inset=.02,
         cex=0.8,fill =c('green','red'), box.lty=0,bty = "n")
})

signal<-function(a,m){

  if (!inherits(a,'ta')) {
    stop("object X must be class 'ta' ", call. = FALSE)
  }
  
  X=a$ind$x
  x_c=a$ind$x_c
  type=a$param$param$type
  
  types=c(1,2,3,4,5,6)
  
  if (!(type %in% types)){
    stop("type must be 1, 2, 3, 4, 5 or 6", call. = FALSE)
  }
  
  if (type==1){

    x_l=a$ind$x_l   

    s_ts <- ifelse(Lag(x_c) < Lag(x_l) & x_c > x_l,1,
                   ifelse(Lag(x_c) > Lag(x_l) & x_c < x_l,-1,0))
    s_ts[is.na(s_ts)] <- 0
  }

  if (type==2){
    
    s_ts <- ifelse(Lag(X) < Lag(x_c) & X > x_c,1,
                   ifelse(Lag(X) > Lag(x_c) & X < x_c,-1,0))
    s_ts[is.na(s_ts)] <- 0
  }
  
  if (type==3){  
  
    if (missing(m)){
      stop("m must be defined", call. = FALSE)
    }    
    
    if (length(m) == 1) stop("m = c(lower, upper)", call. = FALSE)
      
    s_ts <-  ifelse(Lag(x_c) < (m[1]) & x_c > (m[1]),1,
                    ifelse(Lag(x_c) < (m[2]) & x_c > (m[2]),-1,0))
    s_ts[is.na(s_ts)] <- 0
  }
  
  if (type==4){ 
    
    if (missing(m)){
      stop("m must be defined", call. = FALSE)
    }    
    
    if (length(m)>1){
      m=m[1]
    }  
  
    s_ts <-ifelse(Lag(x_c) < m & x_c > m,1,
         ifelse(Lag(x_c) > m & x_c < m,-1,0))

    s_ts[is.na(s_ts)] <- 0
    
  } 

  if (type==5){ 
    
    if (missing(m)){
      stop("m must be defined", call. = FALSE)
    }    
    
    if (length(m)>1){
      m=m[1]
    }  
    
    s_ts <-ifelse(Lag(x_c) < m & x_c > m,-1,
                  ifelse(Lag(x_c) > m & x_c < m,1,0))
    
    s_ts[is.na(s_ts)] <- 0
    
  }   
  
  if (type==6){
    
    x_l=a$ind$x_l  
    x_m=a$ind$x_m  
    
    s_ts <- ifelse(Lag(X) < Lag(x_c) & X > x_c,1,
            ifelse(Lag(X) > Lag(x_l) & X < x_l,-1,
            ifelse(Lag(X) < Lag(x_m) & X > x_m,1,
            ifelse(Lag(X) > Lag(x_m) & X < x_m,-1,0))))
    s_ts[is.na(s_ts)] <- 0
  }
  
  colnames(X)=colnames(s_ts)=paste(a[[3]],a[[4]]$TA,sep='.')
  new('sig',list(X=X,signal=s_ts))
}

new_signal=function(x,s_ts){
  
  if (missing(s_ts)){
    s_ts=xts(rep(0,nrow(x)),order.by=index(x))} 
  
  if (class(x)[1]!='xts') {
    stop("object x must be class 'xts' ", call. = FALSE)
  } else if (class(s_ts)[1]!='xts') {
    stop("object s_ts must be class 'xts' ", call. = FALSE)  
  } 
  
  if (ncol(x)>1) {
  warning("object x: first column is used ", call. = FALSE)
  x=x[,1] }

  if (ncol(s_ts)>1) {
    warning("object s_ts: first column is used ", call. = FALSE)
    s_ts=s_ts[,1] }
  
  name=colnames(x)
  colnames(x)=substr(name,1,ifelse(regexpr("\\.[^\\.]*$", name)[1]==-1,nchar(name),regexpr("\\.[^\\.]*$", name)[1]-1))
  colnames(s_ts)=colnames(x)
  new('sig',list(X=x,signal=s_ts))
}

################################################################################
## STRATEGY

setClass('stg', representation('list'))

setMethod('show','stg',function(object){
  a=index(object$price[,1])
  cat('-------------------','\n')
  cat('Strategy Analysis','\n')
  cat('-------------------','\n')
  cat('init date:', as.character(a[1]),'\n')
  cat('final date:', as.character(tail(a,1)),'\n','\n')
  
  cat('The strategy includes the following assets:',colnames(object$price),'\n')
})

setMethod('summary','stg',function(object){
  a=index(object$price[,1])
  cat('-------------------','\n')
  cat('Strategy Analysis','\n')
  cat('-------------------','\n')
  cat('init date:', as.character(a[1]),'\n')
  cat('final date:', as.character(tail(a,1)),'\n','\n')
  
  cat('The strategy includes the following assets:',colnames(object$price),'\n')
  
})

setMethod('plot',signature(x='stg',y='missing'),function(x){
  
  X=x$position
  n=ncol(X)
  plot(X,col=(3+1:n),multi.panel=TRUE,yaxis.right = FALSE,type='h',main='',ylim=c(-1,1))
})

strategy=function(signal,...,start='long',longonly=FALSE,delay=0){
  
  if (!inherits(signal,'sig')) {
    stop("object signal must be class 'sig' ", call. = FALSE)
  }
  
  dot=list(...)
  
  starting=c('long','short','neutral')
  
  if (length(start)>1){
    start=start[1]
  }  
  
  if (!(start %in% starting)){
    stop("start must be 'long','short' or 'neutral'", call. = FALSE)
  }
  
  if (!is.logical(longonly)){
    stop("longonly must be TRUE or FALSE", call. = FALSE)
  }
  
  if (!is.numeric(delay)){
    stop("delay must be numeric, not delay is 0", call. = FALSE)
  }
  
  if (length(delay)>1){
    warning("the first element of the delay is used")
  }
  
  if(longonly){
    l=0
  } else {
    l=-1
  }
  
  if(delay[1]>0){
    sig=ifelse(signal$signal > -10,0,1)
    
    for (j in (delay[1]+1):length(sig)) {
      sig[j]=ifelse(signal$signal[j-delay[1]]!=0 && sum(signal$signal[(j-delay[1]+1):(j)]==as.numeric(-1*signal$signal[j-delay[1]]))==0,signal$signal[j-delay[1]],0)
    }
    signal$signal=sig
  } else if (delay[1]<0) {
    warning("delay is omitted")
  }
  
  s=ifelse(match(start,starting)==1,1,ifelse(match(start,starting)==2,-1,0))
  
  if (longonly && s == -1) {
    stop("If longonly=TRUE, start cannot be short", call. = FALSE)
  }
    
  stra=ifelse(signal$signal > 1,0,s)
  
  for (j in 2:length(stra)){
    stra[j]=ifelse(signal$signal[j-1]==1,1,ifelse(signal$signal[j-1]==-1,l,stra[j-1]))
  }
  price=signal$X
  
  
  v=vapply(dot, function(z) if (is(z,'bkt')) 'bkt' else if (is(z,'sig')) 'sig' else 'other', character(1))
  if (any(v=='other')) {
    warning(paste(sum(v=='other'), "object(s) in ... ignored (wrong class)"), call. = FALSE)
  } 

  if(length(v)>0){
    for (i in 1:length(v)){
      if(v[i]=='sig'){
        
        if (!identical(index(dot[[i]]$X), index(signal$X))) {
          stop("all signals must have the same dates", call. = FALSE)
        }
        
        if(delay[1]>0){
          sig=ifelse(dot[[i]]$signal > -10,0,1)
          
          for (j in (delay[1]+1):length(sig)) {
            sig[j]=ifelse(dot[[i]]$signal[j-delay[1]]!=0 && sum(dot[[i]]$signal[(j-delay[1]+1):(j)]==as.numeric(-1*dot[[i]]$signal[j-delay[1]]))==0,dot[[i]]$signal[j-delay[1]],0)
          }
          dot[[i]]$signal=sig
        } 
        
        stra1=ifelse(dot[[i]]$signal > 1,0,s)
        
        for (j in 2:length(stra1)){
          stra1[j]=ifelse(dot[[i]]$signal[j-1]==1,1,ifelse(dot[[i]]$signal[j-1]==-1,l,stra1[j-1]))
        }
        stra=cbind(stra,stra1)
        price=cbind(price,dot[[i]]$X)
      }
    }
  }
  new('stg',list(price=price,position=stra))
}

new_strategy=function(x,s_ts,start='long'){
  
  if (length(start)>1){
    start=start[1]
  }  

  starting=c('long','short','neutral')
  
  if (!(start %in% starting)){
    stop("start must be 'long','short' or 'neutral'", call. = FALSE)
  }
  
  st=ifelse(start=='long',1,ifelse(start=='short',-1,0))
  
  if (missing(s_ts)){
    s_ts=xts(matrix(st,nrow = nrow(x),ncol=ncol(x)),order.by=index(x))} 
  
  if (length(s_ts)!=length(x)){
    stop("object s_ts must be the same length tham 'x' ", call. = FALSE) 
  }
  
  if (class(x)[1]!='xts') {
    stop("object x must be class 'xts' ", call. = FALSE)
  } else if (class(s_ts)[1]!='xts') {
    s_ts=xts(matrix(s_ts,nrow = nrow(x),ncol=ncol(x)),order.by=index(x))
 
  } 

  if (any(!as.numeric(s_ts) %in% c(-1, 0, 1, NA))) stop("s_ts must contain only -1, 0 or 1", call. = FALSE)
  if (anyNA(s_ts)) { warning("NA positions set to 0", call. = FALSE); s_ts[is.na(s_ts)] <- 0 }
  
  name=colnames(x)
  colnames(s_ts)=colnames(x)
  new('stg',list(price=x,position=s_ts))
  
}     

################################################################################
# Technical Indicators 
# Serie, choice, ... params

setClass('ta', representation('list'))

setMethod('show','ta',function(object){
  a=index(object[[1]])
  cat('---------------------','\n')
  cat('Technical Indicators:\n')
  cat('---------------------','\n')
  cat('Series    :', object[[3]],'\n')
  cat('Indicators:', object[[4]]$TA,'\n')  
  cat('init date :', as.character(a[1]),'\n')
  cat('final date:', as.character(tail(a,1)),'\n','\n')
  
  
})

setMethod('summary','ta',function(object){
  a=index(object[[1]])
  cat('---------------------','\n')
  cat('Technical Indicators:\n')
  cat('---------------------','\n')
  cat('Series    :', object[[3]],'\n')
  cat('Indicators:', object[[4]]$TA,'\n')  
  cat('init date :', as.character(a[1]),'\n')
  cat('final date:', as.character(tail(a,1)),'\n','\n')
})

.plot.ta=function(x,col='red'){
  
  chartSeries(round(x$x,2),theme='white.mono', name =x$serie,TA = NULL)
  
  if(x$param$TA=='SMA'){
    n=x$param$param$n
    addSMA(n,col=col)    
  } else if(x$param$TA=='SAR'){
    addSAR(accel=x$param$param$accel,col=col)    
  } else if(x$param$TA=='CCI'){
    addCCI(n=x$param$param$n,c=x$param$param$c)    
  } else if(x$param$TA=='RSI'){
    addRSI(n=x$param$param$n,wilder=x$param$param$wilder)    
  } else if(x$param$TA=='MACD'){
    addMACD(fast = x$param$param$nFast, slow = x$param$param$nSlow, signal = x$param$param$nSig, col=col)    
  } else if(x$param$TA=='ROC'){
    addROC(n = x$param$param$n, type = x$param$param$type1, col=col)    
  } else if(x$param$TA=='SMI'){
    addSMI(n=x$param$param$n,fast = x$param$param$nFast, slow = x$param$param$nSlow, signal = x$param$param$nSig)    
  } else if(x$param$TA=='WPR'){
    addWPR(n=x$param$param$n)    
  } else if(x$param$TA=='CMO'){
    addCMO(n=x$param$param$n)    
  } else if(x$param$TA=='Aroon'){
    n=x$param$param$n
    addAroon(n)    
  } else if(x$param$TA=='CTI'){
    CTI=x$ind$x_c
    addTA(CTI,1,col=6)   
  } else if(x$param$TA=='BBands'){
    addBBands(n=x$param$param$n,sd=x$param$param$sd)    
  } else if(x$param$TA=='ADX'){
    addADX(n=x$param$param$n,wilder=x$param$param$wilder)
  } else if(x$param$TA=='ATR'){
    addATR(n=x$param$param$n)
  } else if(x$param$TA=='TRIX'){
    addTRIX(n=x$param$param$n,signal=x$param$param$nSig)
  } else if(x$param$TA=='Volatility'){
    Volatility=x$ind$x_c
    addTA(Volatility,1,col=6)  
  } else if(x$param$TA=='KST'){
    KST=x$ind$x_c
    addTA(KST,1,col=6)  
  } else if(x$param$TA=='XMA'){
    XMA=x$ind[,-1]
    addTA(XMA,1:2,col=6:5,on=1)   
  } else if(x$param$TA=='EMA'){
    addEMA(n=x$param$param$n,wilder=x$param$param$wilder, col = "blue")
  } else if(x$param$TA=='DEMA'){
    addDEMA(n=x$param$param$n, col = "blue")
  } else if(x$param$TA=='ALMA'){
    ALMA=x$ind$x_c
    addTA(ALMA,1,col=6,on=1)  
  } else if(x$param$TA=='HMA'){
    HMA=x$ind$x_c
    addTA(HMA,1,col=6,on=1)  
  } else if(x$param$TA=='T3'){
    T3=x$ind$x_c
    addTA(T3,1,col=6,on=1)  
  } else if(x$param$TA=='ZLEMA'){
    addZLEMA(n=x$param$param$n)
  } else if(x$param$TA=='DPO'){
    addDPO(n=x$param$param$n,shift=x$param$param$shift)
  } else if(x$param$TA=='CMF'){
    addCMF(n=x$param$param$n)
  } 
  
}

setMethod('plot',signature(x='ta',y = "missing"),.plot.ta)

indicators <- function(x,choice,price,...){
  
  dot=list(...)
  name=as.character(substitute(x))[1]
  
  if (class(x)[1]!='xts') {
    stop("object x must be class 'xts' ", call. = FALSE)
  } else if (!is.OHLC(x)){
    if (!has.Cl(x)){
      stop("object x must have at least 'Close' price column", call. = FALSE)  
    }
    if (!has.Ad(x)){
       x$Adjusted=Cl(x)  
    }
    
  }
  
  if (missing(price)){
    price='Adjusted'}   
  
  prices=c('Close','Adjusted')  
  
  if (!(price %in% prices)){
    stop("price must be 'Close' or 'Adjusted'", call. = FALSE)}
  
  if (price == 'Adjusted' && has.Ad(x) && is.OHLC(x)) {
    x <- adjustOHLC(x, use.Adjusted = TRUE)   
  }
  
  if(price=='Close'){
    S=Cl(x)
  } else {
    S=Ad(x)
  }
  
  if (is.HLC(x)){
    choices=c('SMA','EMA','DEMA','ZLEMA','HMA','ALMA','SAR','CCI','RSI','MACD','ROC','SMI','WPR','XMA','CMO','Aroon','CTI','BBands','ADX','ATR','Volatility','KST','TRIX','CMF','DPO','T3')  
  } else{
    choices=c('SMA','EMA','DEMA','ZLEMA','HMA','ALMA','RSI','MACD','ROC','XMA','CMO','CTI','KST','TRIX','DPO','T3')
  } 

  if (missing(choice)){
    if (!interactive()) {
      stop(paste0("choice must be given: ", paste(choices, collapse=', ')), call. = FALSE)
    }
    a=menu(c(choices))
    if(a==0){
      stop("bye")
    } else {
      choice=choices[a]
    }
  }
  
  if (!(choice %in% choices)){
    stop(paste("choice must be ",paste(choices,collapse=','),sep=''), call. = FALSE)}

  if(choice=='SMA'){
    if(sum(names(dot)=='n')>0){
      n=as.numeric(dot$n[1])
    } else{
        n=10}
    ind=cbind(S,SMA(S,n=n))
    colnames(ind)=c('x','x_c')
    param=list(n=n,type=2)
  }           #arreglar los maType con un missing para todos....                 

  if(choice=='EMA'){
    if(sum(names(dot)=='n')>0){
      n=as.numeric(dot$n[1])  
    } else{
      n=10}
    if(sum(names(dot)=='wilder')>0){
      wilder=as.logical(dot$wilder[1])  
    } else{
      wilder=FALSE}
    ind=cbind(S,EMA(S,n=n,wilder = wilder))
    colnames(ind)=c('x','x_c')
    param=list(n=n,wilder = wilder,type=2)
  }   
  
  if(choice=='DEMA'){
    if(sum(names(dot)=='n')>0){
      n=as.numeric(dot$n[1])  
    } else{
      n=10}
    if(sum(names(dot)=='v')>0){
      v=as.numeric(dot$v[1])  
    } else{
      v=1}
    if(sum(names(dot)=='wilder')>0){
      wilder=as.logical(dot$wilder[1])  
    } else{
      wilder=FALSE}
    ind=cbind(S,DEMA(S,n=n,wilder = wilder))
    colnames(ind)=c('x','x_c')
    param=list(n=n,wilder = wilder,type=2)
  } 

  if(choice=='ZLEMA'){
    if(sum(names(dot)=='n')>0){
      n=as.numeric(dot$n[1])  
    } else{
      n=10}
    ind=cbind(S,ZLEMA(S,n=n))
    colnames(ind)=c('x','x_c')
    param=list(n=n,type=2)
  }  
  
  if(choice=='HMA'){
    if(sum(names(dot)=='n')>0){
      n=as.numeric(dot$n[1])  
    } else{
      n=20}
    ind=cbind(S,HMA(S,n=n))
    colnames(ind)=c('x','x_c')
    param=list(n=n,type=2)
  }  

  if(choice=='ALMA'){
    if(sum(names(dot)=='n')>0){
      n=as.numeric(dot$n[1])  
    } else{
      n=20}
    if(sum(names(dot)=='offset')>0){
      offset=as.numeric(dot$offset[1])  
    } else{
      offset=0.85}
    if(sum(names(dot)=='sigma')>0){
      sigma=as.numeric(dot$sigma[1])  
    } else{
      sigma=6}
    ind=cbind(S,ALMA(S,n=n,offset = offset,sigma=sigma))
    colnames(ind)=c('x','x_c')
    param=list(n=n,offset = offset,sigma=sigma,type=2)
  }  
      
  if(choice=='SAR'){
  if(sum(names(dot)=='accel')>0){
    accel=as.numeric(dot$accel[1:2])
  } else{
    accel=c(0.02, 0.2)}
  ind = cbind(S, SAR(cbind(Hi(x), Lo(x)), accel = accel))
  colnames(ind)=c('x','x_c')
  param=list(accel=accel,type=2)
  
  }
                            
  if(choice=='CCI'){
  if(sum(names(dot)=='n')>0){
    n=as.numeric(dot$n[1])
  } else{
    n=20}
  if(sum(names(dot)=='c')>0){
    c=as.numeric(dot$c[1])
  } else{
    c=0.015} 
  ind=cbind(S,CCI(HLC(x),n=n,c=c))
  colnames(ind)=c('x','x_c')
  param=list(n=n,c=c,type=3)
}
  
  if(choice=='RSI'){
    if(sum(names(dot)=='n')>0){
      n=as.numeric(dot$n[1])  
    } else{
      n=14}
    if(sum(names(dot)=='wilder')>0){
      wilder=as.logical(dot$wilder[1])  
    } else{
      wilder=TRUE}
    ind=cbind(S,RSI(S,n=n,wilder=wilder))
    colnames(ind)=c('x','x_c')
    param=list(n=n,wilder=wilder,type=3)
  }    

  if(choice=='MACD'){
    if(sum(names(dot)=='nFast')>0){
      nFast=as.numeric(dot$nFast[1])
    } else{
      nFast=12}
    if(sum(names(dot)=='nSlow')>0){
      nSlow=as.numeric(dot$nSlow[1])
    } else{
      nSlow=26} 
    if(sum(names(dot)=='nSig')>0){
      nSig=as.numeric(dot$nSig[1])
    } else{
      nSig=9}     
    ind=cbind(S,MACD(S,nFast=nFast,nSlow=nSlow,nSig=nSig)$signal)
    colnames(ind)=c('x','x_c')
    param=list(nFast=nFast,nSlow=nSlow,nSig=nSig,type=4)
  }

  if(choice=='ROC'){
    if(sum(names(dot)=='n')>0){
      n=as.numeric(dot$n[1])
    } else{
      n=1}
    if(sum(names(dot)=='type')>0){
      type1=dot$type[1]
    } else{
      type1='continuous'} 
    ind=cbind(S,ROC(S,n=n,type=type1))
    colnames(ind)=c('x','x_c')
    param=list(n=n,type1=type1,type=3)
  }

  if(choice=='SMI'){
    if(sum(names(dot)=='n')>0){
      n=as.numeric(dot$n[1])
    } else{
      n=13}    
    if(sum(names(dot)=='nFast')>0){
      nFast=as.numeric(dot$nFast[1])
    } else{
      nFast=2}
    if(sum(names(dot)=='nSlow')>0){
      nSlow=as.numeric(dot$nSlow[1])
    } else{
      nSlow=25} 
    if(sum(names(dot)=='nSig')>0){
      nSig=as.numeric(dot$nSig[1])
    } else{
      nSig=9}     
    ind=cbind(S,SMI(HLC(x),n=n,nFast=nFast,nSlow=nSlow,nSig=nSig))
    colnames(ind)=c('x','x_l','x_c')
    param=list(n=n,nFast=nFast,nSlow=nSlow,nSig=nSig,type=1)
  }  

  if(choice=='WPR'){
    if(sum(names(dot)=='n')>0){
      n=as.numeric(dot$n[1])  
    } else{
      n=14}
    ind=cbind(S,1-WPR(HLC(x),n=n))
    colnames(ind)=c('x','x_c')
    param=list(n=n,type=3)
  }    
            
  if(choice=='XMA'){
    if(sum(names(dot)=='nSlow')>0){
      nSlow=as.numeric(dot$nSlow[1])  
    } else{
      nSlow=50}
    if(sum(names(dot)=='nFast')>0){
      nFast=as.numeric(dot$nFast[1])  
    } else{
      nFast=20}
    ind=cbind(S,SMA(S,n=nFast)$SMA,SMA(S,n=nSlow)$SMA)
    colnames(ind)=c('x','x_c','x_l')
    param=list(nSlow=nSlow,nFast=nFast,type=1)
  } 
  
  if(choice=='CMO'){
    if(sum(names(dot)=='n')>0){
      n=as.numeric(dot$n[1])  
    } else{
      n=14}
    ind=cbind(S,CMO(S,n=n))
    colnames(ind)=c('x','x_c')
    param=list(n=n,type=3)
  }      

  if(choice=='Aroon'){
    if(sum(names(dot)=='n')>0){
      n=as.numeric(dot$n[1])  
    } else{
      n=20}
    ind=cbind(S,aroon(HL(x),n=n)$oscillator)
    colnames(ind)=c('x','x_c')
    param=list(n=n,type=4)
  }     

  if(choice=='CTI'){
    if(sum(names(dot)=='n')>0){
      n=as.numeric(dot$n[1])  
    } else{
      n=20}
    if(sum(names(dot)=='slope')>0){
      slope=as.numeric(dot$slope[1])  
    } else{
      slope=1}
    ind=cbind(S,CTI(S,n=n,slope=slope))
    colnames(ind)=c('x','x_c')
    param=list(n=n,slope=slope,type=4)
  }           

  if(choice=='BBands'){
    if(sum(names(dot)=='n')>0){
      n=as.numeric(dot$n[1])  
    } else{
      n=20}
    if(sum(names(dot)=='sd')>0){
      sd=as.numeric(dot$sd[1])  
    } else{
      sd=2}
    ind=cbind(S,BBands(HLC(x),n=n,sd=sd)[,c(1,2,3)])
    colnames(ind)=c('x','x_c','x_m','x_l')
    param=list(n=n,sd=sd,type=6)
  }     

  if(choice=='ADX'){
    if(sum(names(dot)=='n')>0){
      n=as.numeric(dot$n[1])  
    } else{
      n=14}
    ind=cbind(S,ADX(HLC(x),n=n)$ADX)
    colnames(ind)=c('x','x_c')
    param=list(n=n,type=3)
  }        

  if(choice=='ATR'){
    if(sum(names(dot)=='n')>0){
      n=as.numeric(dot$n[1])  
    } else{
      n=14}
    ind=cbind(S,ATR(HLC(x),n=n)$atr)
    colnames(ind)=c('x','x_c')
    param=list(n=n,type=5)
  }    
  
  if(choice=='TRIX'){
    if(sum(names(dot)=='n')>0){
      n=as.numeric(dot$n[1])  
    } else{
      n=20}
    if(sum(names(dot)=='nSig')>0){
      nSig=as.numeric(dot$nSig[1])  
    } else{
      nSig=9}
    ind=cbind(S,TRIX(S,n=n,nSig=nSig)$signal)
    colnames(ind)=c('x','x_c')
    param=list(n=n,nSig=nSig,type=4)
  }      

  if(choice=='Volatility'){
    if(sum(names(dot)=='n')>0){
      n=as.numeric(dot$n[1])  
    } else{
      n=10}
    if(sum(names(dot)=='N')>0){
      N=as.numeric(dot$N[1])  
    } else{
      N=260} 
    if(sum(names(dot)=='mean0')>0){
      mean0=as.logical(dot$mean0[1]) 
    } else{
      mean0=FALSE}  
    if(sum(names(dot)=='calc')>0){
      calc=as.character(dot$calc[1])
      calcs=c('close','garman.klass','parkinson','rogers.satchell','gk.yz','yang.zhang')
      if (!(calc %in% calcs)) {
        stop(paste0("calc must be ", paste(calcs, collapse=', ')), call. = FALSE)
      }
    } else{
      calc=c("close")}  
    ind=cbind(S,volatility(OHLC(x),n=n,calc=calc,N=N,mean0=mean0))
    colnames(ind)=c('x','x_c')
    param=list(n=n,calc=calc,N=N,mean0=mean0,type=5)
  }      

  if(choice=='KST'){
    if(sum(names(dot)=='n')>0){
      n=as.numeric(dot$n)  
    } else{
      n=c(10,10,10,15)}
    if(sum(names(dot)=='nROC')>0){
      nROC=as.numeric(dot$nROC)  
    } else{
      nROC=c(10,15,20,30)}    
    if(sum(names(dot)=='nSig')>0){
      nSig=as.numeric(dot$nSig[1])  
    } else{
      nSig=9}
    wts=1:NROW(n)
    ind=cbind(S,KST(S,n=n,nROC=nROC,nSig=nSig,wts=wts)$signal)
    colnames(ind)=c('x','x_c')
    param=list(n=n,nROC=nROC,nSig=nSig,wts=wts,type=3)
  }  
  
  if(choice=='CMF'){
    if(sum(names(dot)=='n')>0){
      n=as.numeric(dot$n[1])  
    } else{
      n=20}
    ind=cbind(S,CMF(HLC(x),Vo(x),n=n))
    colnames(ind)=c('x','x_c')
    param=list(n=n,type=3)
  } 

  if(choice=='DPO'){
    if(sum(names(dot)=='n')>0){
      n=as.numeric(dot$n[1])  
    } else{
      n=10}
    ind=cbind(S,DPO(S,n=n,shift=0))
    colnames(ind)=c('x','x_c')
    param=list(n=n,shift=0,type=3,m=0)
  }     

  if(choice=='T3'){
    if(sum(names(dot)=='n')>0){
      n=as.numeric(dot$n[1])  
    } else{
      n=10}
    if(sum(names(dot)=='v')>0){
      v=as.numeric(dot$v[1])  
    } else{
      v=1}
    ind=cbind(S,DEMA(DEMA(DEMA(S,n,v),n,v),n,v))
    colnames(ind)=c('x','x_c')
    param=list(n=n,v=v,type=2)
  } 
  
  new('ta',list(x=x,ind=ind,serie=name,param=list(TA=choice,param=param)))                            
}  

ml_base <- function(x, lag=1, target='regression',temporal=FALSE,external=NULL,split=0.8,verbose=TRUE){
  
  
  if (class(x)[1]!='xts') {
    stop("object x must be class 'xts' ", call. = FALSE)
  
    } else if (!is.OHLC(x)){
    if (!has.Cl(x)){
      stop("object x must have at least 'Close' price column", call. = FALSE)  
    }
    if (!has.Ad(x)){
      x$Adjusted=Cl(x)  
    }
    
  }
  
  if(!is.numeric(split)){
    stop("split must be 'numeric'", call. = FALSE)
  } else if(split<0 || split>1){
    split=0.8
    warning("split must be bewtween 0 and 1, set split=0.8")
  } 
  
  if(!is.numeric(lag)){
    stop("lag must be 'numeric'", call. = FALSE)
  } else if(lag<1){                      
    lag=1
    warning("lag must be at least 1, set lag=1", call. = FALSE)
  }
  lag=round(lag)                          
  
  targets=c('classification','regression')
  
  if (!(target %in% targets)){
    stop("target must be 'classification' or 'regression'", call. = FALSE)}
  
  x$r=ROC(Ad(x),lag)
  x$r.fwd=lag.xts(x$r,-lag) 
  ncolumnas=ncol(x)
  
  # target
  if (target=='classification'){
    x$y=ifelse(x$r.fwd>0,1,0)
  } else {
    x$y=x$r.fwd
  }
  
  # return lag
  x$Lag1=x$r
  x$Lag2=Lag(x$r,lag)
  x$Lag3=Lag(x$r,lag*2)
  x$Lag4=Lag(x$r,lag*3)
  x$Lag5=Lag(x$r,lag*4)
  
  # tempral data
  if(!is.logical(temporal)){
    stop("temporal must be 'logical'", call. = FALSE)
  } else if (temporal) {
  x$Y=as.numeric(format(index(x),'%Y'))
  x$D=as.numeric(format(index(x),'%d'))
  x$M=as.numeric(format(index(x),'%m'))
  x$W=as.numeric(format(index(x),'%W'))
  x$wd=as.numeric(format(index(x),'%w'))
  }
  
  # ta
  x$SMA5=(SMA(Cl(x),5)/Cl(x))
  x$SMA10=(SMA(Cl(x),10)/Cl(x))
  x$SMA20=(SMA(Cl(x),20)/Cl(x))
  x$EMA5=(EMA(Cl(x),5)/Cl(x))
  x$EMA10=(EMA(Cl(x),10)/Cl(x))
  x$EMA20=(EMA(Cl(x),20)/Cl(x))
  x$DEMA=(DEMA(Cl(x))/Cl(x))
  x$ZLEMA=(ZLEMA(Cl(x))/Cl(x))
  x$ALMA=(ALMA(Cl(x))/Cl(x))
  x$HMA=(HMA(Cl(x))/Cl(x))
  x$MACD=(MACD(Cl(x))$signal)
  x$CMO=(CMO(Cl(x)))
  x$RSI=(RSI(Cl(x)))
  x$A=(aroon(Cl(x))$oscillator)
  x$VOL=(volatility(Cl(x), calc='close'))
  x$CTI=(CTI(Cl(x)))
  x$KST=(KST(Cl(x))$signal)
  x$TRIX=(TRIX(Cl(x))$signal)
  x$DPO=(DPO(Cl(x),shift=0))
  
  if(is.OHLC(x)){
  x$SAR=(Cl(x)/SAR(cbind(Hi(x),Lo(x)), accel = c(0.02, 0.2)))
  x$CCI=(CCI(HLC(x), n = 20, c = 0.015))
  x$SMI=(SMI(HLC(x))$signal)
  x$WPR=(WPR(HLC(x)))
  x$B=(BBands(HLC(x))$pctB)
  x$ADX=(ADX(HLC(x))$ADX)
  x$ATR=(ATR(HLC(x))$atr / Cl(x))
  if(has.Vo(x) && all(Vo(x) > 0, na.rm=TRUE)){  
    x$CMF=(CMF(HLC(x),Vo(x)))}
  }

  if(has.Vo(x) && all(Vo(x) > 0, na.rm=TRUE)){
    x$VOLUMEN=(Vo(x) / SMA(Vo(x), 20)) 
  }

  # external data
  if(!is.null(external)){
    if (class(external)[1]!='xts') {
      stop("object external must be class 'xts' ", call. = FALSE)
    }
    faltan=index(x)[!(index(x) %in% index(external))]
    if (length(faltan)>0) {
      stop("external has different dates than x", call. = FALSE)
    }
    x=merge(x, external, join='left')   
  } 
  
  first=as.character(head(index(x),1))
  dat=data.frame(first)
  last=as.character(tail(index(x),1))
  lastinfo=as.character(index(x)[nrow(x)-lag])
  x=na.omit(x)
  firstinfo=as.character(head(index(x),1))
  
  dat=rbind(dat,firstinfo)
  rownames(dat)=c('first day price:','first day data:')
  colnames(dat)=''
  
  if (split==0 || split==1){
    dat=rbind(dat,lastinfo,last)
    rownames(dat)[3:4]=c('last day data:','last day price:')
    if (verbose) {
    cat('\n')  
    cat('Important dates:','\n')
    print(dat)}
    return(list(x.train=x[,(1:ncolumnas)],IND.train=x[,-(1:ncolumnas)]))
  } else {
    cut = round(nrow(x)*split,0)
    if (cut < 1 || cut >= nrow(x)) {      
      stop(paste0("split=", split, " leaves train or test empty (", nrow(x),
                  " days with data); use a value between ", round(1/nrow(x),3),
                  " and ", round(1-1/nrow(x),3), ", or 0/1 for no split"), call. = FALSE)}
    train = seq(1, cut)
    test = seq(cut+1,nrow(x))
    dat=rbind(dat,as.character(head(index(x[test]),1)),lastinfo,last)
    rownames(dat)[3:5]=c('first day test:','last day data:','last day price:')
    if (verbose) {
    cat('\n')  
    cat('Important dates:','\n')
    print(dat)}
    return(list(x.train=x[train,(1:ncolumnas)],x.test=x[test,(1:ncolumnas)],IND.train=x[train,-(1:ncolumnas)],IND.test=x[test,-(1:ncolumnas)]))
  }}

ml_performance <- function(d,pred,verbose=TRUE){
  
  if (!all(pred %in% c(0,1))) stop("pred must be 0/1; apply a cut-off first")
  
  # dirección predicha y real (1 = sube)
  up = pred
  real = if (all(d$y %in% c(0,1)) ) d$y else as.numeric(d$y > 0)
  n = length(real)
  
  conf = table(factor(up, levels=c(0,1), labels=c('Down','Up')),
               factor(real, levels=c(0,1), labels=c('Down','Up')))
  names(dimnames(conf)) = c('Predicted','Actual')
  
  TP = conf['Up','Up'];   TN = conf['Down','Down']
  FP = conf['Up','Down']; FN = conf['Down','Up']
  
  acc = (TP + TN) / n
  base = mean(real)
  precision = ifelse(TP + FP > 0, TP / (TP + FP), NA)
  recall = ifelse(TP + FN > 0, TP / (TP + FN), NA)
  specificity = ifelse(TN + FP > 0, TN / (TN + FP), NA)
  
  met = c('Accuracy' = acc,
          'Always-long accuracy' = base,
          'Edge vs always-long' = acc - base,
          'Precision (Up)' = precision,
          'Recall (Up)' = recall,
          'Specificity (Down)' = specificity,
          'F1 Score' =2*precision*recall/(recall+precision),
          '% days predicted Up' = mean(up))
  if (verbose) {
    cat('Confusion matrix:', '\n')
    print(conf)
    cat('\n', 'Metrics:', '\n')
    print(data.frame(value = met))
  }
  return(list(confusion=conf, metric=met))
}


# ######### 


