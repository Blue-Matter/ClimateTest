


#' @export
OM_mod_TT = function(Hist_list, test){
  #MSE_list = lapply(OM_list,function(X)runMSE(X,Hist=T))
  testnams = dimnames(test)[[5]]
  npar = dim(test)[5] # these are the M, K, R in this case
  nlev = dim(test)[3] # the levels to test at (climate scenarios)
  py = pYear(Hist_list[[1]])
  inc = NA
  out=list() # out is nested OM, lev
  nsim = nSim(Hist_list[[1]])
  for(i in 1:length(Hist_list)){
    val_list = rep(list(Hist_list[[i]]),nlev)
    for(lev in 1:nlev){
      for(pr in 1:npar){
        multarray = t(array(test[1,1,lev,,pr,],c(py,nsim)))
        val_list[[lev]] = do.call(paste0("do", testnams[pr], "_int_v2"),
                             args=list(inc=inc, OMv = val_list[[lev]], multarray=multarray))
          #val_list[[lev]]@OM@Stock$`South African Sardine`@NaturalMortality@MeanAtAge[1,,40:42]
      }
    }
    out[[i]]= val_list
  }
  out
}



