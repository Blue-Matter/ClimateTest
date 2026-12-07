
# Internal funciton for running the MPs on the various spooled up operating models

#' @export
CT_perf = function(Hist_list, MPs, test = "K", percs, horizon=20, parallel = T){

  nOM = length(Hist_list)  # number of operating models

  if(class(test)!="array"){ # Exploratory
    nval = length(percs)   # number of percentage changes to test
    if(class(Hist_list[[1]])=="Hist"){
      OMs = ClimateTest:::OM_mod(Hist_list, test, percs, horizon) # a nested list of OMs: OMs[[nOM]][[nval]]
    }else{
      OMs = ClimateTest:::OM_mod_v2(Hist_list, test, percs, horizon) # a nested list of OMs: OMs[[nOM]][[nval]]
    }
  }else{                   # Tailored / Conceptual
    OMs = OM_mod_TT(Hist_list, test = tests)
  }


  MSEs = list()

  # for each OM, run the nval scenarios
  # eval = Project(OMs[[1]][[8]],MPs[1]); Splot(eval)
  for(i in 1:nOM) MSEs[[i]] = sfLapply(OMs[[i]],function(X,MPs){Project(X,MPs,silent=T)},MPs=MPs)

  # join (across nOM) the MSEs into one per nval scenario
  if(nOM == 1) MSEjoin = MSEs[[1]]
  if(nOM > 1){
    MSEjoin = list()
    for(i in 1:nval){
      MSEobjs = list()
      for(x in 1:nOM)   MSEobjs[[x]] = MSEs[[x]][[i]] #list across x OMs for the same val i
      MSEjoin[[i]] = joinMSE(MSEobjs) # join over OMs for perf calc
    }
  }

  MSEjoin # a list of MSEs nval long MSEjoin[[nval]]

}

