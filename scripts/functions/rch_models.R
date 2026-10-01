library(tidyverse)

smodel <- function(date, p, e, gam, ks, srmax, alpha = NULL, bal_correct = F){
  q = double(length(date))
  r = double(length(date))
  s = double(length(date))
  pe = double(length(date))
  sat_excess = double(length(date))
  inf_excess = double(length(date))
  s[1] = 0.5*srmax
  
  for(i in 1:length(date)){
    if(s[i] > srmax){
      sat_excess[i] = s[i] - srmax
      s[i] = srmax
    }
    if(s[i] < 0){
      s[i] = 0
    }
    #calculate effective precip
    if(!is.null(alpha)){
      pe[i] = p[i]*((1-(s[i]/srmax))^alpha)
    } else pe[i] = p[i]
    
    #calculate surface runoff
    inf_excess[i] = p[i] - pe[i]
    q[i] = sat_excess[i] + inf_excess[i]
    
    #calculate gw drainage
    r[i] = min(ks*((s[i]/srmax)^gam), srmax)
    
    #update soil balance
    s[i+1] = s[i] + pe[i] - e[i] - r[i]
    
    if(bal_correct == T){
      if(e[i]-s[i] > 0){
        r[i] = r[i] - (e[i] - s[i])
      }
    }
  }
  out <- tibble(date, p, e, r, s=s[1:length(date)], q, sat_excess, inf_excess) %>% mutate(r_lin = p-e)
  return(out)
}

smodel2 <- function(date, p, e, srmax, sdmax, ksr, ksd, betar, betad, gammar, gammad){
  q = double(length(date))
  s_e = double(length(date))
  gw_e = double(length(date))
  s_r = double(length(date))
  gw_r = double(length(date))
  s = double(length(date))
  sd = double(length(date))
  s[1] = 0.5*srmax
  sd[1] = 0.5*sdmax
  
  for(i in 1:length(date)){
    if(s[i] > srmax){
      q[i] = s[i]-srmax
      s[i] = srmax
    }
    if(s[i] < 0){
      s[i] = 0
    }
    if(sd[i] > sdmax) sd[i] = sdmax
    if(sd[i] < 0) sd[i] = 0
    
    s_r[i] = min(ksr*((s[i]/srmax)^betar), srmax)
    s_e[i] = min(e[i]*((s[i]/srmax)^gammar), s[i])
    s[i+1] = s[i] + p[i] - s_e[i] - s_r[i]
    gw_r[i] = min(ksd*((sd[i]/sdmax)^betad), sdmax)
    gw_e[i] = (e[i] - s_e[i])*((sd[i]/sdmax)^gammad)
    sd[i+1] = sd[i] + s_r[i] - gw_e[i] - gw_r[i]
  }
  out <- tibble(date, p, e, s_r, s_e, s=s[1:length(date)], gw_r, gw_e, sd=sd[1:length(date)], q)
  return(out)
} 