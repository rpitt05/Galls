#Oleic acid recipe
#Rachel Pitt
#2/10/26

#Given desired conc of oleic acid, tween20, stock vol, stock vol added, and PDA vol
#this function outputs the volume oleic acid and tween20 in a stock solution needed
#to satisfy the given parameters

recipe<-function(oleic_conc,tween_conc,stock_vol_added=5,stock_vol=25,PDA_vol=250){ #Initializing defaults for vol but can always adjust
  PDA_g<-0.039*PDA_vol
  stock_conc_oleic<-oleic_conc*PDA_vol/stock_vol_added
  stock_conc_tween<-tween_conc*PDA_vol/stock_vol_added
  oleic_vol<-stock_conc_oleic*stock_vol
  tween_vol<-stock_conc_tween*stock_vol
  output<-c("oleic acid (mL)"=oleic_vol,"tween (mL)"=tween_vol)
  return(output)
}

recipe(oleic_conc=.0,tween_conc=.0001,stock_vol_added=8,stock_vol=10,PDA_vol=300)

#This is the same calculations as above but also provides explicit instrutions!
recipe_instructions<-function(oleic_conc,tween_conc,stock_vol_added=5,stock_vol=25,PDA_vol=250){ #Initializing defaults for vol but can always adjust
  PDA_g <- 0.039 * PDA_vol
  # Calculate stock concentrations (accounting for dilution)
  stock_conc_oleic <- oleic_conc * PDA_vol / stock_vol_added
  stock_conc_tween <- tween_conc * PDA_vol / stock_vol_added
  # Convert to volumes in stock
  oleic_vol <- stock_conc_oleic * stock_vol
  tween_vol <- stock_conc_tween * stock_vol
  water_vol <- stock_vol - oleic_vol - tween_vol
  
  output<-paste("To create", PDA_vol, "mL of PDA with a concentration of", oleic_conc, "oleic acid and", tween_conc,
                "tween20, prepare PDA by measuring", PDA_vol, "mL of DI water and", PDA_g, "g of PDA powder.",
                "Autoclave and then create a", stock_vol, "mL stock solution by adding", oleic_vol, "mL oleic acid,",
                tween_vol*1000, "uL tween20, and", water_vol, "mL DI water to a falcon tube.",
                "Once properly mixed, pipette", stock_vol_added, "mL stock solution into", PDA_vol, "mL PDA."
  )
  return(output)
}



recipe_instructions(oleic_conc=.2,tween_conc=.0001,stock_vol_added=8,stock_vol=10,PDA_vol=300)




