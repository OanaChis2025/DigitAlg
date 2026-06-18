# -------------------------------------------------
# Biogeochemical expressions
# -------------------------------------------------
variable_list_ODEs <- list(
  list(
    value = "B",   
    label = " Biomass",            
    tooltip = "B",
    latex = "B"
    ),
  list(
    value = "NO3", 
    label = " Nitrate",            
    tooltip = "NO3",
    latex = "NO3"
    ),
  list(
    value = "Nit", 
    label = " Nit",            
    tooltip = "Nit",
    latex = "Nit"
    ),
  list(
    value = "PO4", 
    label = " Phosphate",          
    tooltip = "PO4",
    latex = "PO4"
    ),
  list(
    value = "NH4", 
    label = " Ammonium ",          
    tooltip = "NH4",
    latex = "NH4"
    ),
  list(
    value = "QN",  
    label = " Nitrogen  quota",    
    tooltip = "QN",
    latex = "QN"
    ),
  list(
    value = "QP",  
    label = " Phosphorus quota",   
    tooltip = "QP",
    latex = "QP"
    ),
  list(
    value = "DO",  
    label = " Dissolved oxygen",   
    tooltip = "DO",
    latex = "DO"
    ),
  list(
    value = "C",   
    label = " Carbon reserves",    
    tooltip = "C",
    latex = "C"
    ),
  list(
    value = "A",   
    label = " Frond area",         
    tooltip = "A",
    latex = "A"
    )
)

# Ecophysiological functions
variable_list_expressions_ODEs <- list(
  list(
    value = "B",                      
    label = "Biomass",                     
    tooltip = "B",
    latex = "B"
  ),
  list(
    value = "NO3",                   
    label = "Nitrate",                     
    tooltip = "NO3",
    latex =  "NO3"
  ),
  list(
    value = "Nit", 
    label = " Nit",            
    tooltip = "Nit",
    latex = "Nit"
  ),
  list(
    value = "NH4",                   
    label = "Ammonium",                    
    tooltip = "NH4",
    latex = "NH4"
  ),
  list(
    value = "PO4",                   
    label = "Phosphate",                   
    tooltip = "PO4",
    latex = "PO4" 
  ),
  list(
    value = "QN",                    
    label = "Nitrogen  quota",             
    tooltip = "QN",
    latex = "QN" 
  ),
  list(
    value = "QP",                    
    label = "Phosphorus quota",            
    tooltip = "QP",
    latex = "QP"
  ),
  list(
    value = "C",                      
    label = " Carbon reserves",            
    tooltip = "C",
    latex = "C"
  ),
  list(
    value = "A",                      
    label = " Frond area",                
    tooltip = "A",
    latex = "A"
  ),
  list(
    value = "mu_max",
    label = "Growth rate",
    tooltip = "mu_max",
    latex = " \\mu_{max}"
  ),
  list(
    value = "mu0+mu1*I/(mu2+I)",   
    label = "Biomass growth rate",         
    tooltip = "mu0+mu1*I/(mu2+I)",
    latex = "mu0+mu1\\cdot\\frac{I}{mu2+I}"
  ),
  list(
    value = " 1-QmN/QN",            
    label = "Nitrogen quota growth rate",  
    tooltip = "1-QmN/QN",
    latex = "1-\\frac{QmN}{QN}"
  ),
  list(
    value = "1- mP/QP",            
    label = "Phosphorus quota growth rate", 
    tooltip = "1-QmP/QP",
    latex = "1-\\frac{QmP}{QP}"
  ),
  list(
    value = "vN0+vN1*I/(vN2+I)",   
    label = "vN",                          
    tooltip = "vN0+vN1*I/(vN2+I)",
    latex= "vN0+vN1\\cdot\\frac{I}{vN2+I}"
  ),
  list(
    value = "vP0+vP1*I/(vP2+I)",   
    label = "vP",                          
    tooltip = "vP0+vP1*I/(vP2+I)",
    latex = "vP0 + P1 \\cdot\\frac{I}{vP2+I}"
  ),
  list(
    value = "NO3/(kNO3+NO3)",        
    label = "Nitrate expr",                
    tooltip = "NO3/(kNO3+NO3)",
    latex = "\\frac{NO3}{kNO3 + NO3}"
  ),
  list(
    value = "Nit/(kNit+Nit)",        
    label = "Nit expr",                    
    tooltip = "Nit/(kNit+Nit)",
    latex = "\\frac{Nit}{kNit + Nit}"
  ),
  list(
    value = "NH4/(kNH4+NH4)",        
    label = "Ammonium expr",               
    tooltip = "NH4/(kNH4+NH4)",
    latex = "\\frac{NH4}{kNH4 + NH4}"
  ),
  list(
    value = "PO4/(kPO4+PO4)",        
    label = "Phosphate expr",              
    tooltip = "PO4/(kPO4+PO4)",
    latex = "\\frac{PO4}{kPO4 + PO4}"
  ),
  list(
    value = "NO3/(kiNO3 + NO3 + ki*NH4)",
    label = "Nitrate inhibition",
    tooltip = "NO3/(kiNO3 + NO3 + ki*NH4)",
    latex = " \\frac{NO3}{ki_{NO3}+NO3+k_i \\cdot NH4}"
  )
)

# Environmental functions
environmental_list_ODEs <- list(
  list(
    value = "I/(kI+I)",
    label = "Light intensity Monod",
    tooltip = "I/(kI+I)",
    latex = "\\frac{I}{kI+I}"
  ),
  list(
    value = "(I*exp(-kdz*z))/(kI+I*exp(-kdz*z))",  
    label = " Light intensity Monod depth",    
    tooltip = "I*exp(-kdz*z)/(kI+I*exp(-kdz*z))",
    latex = "\\frac{I\\cdot e^{-kdz\\cdot z}}{kI+I\\cdot e^{-kdz \\cdot z}}"
  ),
  list(
    value = "I/Io*exp(1-I/Io)",
    label = "Light intensity exp",
    tooltip = "I/Io*exp(1-I/Io)",
    latex = "\\frac{I}{Io}\\cdot e^{1-\\frac{I}{Io}}"
  ),
  list(
    value = "((I*exp(-kd_light*z))/Io)*exp(1-(I*exp(-kd_light*z)/Io))",   
    label = "Light intensity exp depth", 
    tooltip = "((I*exp(-kd_light*z))/Io)*exp(1-(I*exp(-kd_light*z)/Io))",
    latex = "\\frac{I\\cdot e^{-kd_{light} \\cdot z}}{I_0} \\cdot e^{1-\\frac{I\\cdot e^{-kd_{light} \\cdot z}}{I_0}}"
  ),
  list(
    value = "(I*exp(-ka*z*(x/(A*HWC))))/(kI+I*exp(-ka*z*(x/(A*HWC))))", 
    label = "Light intensity (area) depth",  
    tooltip = "(I*exp(-ka*z*(B/(A*HWC))))/(kI + I*exp(-ka*z*(B/(A*HWC))))",
    latex = "\\frac{I\\cdot e^{-k_a\\cdot z\\cdot\\frac{B}{A\\cdot HWC}}}{k_I+I\\cdot e^{-k_a\\cdot z\\cdot\\frac{B}{A\\cdot HWC}}}"
  ),
  list(
    value = "(((T-Tm)*(TM-T))/(((TM-Tm)/2)^2))^theta",  
    label = "Temperature", 
    tooltip = "(((T-Tm)*(TM-T))/(((TM-Tm)/2)^2))^theta",
    latex = "\\Bigg(\\frac{(T-T_m)\\cdot(T_M-T)}{\\Big(\\frac{T_M-T_m}{2}\\Big)^2}\\Bigg)^{\\theta}"
  ),
  list(
    value = "(2*(1+beta)*((T-To)/(To-TM)))/(((T-To)/(To-TM))**2+2*beta*((T-To)/(To-TM))+1)",
    label = "Temperature Duarte opt",
    tooltip = "(2*(1+beta)*((T-To)/(To-TM)))/(((T-To)/(To-TM))**2+2*beta*((T-To)/(To-TM))+1)",
    latex = "\\frac{2\\cdot(1+\\beta)\\cdot\\frac{T-T_o}{T_o-T_M}}{\\Big(\\frac{T-T_o}{T_o-T_M}\\Big)^2+2\\cdot\\beta\\cdot\\frac{T-T_o}{T_o-T_M}+1}"
  ),
  list(
    value = "(((T-Tm)*(TM-T))/((To-Tm)*(TM-To)))^theta",
    label = "Temperature opt",
    tooltip = "(((T-Tm)*(TM-T))/((To-Tm)*(TM-To)))^theta)",
    latex = "\\Bigg (\\frac{(T-T_m) \\cdot (T_M-T)}{(T_o-T_m) \\cdot (T_M-T_o)} \\Bigg)^{\\theta}"
  ),
  list(
    value = "(((T-Tm)*(TM-T))/((To-Tm)*(TM-To)))^((To-Tm)/(TM-To))",
    label = " Temperature opt m-M",
    tooltip = "(((T-Tm)*(TM-T))/((To-Tm)*(TM-To)))^((To-Tm)/(TM-To))",
    latex = "\\Bigg (\\frac{(T-T_m) \\cdot (T_M-T)}{(T_o-T_m) \\cdot (T_M-T_o)} \\Bigg)^{\\frac{To-Tm}{TM-To}}"
  ),
  list(
    value = "exp(-2.3*((T-To)/(Tx-To))^2)",
    label = "Temperature Tx",
    tooltip = "exp(-2.3*((T-To)/(Tx-To))^2)",
    latex = " e^{-2.3\\cdot\\left(\\frac{T-T_o}{T_x-T_o}\\right)^2}"
  ),
  list(
    value = "exp(-((T-To)/sigmat)^2)",
    label = "Temperature Gaussian",
    tooltip = "exp(-((T-To)/sigmat)^2)",
    latex = " e^{-\\left(\\frac{T-T_o}{\\sigma_t}\\right)^2}"
  ),
  list(
    value = "exp(-((S-So)/sigma)^2)",
    label = "Salinity Gaussian",
    tooltip = "exp(-((S-So)/sigma)^2)",
    latex = " e^{-\\left(\\frac{S-S_o}{\\sigma}\\right)^2}"
  ),
  list(
    value = "(S-Sm)/(S-Sm+kS)",
    label = "Salinity Monod (with min salinity)",
    tooltip = "(S-Sm)/(S-Sm+kS)",
    latex = "\\frac{S-S_m}{S-S_m+k_S}"
  ),
  list(
    value = "(1-((S-So)/(Sx-So))^m)",
    label = " Salinity Sx",
    tooltip = "(1-((S-So)/(Sx-So))^m)",
    latex = "\\left(1-\\left(\\frac{S-S_o}{S_x-S_o}\\right)^m\\right)"
  ),
  list(
    value = "((1e-6)*exp(epsilon*A))/(1+(1e-6)*(exp(epsilon*A)-1))",
    label = "Frond loss",
    tooltip = "((1e-6)*exp(epsilon*A))/(1+(1e-6)*(exp(epsilon*A)-1))",
    latex = "\\frac{10^{-6} \\cdot e^{\\epsilon \\cdot A}}{1+10^{-6} \\cdot (e^{\\epsilon \\cdot A}-1)}"
  ),
  list(
    value = "(aWC*(1-exp(-U/U0))+bWC)",
    label = "Water current",
    tooltip = "(aWC*(1-exp(-U/U0))+bWC)",
    latex = "\\Big(a_{WC} \\cdot (1-e^{-\\frac{U}{U_0}})+b_{WC}\\Big)"
  ),
  list(
    value = "nu20*thetaresp^(T-20)",
    label = " Respiration",
    tooltip = "nu20*thetaresp^(T-20)",
    latex = "\\nu_{20} \\cdot \\theta_{resp}^{T-20}"
    )
)
expr_list_ODEs <- c(variable_list_expressions_ODEs, environmental_list_ODEs)
# -------------------------------------------------
# Parameter default values
# -------------------------------------------------
default_param_values_ODEs  <- list(
  B = 0.006,
  Nit = 0.01754,
  mu_max = 0.1944, 
  mu0 = 0.2377,
  mu1 = 0.30396,
  mu2 = 7.1337,
  QmN = 0.012156,
  QmP = 0.01,
  vN0 = 0.34167,
  vN1 = 4.3839,
  vN2 = 9.8198,
  vP0 = 0.3,
  vP1 = 4.3,
  vP2 = 9.8,
  kNO3 = 0.010089, 
  kiNO3 = 0.005,
  ki = 2,
  kNit = 0.010089, 
  kPO4 = 0.01,
  kNH4 = 0.01,
  I = 25.44,
  NO3 = 0.01754,
  PO4 = 0.001,
  NH4 = 0.001,
  QN = 0.03,
  QP = 0.0002,
  DO = 1,
  C = 0.01,
  kI = 80,
  kdz = 0.01,
  z = 0.35,
  Io =  149.85,
  ka = 0.04,
  A = 0.000014864175,
  HWC = 10,
  T = 15.192,
  Tm = 5,
  TM = 20,
  To = 14,
  Tx = 5,
  sigmat = 4,
  theta = 3.5,
  beta = 3,
  S = 34.7743,
  So = 34.7,
  Sm = 15,
  Sx = 15,
  kS = 12,
  sigma = 4,
  epsilon = 2.2,
  aWC = 0.72,
  bWC = 0.28,
  U0 = 0.045,
  U = 0.058,
  nu20 = 0.066,
  thetaresp = 1.047
)

# -------------------------------------------------
# Parameter classification
# -------------------------------------------------
biogeo_names <- c("mu_max","mu0", "mu1", "QmN", "QmP", "vN0", "vN1", "vP0", "vP1", "kNO3", "kPO4", "kNH4", "kNit", "kiNO3", "ki")
base_inputs <- c("I", "T", "S", "U", "N", "P", "A")
env_names    <- c("mu2", "vN2", "vP2", "kI", "k0", "k1", "z", "kdz", "Io", "Tm", "TM", "To", "Tx",
                  "sigmat", "theta", "beta", "So", "Sx", "Sm", "kS", "sigma",
                  "ka", "HWC", "epsilon", "U0", "aWC", "bWC", "nu20", "thetaresp", "kd_light","nu20", "thetaresp")

# -------------------------------------------------
# Parameter description
# -------------------------------------------------
param_descriptions <- list(
  "mu_max" = "Maximum growth rate (1/day)",
  "mu0" = "Growth rate in darkness (1/day)",
  "mu1" = "Light-dependent growth rate (1/day)",
  "mu2" = "Half light half saturation constant (µmol photons/(m²s))",
  "QmN" = "Minimum nitrogen concentration required for survival (g/L)",
  "vN0" = "Nitrogen absorption rate when there is no light available (gN/((g DW)*day))",
  "vN1" = "Nitrogen absorption rate (gN/((g DW)*day))",
  "vN2" = "Light half saturation constant (µmol photons/(m²s))",
  "kNO3" = "Half saturation constant for nitrate (g/L)",
  "kNit" = " (gN)",
  "kPO4" = "Half saturation constant for phosphate (g/L)",
  "QmP" = "Minimum phosphorus concentration required for survival (g/L)",
  "vP0" = "Phosphorus absorption rate when there is no light available (gP/((g DW)*day))",
  "vP1" = "Phosphorus absorption rate (gP/((g DW)*day))",
  "vP2" = "Light half saturation constant (µmol photons/(m²s))",
  "B"   = "Biomass (g)",
  "I"   = "Incident light intensity (µmol photons/(m²s))",
  "NO3" = "Nitrate concentration (g/L)",
  "PO4" = "Phosphate concentration (g/L)",
  "NH4" = "Ammonium concentration (g/L)",
  "kNH4" = "Half saturation constant for ammonium (g/L)",
  "Nit"  = "Nitrogen  (gN)",
  "QN"  = "Nitrogen quota  (gN/(g DW))",
  "QP"  = "Phosphorus quota (gP/(g DW))",
  "C"   = "Carbon reserves (gC/(g DW))",
  "A"   = "Frond area (m²)",
  "z" = "Depth (m)",
  "kI" = "Light half saturation constant (µmol photons/(m²s))",
  "kd_light" = "Attenuation light coefficient (1/m)",
  "I" = "Incident light intensity (µmol photons/(m²s))",
  "Io" = "Optimum light intensity (µmol photons/(m²s))",
  "T" = "Water temperature (°C)",
  "Tm" = "Minimum water temperature (°C)",
  "TM" = "Maximum water temperature (°C)",
  "To" = "Optimal water temperature (°C)",
  "Tx" = "Tm/TM water temperature (°C)",
  "theta" = "Asymmetry parameter for temperature response (unitless)",
  "beta" = "Adjustment parameter for temperature function (unitless)",
  "S" = "Water salinity (PSU)",
  "So" = "Optimal water salinity (PSU)",
  "Sm" = "Minimum water salinity (PSU)",
  "Sx" = "Sm/SM water salinity (PSU)",
  "kS" = "Half saturation constant for salinity (PSU)",
  "sigma" = "Tolerance to salinity deviation (PSU)",
  "sigmat" = "Tolerance to temperature deviation (°C)",
  "HWC" = "Water column height (m)",
  "ka" = "Biomass light absorption (m²/g)",
  "epsilon" = "Frond erosion parameter (1/m²)",
  "U" = "Water current speed (m/s)",
  "U0" = "Current speed at which the uptake is 65% of optimal speed (m/s)",
  "aWC" = "Constant term (unitless)",
  "bWC" = "Constant term (uptake for slow currents)",
  "nu20" = "Specific rate of biomass losses(1/day)", 
  "thetaresp" = "Empirical coefficient (unitless)"
)

# -------------------------------------------------
# Unit definition
# -------------------------------------------------
# Define base units
base_units <- c(
  g = 0,
  gN = 0,
  gP = 0,
  gC = 0,
  L = 0,
  day = 0,
  C = 0,          # degrees Celsius
  m = 0,
  s = 0,
  umolphotons = 0,
  PSU = 0
)

make_unit <- function(...) {
  u <- base_units
  args <- list(...)
  
  for (n in names(args)) {
    if (!n %in% names(u)) {
      stop(paste("Unknown unit:", n))
    }
    u[n] <- args[[n]]
  }
  u
}

unitless <- function() base_units
units <- list(
  x      = make_unit(g=1),
  B      = make_unit(g=1),
  NO3    = make_unit(g=1, L=-1),
  Nit    = make_unit(gN=1),
  NH4    = make_unit(g=1, L=-1),
  PO4    = make_unit(g=1, L=-1),
  mu_max = make_unit(day=-1),
  mu0 = make_unit(day=-1),
  mu1 = make_unit(day=-1),
  mu2 = make_unit(umolphotons=1, m=-2, s=-1),
  kNit   = make_unit(gN=1),
  kNO3   = make_unit(g=1, L=-1),
  kNH4   = make_unit(g=1, L=-1),
  kPO4   = make_unit(g=1, L=-1),
  QmN   = make_unit(gN=1, g=-1),
  vN0   = make_unit(gN=1, g=-1, day=-1),
  vN1   = make_unit(gN=1, g=-1, day=-1),
  vN2   = make_unit(umolphotons=1, m=-2, s=-1),
  QmP   = make_unit(gP=1, g=-1),
  vP0   = make_unit(gP=1, g=-1, day=-1),
  vP1   = make_unit(gP=1, g=-1, day=-1),
  vP2   = make_unit(umolphotons=1, m=-2, s=-1),
  z   = make_unit(m=1),
  kI  = make_unit(umolphotons=1, m=-2, s=-1),
  I   = make_unit(umolphotons=1, m=-2, s=-1),
  kd_light = make_unit(m=-1),
  Io  = make_unit(umolphotons=1, m=-2, s=-1),
  kdz   = make_unit(m=-1),
  T   = make_unit(C=1),
  Tm   = make_unit(C=1),
  TM   = make_unit(C=1),
  To   = make_unit(C=1),
  Tx     = make_unit(C=1),
  theta = unitless(),
  beta = unitless(),
  S    = make_unit(PSU=1),
  So   = make_unit(PSU=1),
  Sx     = make_unit(PSU=1),
  Sm   = make_unit(PSU=1),
  kS = make_unit(PSU=1),
  sigma = make_unit(PSU=1),
  sigmat   = make_unit(C=1),
  A    = make_unit(m=2),
  HWC  = make_unit(m=1),
  ka     = make_unit(m=2, g=-1),
  epsilon = make_unit(m=-2),
  U    = make_unit(m=1, s=-1),
  U0   = make_unit(m=1, s=-1),
  aWC  = unitless(),
  bWC  = unitless(),
  QN   = make_unit(gN=1, g=-1),
  QP   = make_unit(gP=1, g=-1),
  C    = make_unit(gC=1, g=-1),
  nu20 = make_unit(day=-1),
  thetaresp = unitless()
)
