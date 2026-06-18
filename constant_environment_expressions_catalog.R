# -------------------------------------------------
# Biogeochemical expressions
# -------------------------------------------------
ss_vp_expr_list <- list(
  list(
    value = "x",
    label = "Biomass",
    tooltip = "B",
    latex = " B"
    ),
  list(
    value = "mu_max",
    label = "Growth rate",
    tooltip = "mu_max",
    latex = " \\mu_{max}"
    ),
  list(
    value = "NH4/(kNH4 + NH4)",
    label = "Ammonium",
    tooltip = "NH4/(kNH4 + NH4)",
    latex = " \\frac{NH4}{k_{NH4}+NH4}"
    ),
  list(
    value = "PO4/(kPO4 + PO4)",
    label = "Phosphate",
    tooltip = "PO4/(kPO4 + PO4)",
    latex = " \\frac{PO4}{k_{PO4}+PO4}"
    ),
  list(
    value = "NO3/(kNO3 + NO3)",
    label = "Nitrate",
    tooltip = "NO3/(kNO3 + NO3)",
    latex = " \\frac{NO3}{k_{NO3}+NO3}"
    ),
  list(
    value = "NO3/(kiNO3 + NO3 + ki*NH4)",
    label = "Nitrate inhibition",
    tooltip = "NO3/(kiNO3 + NO3 + ki*NH4)",
    latex = " \\frac{NO3}{ki_{NO3}+NO3+k_i \\cdot NH4}"
    )
)

# -------------------------------------------------
# Environmental functions
# -------------------------------------------------
ss_vp_expr_list2 <- list(
  list(
    value = "I/(kI+I)",
    label = "Light intensity Monod",
    tooltip = "I/(kI+I)",
    latex = " \\frac{I}{k_I+I}"
    ),
  list(
    value = "(I*exp(-kd_light*z))/(kI+I*exp(-kd_light*z))",  
    label = " Light intensity Monod depth",    
    tooltip = "I*exp(-kd_light*z)/(kI+I*exp(-kd_light*z))",
    latex = "\\frac{I\\cdot e^{-kd_{light} \\cdot z}}{k_I + I \\cdot e^{-kd_{light} \\cdot z}}"
    ),
  list(
    value = "(I/Io)*exp(1-I/Io)",
    label = "Light intensity exp",
    tooltip = "I/Io*exp(1-I/Io)",
    latex = " \\frac{I}{I_0} \\cdot e^{1-\\frac{I}{I_0}}"
    ),
  list(
    value = "((I*exp(-kd_light*z))/Io)*exp(1-(I*exp(-kd_light*z)/Io))",   
    label = " Light intensity exp depth", 
    tooltip = "((I*exp(-kd_light*z))/Io)*exp(1-(I*exp(-kd_light*z)/Io))",
    latex = "\\frac{I\\cdot e^{-kd_{light} \\cdot z}}{I_0} \\cdot e^{1-\\frac{I\\cdot e^{-kd_{light} \\cdot z}}{I_0}}"
    ),
  list(
    value = "(I*exp(-ka*z*(x/(A*HWC))))/(kI + I*exp(-ka*z*(x/(A*HWC))))", 
    label = " Light intensity (area) depth",  
    tooltip = "(I*exp(-ka*z*(B/(A*HWC))))/(kI + I*exp(-ka*z*(B/(A*HWC))))",
    latex = "\\frac{I\\cdot e^{-k_a \\cdot z \\cdot \\frac{B}{A \\cdot HWC}}}{k_I + I\\cdot e^{-k_a \\cdot z \\cdot \\frac{B}{A \\cdot HWC}}}"
    ),
  list(
    value = "(((T-Tm)*(TM-T))/( ((TM-Tm)/2) **2))^theta",  
    label = " Temperature", 
    tooltip = "(((T-Tm)*(TM-T))/( ((TM-Tm)/2) **2))^theta",
    latex = "\\Bigg (\\frac{(T-T_m) \\cdot (T_M-T)}{\\Big(\\frac{T_M-T_m}{2}\\Big)^2} \\Bigg)^{\\theta}"
    ),
  list(
    value = "(2*(1+beta)*((T-To)/(To-TM)))/(((T-To)/(To-TM))**2+2*beta*((T-To)/(To-TM))+1)",
    label = " Temperature Duarte opt",
    tooltip = "(2*(1+beta)*((T-To)/(To-TM)))/(((T-To)/(To-TM))**2+2*beta*((T-To)/(To-TM))+1)",
    latex = "\\frac{2\\cdot(1+\\beta)\\cdot\\frac{T-T_o}{T_o-T_M}}{\\Big(\\frac{T-T_o}{T_o-T_M}\\Big)^2+2\\cdot\\beta\\cdot\\frac{T-T_o}{T_o-T_M}+1}"
    ),
  list(
    value = "(((T-Tm)*(TM-T))/((To-Tm)*(TM-To)))^((To-Tm)/(TM-To))",
    label = " Temperature opt m-M",
    tooltip = "(((T-Tm)*(TM-T))/((To-Tm)*(TM-To)))^((To-Tm)/(TM-To))",
    latex = "\\Bigg (\\frac{(T-T_m) \\cdot (T_M-T)}{(T_o-T_m) \\cdot (T_M-T_o)} \\Bigg)^{\\frac{To-Tm}{TM-To}}"
    ),
  list(
    value = "(((T-Tm)*(TM-T))/((To-Tm)*(TM-To)))^theta",
    label = "Temperature opt",
    tooltip = "(((T-Tm)*(TM-T))/((To-Tm)*(TM-To)))^theta)",
    latex = "\\Bigg (\\frac{(T-T_m) \\cdot (T_M-T)}{(T_o-T_m) \\cdot (T_M-T_o)} \\Bigg)^{\\theta}"
  ),
  list(
    value = "(((T-Tm)*(TM-T))/((To-Tm)*(TM-To)))^{(To-Tm)/(TM-To)}",
    label = " Temperature opt M-m-o",
    tooltip = "(((T-Tm)*(TM-T))/((To-Tm)*(TM-To)))^{(To-Tm)/(TM-To)}",
    latex = "\\Bigg (\\frac{(T-T_m) \\cdot (T_M-T)}{(T_o-T_m) \\cdot (T_M-T_o)} \\Bigg)^{\\frac{T_o-T_m}{T_M-T_o}}"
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
    label = " Salinity Monod (with min salinity)",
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
    label = " Frond loss",
    tooltip = "((1e-6)*exp(epsilon*A))/(1+(1e-6)*(exp(epsilon*A)-1))",
    latex = "\\frac{10^{-6} \\cdot e^{\\epsilon \\cdot A}}{1+10^{-6} \\cdot (e^{\\epsilon \\cdot A}-1)}"
    ),
  list(
    value = "(aWC*(1-exp(-U/U0))+bWC)",
    label = " Water current",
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

# -------------------------------------------------
# Parameter default values
# -------------------------------------------------
ss_vp_default_param_values <- list(
  mu_max = 0.1944, #0.26,
  NH4 = 0.000041514,
  NO3 = 0.0010457,
  PO4 = 0.000005684038,
  kNH4 = 0.000190,
  kNO3 =  0.00035251,
  kiNO3 = 0.005,
  ki = 2,
  kPO4 = 0.02,
  I = 796,
  kI = 80,
  kd_light = 0.01,
  z = 0.35,
  Io =  149.85,
  ka = 0.04,
  A = 0.000014864175,
  HWC = 10,
  T = 15.192,
  Tm = 5,
  Tx = 5,
  TM = 20,
  To = 14,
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
biogeo_names_ss <- c("mu_max", "kNH4", "kNO3", "kiNO3", "kPO4", "ki", "kP")
input_names_ss <- c("NH4", "NO3", "PO4", "I", "T", "S", "U", "C", "N", "P", "A")
env_names_ss <- c("kI", "kd_light", "k0", "k1", "z", "Io", "Tm", "TM", "To", "Tx",
               "sigmat", "theta", "beta", "So", "Sm", "Sx", "kS", "sigma",
               "ka", "HWC", "epsilon", "U0", "aWC", "bWC", "nu20", "thetaresp")

# -------------------------------------------------
# Parameter description
# -------------------------------------------------
param_descriptions_ss <- list(
  "mu_max" = "Maximum growth rate (1/day)",
  "kNH4" = "Half saturation constant for ammonium (g/L)",
  "kNO3" = "Half saturation constant for nitrate (g/L)",
  "kiNO3" = "Half saturation constant for nitrate (g/L)",
  "kPO4" = "Half saturation constant for phosphate (g/L)",
  "kP" = "Half saturation constant for phosphorus (g/L)",
  "ki" = "Inhibition constant for ammonium (unitless)",
  "kd_light" = "Attenuation light coefficient (1/m)",
  "z" = "Depth (m)",
  "NH4" = "Ammonium concentration (g/L)",
  "NO3" = "Nitrate concentration (g/L)",
  "PO4" = "Phosphate concentration (g/L)",
  "kI" = "Light half saturation constant (µmol photons/(m²s))",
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
  "A" = "Initial seaweed area (m²)",
  "HWC" = "Water column height (m)",
  "ka" = "Biomass light absorption (m²/g)",
  "epsilon" = "Frond erosion parameter (1/m²)",
  "U" = "Water current speed (m/s)",
  "U0" = "Current speed at which uptake is 65% of optimal (m/s)",
  "aWC" = "Constant term (unitless)",
  "bWC" = "Constant term (uptake for slow currents) (unitless)",
  "C" = "Carbon (g/m²)",
  "N" = "Nitrogen (g/m²)",
  "P" = "Phosphorus (g/m²)",
  "nu20" = "Specific rate of biomass losses (1/day)", 
  "T20" = "20 (°C)",
  "thetaresp" = "Empirical coefficient (unitless)"
)

# -------------------------------------------------
# Unit definition
# -------------------------------------------------
base_units_ss <- c(
  g = 0,
  L = 0,
  day = 0,
  C = 0,          # degrees Celsius
  m = 0,
  s = 0,
  umolphotons = 0,
  PSU = 0
)

unitless <- function() base_units_ss

make_unit_ss <- function(...) {
  u <- base_units_ss
  args <- list(...)
  
  for (n in names(args)) {
    if (!n %in% names(u)) {
      stop(paste("Unknown unit:", n))
    }
    u[n] <- args[[n]]
  }
  u
}

units_ss <- list(
  x      = make_unit_ss(g=1),
  mu_max = make_unit_ss(day=-1),
  NO3    = make_unit_ss(g=1, L=-1),
  NH4    = make_unit_ss(g=1, L=-1),
  PO4    = make_unit_ss(g=1, L=-1),
  kNO3   = make_unit_ss(g=1, L=-1),
  kiNO3  = make_unit_ss(g=1, L=-1),
  kNH4   = make_unit_ss(g=1, L=-1),
  kPO4   = make_unit_ss(g=1, L=-1),
  kP     = make_unit_ss(g=1, L=-1),
  ki     = unitless(),
  kd_light   = make_unit_ss(m=-1),
  z      = make_unit_ss(m=1),
  kI     = make_unit_ss(umolphotons=1, m=-2, s=-1),
  I      = make_unit_ss(umolphotons=1, m=-2, s=-1),
  Io     = make_unit_ss(umolphotons=1, m=-2, s=-1),
  T      = make_unit_ss(C=1),
  T20    = make_unit_ss(C=1),
  Tm     = make_unit_ss(C=1),
  TM     = make_unit_ss(C=1),
  To     = make_unit_ss(C=1),
  Tx     = make_unit_ss(C=1),
  theta  = unitless(),
  beta   = unitless(),
  S      = make_unit_ss(PSU=1),
  So     = make_unit_ss(PSU=1),
  Sx     = make_unit_ss(PSU=1),
  Sm     = make_unit_ss(PSU=1),
  kS     = make_unit_ss(PSU=1),
  sigma  = make_unit_ss(PSU=1),
  sigmat = make_unit_ss(C=1),
  A      = make_unit_ss(m=2),
  HWC    = make_unit_ss(m=1),
  ka     = make_unit_ss(m=2, g=-1),
  epsilon = make_unit_ss(m=-2),
  U      = make_unit_ss(m=1, s=-1),
  U0     = make_unit_ss(m=1, s=-1),
  aWC    = unitless(),
  bWC    = unitless(),
  thetaresp = unitless(),
  nu20   = make_unit_ss(day=-1),
  C      = make_unit_ss(g=1, m=-2),
  N      = make_unit_ss(g=1, m=-2),
  P      = make_unit_ss(g=1, m=-2),
  nu20   = make_unit_ss(day=-1),
  thetaresp = unitless()
)


