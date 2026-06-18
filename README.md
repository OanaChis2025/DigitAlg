
# DigitAlg <img src="www/logo.PNG" align="right" width="110" />

DigitAlg is an online interactive platform for simulating macroalgae growth under different environmental conditions and nutrient availability scenarios. 
It allows users to explore system behavior through dynamic visualizations, compare alternative cultivation conditions, and perform perturbation
analysis to evaluate the influence of key parameters. DigitAlg enables model-based simulation and analysis without requiring advanced mathematical modeling 
knowledge.

---

## Overview

DigitAlg provides two simulation modes:

- 📊 Constant Environment: simulates macroalgae biomass growth assuming constant environmental conditions.

- ♻️ Changing Environment: simulates biomass dynamics under time-varying environmental conditions using ODE-based models and external input data.

---

## Authoring

The application was developed by the **Biosystems and Bioprocess Engineering Group (Bio2Eng)** at **IIM-CSIC (Vigo, Spain)**.

- **Oana-Teodora Chis** – Web developer
- **Eva Balsa-Canto** - Conceptualization

**Contact:** ochis@iim.csic.es

DigitAlg is a project in early development. To report any bug, please contact Oana-Teodora Chis (ochis@iim.csic.es).

---

## Requirements

To run locally:

- R (≥ 4.2 recommended)
- RStudio
- Internet connection (for deployment only)

Required R packages include:

```r
shiny
shinyjs
plotly
ggplot2
deSolve
dplyr
```

Install missing packages with:

```r
install.packages(c(
  "shiny",
  "shinyjs",
  "plotly",
  "ggplot2",
  "deSolve",
  "dplyr"
))
```

---

## Access

DigitAlg can be freely accessed from [https://digitalg.shinyapps.io/DigitAlg/](https://digitalg.shinyapps.io/DigitAlg/). 
No requirements other than internet connection from a web browser are necessary.


---

## Documentation

<p>
  <a href="www/Seaweed_growth_model.pdf" target="_blank">
     📄 Mathematical model documentation
  </a>
</p>

Tutorial videos:

- [📊 Constant Environment Simulation](www/constant_environment_video.mp4)
- [♻️ Changing Environment Simulation](www/changing_environment_video.mp4)

---