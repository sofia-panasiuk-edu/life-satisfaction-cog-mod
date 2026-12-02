# Life Satisfaction Response Cognitive Modelling (Pilot)

Note that these analyses files and pilot data are being used to set up the analysis pipeline for the full data analysis. 

Sharepoint: https://utoronto.sharepoint.com/:f:/r/sites/001T_ASPSYPopulationWellbeingLab/Shared%20Documents/5.%20Member%20Storage/Sofia%20Panasiuk/Projects/Dissertation/07.%20%20Chapter%204%20(Life%20Satisfaction%20Response%20Model)?d=wc2d26f2328b747f5a07a2d894c5a94c8&csf=1&web=1&e=MkG8sI

Github: https://github.com/sofia-panasiuk-edu/life-satisfaction-cog-mod 

## 1. Experiment File

jatos-experiment-file --> HTML and Javascript files to run the experiment 

    Contains: 
    "experiment-data.js" stores survey prompts and experiment configuration data
    "experiment.js" runs experiment flow, timing, and participant interactions
    "hand_placement.jpeg" illustrates suggested hand placement for the keyboard task
    "keyboard.png" shows the keys to be used during the experiment
    "ls_experiment.html" provides the main life-satisfaction experiment interface
    "styles.css defines layout and visual styling for experiment pages

These files can be used to replicate the experiment.

## 2. Data Cleaning

Codebook (Pilot): cleaned_pilot_data_codebook.csv

data-cleaning.R --> used to clean raw data from SONA online experiment
  
    Generates: 
    "cleaned_pilot_data.csv" containing cleaned data with only fast outliers removed 
    "cleaned_pilot_data_3sd.csv" containing cleaned data with both fast and slow outliers removed (sensitivity analysis)
    "cleaned_anon_pilot_data.csv" contains cleaned and anonymized data with only fast outliers removed
       
These data are used in all subsequent main and sensitivity analyses. 
    
## 3. Bayesian hierarchical joint model of ordinal responses and reaction times
   
SA_model.stan --> Stan implementation of a Bayesian hierarchical joint ordinal-response and reaction-time model, adapted from the single-accumulator model of Kang et al. (2023), for pilot-data fitting.

SA_model --> compiled CmdStan executable generated from SA_Kang_etal_joint.stan, used to run model fitting.

## 4. Prior Predictive Checks + Model Fitting 
   
pilot-fitting.R --> Prepares the pilot data for Stan, runs prior-predictive checks, fits the joint single-accumulator Stan model with CmdStan, and produces diagnostics and posterior summaries to use as priors for parameter recovery and full analysis. 
