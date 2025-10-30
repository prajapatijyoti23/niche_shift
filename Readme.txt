This repository contains the data and R scripts used to generate the analyses and figures in the manuscript 
titled "Biogeography and residence time influence the climatic niche shift of invasive plants in India".

#################################################### Folder Structure ####################################################
├── Figure 2/
│   ├── nens_1.csv						(data)		
│   ├── script.R						(R script)	
│   └── equsim1.tiff						(output)
│
├── Figure 3 & 4, Table A.3, Table A.4/
│   ├── coue_duration.csv					(data)
│   ├── coue_gf.csv						(data)
│   ├── coue_habitat.csv					(data)
│   ├── coue_ip.csv						(data)
│   ├── coue_native.csv						(data)
│   ├── coue_naturalized.csv					(data)
│   ├── coue_uses.csv						(data)
│   ├── Descriptive analysis 2.R				(R script)
│   └── Result.xlsx						(output)
│   
│
├── Figure 5/
│   ├── coue_analysis.csv					(data)
│   ├── regression_expansion.R					(R script)
│   ├── regression_unfilling.R					(R script)
│   └── Others							(output)
│
├── Figure A.1, Table A.1/
│   ├── coue_analysis.csv					(data)
│   ├── Expansion_Regression_VIP_PD_weighted.Rmd		(R script) 
│   ├── Stability_Regression_VIP_PD_weighted.Rmd		(R script)
│   ├── Unfilling_Regression_VIP_PD_weighted.Rmd		(R script)
│   └── Others							(output)
│
│
├── Figure 1 & 6, Table A.2, A.5, A.6 & A.7/
│   ├── Expansion/
│   │		├── coue_analysis.csv				(data)
│   │		├── expansion.Rmd				(R script)
│   │		└── Others					(output)
│   ├── Stability/
│   │		├── coue_analysis.csv				(data)
│   │		├── stability.Rmd				(R script)
│   │		└── Others					(output)
│   ├── Unfilling/
│   │		├── coue_analysis.csv				(data)
│   │		├── unfilling.Rmd				(R script)
│   │		└── Others					(output)
├── Readme.txt



#################################################### Requirements #################################################### 
All analyses were conducted in R version 4.4.2. 
# In R, run this in your console of every R script file:
>> sessionInfo()

# Then save it to a file:
>> sink("session_info.txt")
>> sessionInfo()
>> sink()

# A full list of packages and versions used in each of the analysis is provided in `session_info.txt`. 
This ensures reproducibility of the computing environment.


####################################################  Folder Descriptions & Instructions #################################################### 

########## Figure 2/ ##########
Contents:
nens_1.csv: is a CSV file created from descriptive analysis of equivalency and similarity test performed in Descriptive analysis 2.R.
The CSV file is used to produce figure 2

script.R: Run the code in file. It will generates Figure 2

equsim1.tiff: Figure 2 is the Distribution of invasive alien plant species across three categories of niche equivalency and 
similarity: niches are – 1) not equivalent and not significantly conserved (NENS), 2) not significant in the equivalency 
test and not significantly conserved (NSNS), and 3) not significant in the equivalency test and significantly conserved (NSS).

----To Reproduce----

Open script.R in RStudio

You will find the following syntax
>>setwd('D:/Figure 3')

Change the directory accordingly as your system where you have saved your folders
>>setwd('ABC:/Figure 3')

Run the script. Output image (Figure 2) will be saved in folder Figure 2

########## Figure 3 & 4, Table A.3, Table A.4/ ##########
Contents:
coue_duration.csv: The CSV file is used to analyse the categories of duration.
 >>Variables of interest: expansion	stability	unfilling	D.overlap	equivalency.test	similarity.test		Duration

coue_gf.csv: The CSV file is used to analyse the categories of Growth form.
 >>Variables of interest: expansion	stability	unfilling	D.overlap	equivalency.test	similarity.test		GrowthForm

coue_habitat.csv:  The CSV file is used to analyse the categories of Habitat.
 >>Variables of interest: expansion	stability	unfilling	D.overlap	equivalency.test	similarity.test		habitat.level1

coue_ip.csv: The CSV file is used to analyse the categories of Introduction pathways.
 >>Variables of interest: expansion	stability	unfilling	D.overlap	equivalency.test	similarity.test		Introduction_pathways

coue_native.csv: The CSV file is used to analyse the categories of Native range.
 >>Variables of interest: expansion	stability	unfilling	D.overlap	equivalency.test	similarity.test		LEVEL1_NAM

coue_naturalized.csv: The CSV file is used to analyse the categories of Naturalized range.
 >>Variables of interest: expansion	stability	unfilling	D.overlap	equivalency.test	similarity.test		LEVEL1_NAM

coue_uses.csv: The CSV file is used to analyse the categories of Uses range.
 >>Variables of interest: expansion	stability	unfilling	D.overlap	equivalency.test	similarity.test		Uses.level1


Descriptive analysis 2.R: In the R script,
				1) The Distribution of invasive alien plant species across three categories of niche 
				equivalency and similarity: niches are – 1) not equivalent and not significantly conserved 
				(NENS), 2) not significant in the equivalency test and not significantly conserved (NSNS), 
				and 3) not significant in the equivalency test and significantly conserved (NSS) were evaluated.
				2) Descriptives and comparative analysis of the niche estimates (overlap, expansion, 
				unfilling and stability) between the categories of seven variables were conducted. 
				3) The posthoc comparison were conducted to identify the significant differences 
				(at p<0.05 level) between categories. 
				4) Comparative analysis of three niche estimates (overlap, expansion and unfilling) 
				between categories of five categorical variables (A: Duration, B: Growth form, 
				C: Introduction pathway, D: Habitat, E: Use) were conducted.
				5) Comparative analysis of three niche estimates (overlap, expansion and unfilling)
				between nine botanical continents where the invasive alien plant species of India 
				are native and naturalized.
				
Result.xlsx: In the file, we have manually imputed all the values of descriptive and comparative analysis.
		Sheet1 (EQ-SIM test): The Distribution of invasive alien plant species across three categories of niche 
					equivalency and similarity between the categories of seven variables.
		Sheet2 (Overlap): The values of descriptives and comparative analysis of the overlap between the 
					categories of seven variables are imputed in the sheet2.
		Sheet3 (Expansion): The values of descriptives and comparative analysis of the expansion between 
					the categories of seven variables are imputed in the sheet3.
		Sheet4 (Stability): The values of descriptives and comparative analysis of the stability between
					the categories of seven variables are imputed in the sheet4.
		Sheet3 (Unfilling): The values of descriptives and comparative analysis of the unfilling between 
					the categories of seven variables are imputed in the sheet5.

----To Reproduce----

Open Descriptive analysis 2.R in RStudio

You will find the following syntax
>>setwd("D:/Descriptive analysis")

Change the directory accordingly as your system where you have saved your folders
>>setwd('ABC:/Descriptive analysis')

Run each syntax to get the values of descriptive and comparative analysis in the script. To identify the test, test names are provided in comments.
Figure 3 and Figure 4 are the visual representation of the values of descritpive and comparative analysis in Table A.3 and Table A.4.

########## Figure 5/ ##########
Contents:
coue_analysis.csv: The CSV file is used to perform the Machine Learning Analysis.
 >>Variables of interest: expansion	stability	unfilling	GrowthForm	Duration	PlantHeight	SeedWeight	SLA	Intro.path	MRT	Nat.Range	Natu.Range	
			Habitat		Uses 

regression_expansion.R and regression_unfilling.R: The R script performs a comparative machine learning analysis to assess the influence of biotic and abiotic variables on the niche 
						estimates of invasive plant species. The key niche estimates evaluated include expansion, and unfilling, respectively.
			
			Input:
				Seven CSV files in descriptive analysis (one for each categorical variable) preprocessed for machine learning inputs using 
				class counts.

				The CSV coue_analysis.csv includes the response variable (niche estimate: expansion, unfilling) and the remaining are 
				predictor variable (categorical classes converted to numeric features).
				
				This script uses a pre-selected best-performing model (based on prior model comparison using Mean Squared Error).
				
				The chosen model is used consistently across:

					Variable importance analysis

					Partial dependence plot (PDP) interpretation
				
					The linear regression models fitted for each important variable

				Note: Model selection was done separately and is not part of this script.
			

Outputs Generated:
	(A, H) Variable Importance Plot: Visual representation of how each biotic or abiotic factor contributes to 
	explaining Expansion (A) and Unfilling (H). Variables exceeding the 50% threshold are highlighted in red.

	(B–G, I–J) Partial Dependence Plots (PDPs): Show the relationship between niche estimates and each important 
	variable (those in red):

	(B–G): PDPs for Expansion

	(I–J): PDPs for Unfilling
	Each plot also includes: 
		Estimates of a fitted linear regression line
		Confidence interval
		P-value of the slope printed below
	Note: Each plot and values were generated separately. And combined them in the powerpoint for visual
	representation of the entire machine learning analysis.

----To Reproduce----

Open regression_expansion.R in RStudio

You will find the following syntax
>>setwd('D:/ML analysis')

Change the directory accordingly as your system where you have saved your folders
>>setwd('ABC:/ML analysis')

Run the script. Outputs images and csv files with pdp quantitative assessment values will be saved in folder ML analysis.

Smilarly follow for other Rmd file.

########## Figure A.1, Table A.1/ ##########
Contents:
coue_analysis.csv: The CSV file is used to perform the Machine Learning Analysis.
 >>Variables of interest: expansion	stability	unfilling	GrowthForm	Duration	PlantHeight	SeedWeight	SLA	Intro.path	MRT	Nat.Range	Natu.Range	
			Habitat		Uses 

Expansion_Regression_VIP_PD_weighted.Rmd, Stability_Regression_VIP_PD_weighted.Rmd and Unfilling_Regression_VIP_PD_weighted.Rmd :
		These are the R markdown files with R scripts in it. The three R script perform a comparative machine 
		learning analysis to assess the influence of biotic and abiotic variables on the niche estimates of invasive plant 
		species. The key niche estimates evaluated include expansion, stability, and unfilling, respectively.
			Input:
				Seven CSV files in descriptive analysis (one for each categorical variable) preprocessed for machine learning inputs using 
				class counts.

				The CSV coue_analysis.csv includes the response variable (niche estimate: expansion, stability, and unfilling) and the remaining are 
				predictor variable (categorical classes converted to numeric features).
				
		Seven regression-based machine learning algorithms were implemented in Table A.1.
		For each model:

			100 runs were performed to obtain a distribution of Mean Squared Error (MSE) values.

			The average MSE across runs was used to compare model performance.

			The model with the lowest MSE was selected for interpretation.
			
		It generates a point plot comparing the average Mean Squared Error (MSE) values across seven machine learning models for three 
		niche estimates: Expansion, Stability, and Unfilling.
Output:
	The final point plot visualizes the average MSE for each model and niche estimate (from three R script files), while the best model (lowest MSE). In 
	Figure A.1 for each niche is highlighted in power point, making it easy to identify which model performed best on each response.

----To Reproduce----

Open Expansion_Regression_VIP_PD_weighted.Rmd in RStudio

You will find the following syntax
>>setwd("D:/ML model comparison")

Change the directory accordingly as your system where you have saved your folders
>>setwd('ABC:/ML model comparison')

Run the script. Outputs images will be saved in folder ML model comparison.

Smilarly follow for other two Rmd files.
########## Figure 1 & 6, Table A.2, A.5, A.6 & A.7/ ##########

	##### Expansion/ ##### or ##### Stability/ ##### or ##### Unfilling/ ##### 
Contents:
coue_analysis.csv: The CSV file is used to perform the Mediation Analysis.
 >>Variables of interest: expansion	stability	unfilling	GrowthForm	Duration	PlantHeight	SeedWeight	SLA	Intro.path	MRT	Nat.Range	Natu.Range	
			Habitat		Uses 

expansion.Rmd/stability.Rmd/unfilling.Rmd:	These are the R markdown files with R scripts in it. This folder contains three R scripts that conduct 
		mediation analysis to evaluate how biotic and abiotic factors influence species niche 
		estimates: expansion, stability, and unfilling.

		These scripts were used to generate the values reported in the following supplementary tables:

			Table A.2: Hypothesised models (Model 1 shown as Figure 1 in main text)

			Table A.5: Likelihood ratio test (LRT) comparisons between the seven models

			Table A.6: Goodness-of-fit statistics (RMSEA, CFI, TLI, SRMR, etc.)

			Table A.7: Estimated path coefficients for direct, indirect, and total effects

		Note: All three scripts follow the same structure and logic — only the response variable differs.

		Input:
			Seven CSV files in descriptive analysis (one for each categorical variable) preprocessed for mediation analysis inputs using 
			class counts.

			The CSV coue_analysis.csv includes the response variable (niche estimate: expansion, stability, and unfilling) and the remaining are 
			predictor variable (categorical classes converted to numeric features).
			
			Seven mediation models are built using lavaan syntax, representing different hypothesised models.

			LRT tests to compare nested models (used in Table A.5)

			Fit statistics extracted for each model and evaluated direct, indirect, and total effects of variables (used in Table A.6)

			Significance levels highlighted (used in Table A.7)
Output:
	Outputs are saved as .csv files or printed to console for easy export into tables. In Figure 6, path estimate values for significant variables
	 were represented in the path model.

----To Reproduce----

Open expansion.Rmd in RStudio

You will find the following syntax
>>setwd("D:/Mediation analysis")

Change the directory accordingly as your system where you have saved your folders
>>setwd('ABC:/Mediation analysis')

Run the script. Outputs will be saved in .csv files.

Smilarly follow for other two Rmd files.

- /README.txt      → This file