# Commercialisation of Health and Care
A repo to hold the code, data, and figures, produced by my project evaluating the organisational structure of commercial healthcare firms in England

**Overview**

This project ultimately aims to analyse the companies, individuals, and finances involved in corporate delivery of heathcare.

I am scraping officer, comapny and accounting data from Companies House to build a data resource capable of analysing the health-care market at large, and in the granular.

**Progress and next steps**

Edit: 16/01/26 I have cleaned officer data and company data identifying the 400k firms and 450k directors involved in healthcare. We have a working parser to download companies' annual accounts pdfs, identify the balance sheet and extract all accounting lines from it.

Next steps: a) add a text parser to the extractor to classify each accounting line. b) add a checkpoint, that compares previous year values to the current year values in last years' accounts to check for compatibility. c) run it on a large powerful vitual environment.

**Repo Structure**

 - Code: code to pull data and analyse data in the code folder
 - Data: Most of the data is currently too big or too diffuse to upload - however all data can be recreated by running the scraping code in this repo
 - Figures: early figures describing the data

---

## Current data resource

<p align="center">
  <img src="https://raw.githubusercontent.com/BenGoodair/commercialisation_care/main/Figures/data_description.png"  />
</p>


---

