# Supported in Class, Bullied by Peers?

I’m sharing the [paper](paper.pdf) and analysis code here so others can read the project and run the analysis.

**Question and method.** Is frequent bullying more common among children with a current special education plan? I compared caregiver reports for children aged 6 to 17 who had a plan at the time of the survey or had never had one. I used survey weights and accounted for age and family background.

**Data.** The included CSV contains the columns used from the U.S. Census Bureau’s 2025 National Survey of Children’s Health public-use file. [Source data and codebook](https://www.census.gov/programs-surveys/nsch/data/datasets/nsch2025.html)

**Run the code.** In R, install `survey`, `ggplot2`, and `jsonlite`. Then run these commands from the project folder.

```sh
Rscript code/1_analysis.R
Rscript code/2_figures.R
```

The code is available under the [MIT License](LICENSE).
