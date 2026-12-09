# Effects of School Accountability Ratings on Intradistrict Resource Allocation in North Carolina: An RDD Approach

Final project for STAT5200: Applied Econometrics 1 (Fall 2026), Saumya Seth.

Do North Carolina schools that just received a lower accountability rating in 2021–22 see a different change in per-pupil spending from FY2022 to FY2023 than schools that just avoided it? I use regression discontinuity designs at two cutoffs:

- the **C/D cutoff** of the School Performance Grade (SPG) score (55), a composite of 80% achievement and 20% growth, and
- the **"exceeded growth" cutoff** of the EVAAS growth score (85).

A school is labeled **low-performing** if it receives a D or F SPG grade and does not exceed expected growth. The two cutoffs split schools into four groups:

|   | Exceeded growth | Did not exceed growth |
|------------------------|------------------------|------------------------|
| **C or above SPG** | Higher grade<br>Higher growth | Higher grade<br>Lower growth |
| **D or F SPG** | Lower grade<br>Higher growth | Lower grade<br>Lower growth<br>(*Labeled low-performing*) |

I compare neighboring groups across one cutoff at a time:

| Comparison | Cutoff | Low-performing label at stake? |
|------------------------|------------------------|------------------------|
| 1\. C or above schools: exceeded vs. did not exceed growth | Growth | No |
| 2\. Schools that exceeded growth: C vs. D | C/D SPG | No |
| 3\. Schools that did not exceed growth: C vs. D | C/D SPG | Yes |
| 4\. D or F schools: exceeded vs. did not exceed growth | Growth | Yes |

**Main result:** across 2,248 traditional public schools, none of the four comparisons shows a statistically significant discontinuity at the 5% level in the change in total per-pupil spending.

## Data

Both data sources are public:

- [**NCDPI School Report Cards**](https://www.dpi.nc.gov/data-reports/school-report-cards/school-report-card-resources-researchers): 2024–25 release, which includes 2021–22 data
- [**NCES School-Level Finance Survey**](https://nces.ed.gov/ccd/files.asp#Fiscal:1,LevelId:7,Page:1): Fiscal Years 2022 and 2023
