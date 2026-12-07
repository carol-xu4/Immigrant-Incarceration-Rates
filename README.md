# Immigrant Incarceration Rates?

### Manhattan Institute Analysis
[A Better Way to Measure Immigrant Crime Rates](https://manhattan.institute/article/a-better-way-to-measure-immigrant-crime-rates?utm_source=aristos&utm_medium=email&utm_campaign=minewsletters-miweekly&vcrmiid=3f64af8e-108f-40a0-ae95-683cee7f0634&vcrmeid=MzYyNjQ3NTMuNzJlZDAxYzI0ZDM3ODViZmVmNTM5MGI3NjcwZjAyN2YzZWJhMWEzYw)

### Pulling the same sample
How much does MI's conclusions depend on the authors' sample restrictions?
- **Source:** IPUMS USA, ACS 1-year samples, 2006-2024
- **Cases:** Males, ages 18-54
- **Incarceration Proxy:** living in institutional group quarters [GQ == 3]
- **Natives:** Born in the 50 states or DC, or born abroad to American parents
- **Foreign-born:** Everyone else, but also including those born in US territories??????? 
- **Two samples:**
    - **Arrived by 15 (MI's main sample):** foreign-born limited to those who arrived at or before age 15
    - **All arrival ages:** all foreign-born, excluding those in the US 1 year or less

### Census definitions
- **Natives:** Born in the 50 states, DC, or US territories; born abroad to American parents
- **Foreign-born:** Everyone else

### Who MI left out
Ages 18-54, 2008-2024, average per year. Foreign-born = MI's definition (incl. territory-born)
| | Foreign-born | % | Incarcerated foreign-born | % |
|---|---|---|---|---|
| Kept (men, arrived by 15) | 4,238,225 | 14.4% | 71,438 | 37.4% |
| Dropped: women | 14,572,787 | 49.6% | 13,365 | 7.0% |
| Dropped: men who arrived after 15 | 10,584,372 | 36.0% | 106,162 | 55.6% |
| **Total** | **29,395,384** | **100%** | **190,965** | **100%** |
- MI's main comparison covers 14% of immigrants ages 18-54
- Among men only: MI keeps 29% of foreign-born men, but 40% of incarcerated foreign-born men

Territory-born men counted as immigrants (arrived by 15, men 18-54, 2008-2024)
| Birthplace | Per year | Incarceration rate | % of MI's immigrants | % of MI's incarcerated immigrants |
|---|---|---|---|---|
| Puerto Rico | 195,839 | 4.53% | 4.62% | 12.4% |
| Guam | 20,089 | 1.69% | 0.47% | 0.48% |
| US Virgin Islands | 11,219 | 4.98% | 0.27% | 0.78% |
| American Samoa | 6,006 | 5.31% | 0.14% | 0.45% |
| **All territories** | **233,153** | **4.33%** | **5.50%** | **14.1%** |
| *US-born men (comparison)* | | *2.56%* | | |

### Replicating MI's Table 1
Men 18-54, 2008-2024 pooled, MI definitions. Cato = raw odds ratios (no controls)

**Arrived by 15 (MI's main sample)**
| Group | Rate | vs. US-born (Cato) | vs. US-born (MI) | vs. US-born whites (Cato) | vs. US-born whites (MI) |
|---|---|---|---|---|---|
| All immigrants | 1.69% | 0.65 | 0.65 | 1.19 | 1.25 |
| Legal | 1.39% | 0.54 | 0.52 | 0.98 | 0.98 |
| Illegal | 2.78% | 1.09 | 1.08 | 1.99 | 2.13 |
| US-born | 2.56% | 1 | 1 | | |
| US-born whites | 1.42% | | | 1 | 1 |

**All arrival ages**
| Group | Rate | vs. US-born (Cato) | vs. US-born (MI) | vs. US-born whites (Cato) | vs. US-born whites (MI) |
|---|---|---|---|---|---|
| All immigrants | 1.15% | 0.44 | 0.44 | 0.81 | 0.82 |
| Legal | 0.91% | 0.35 | 0.34 | 0.64 | 0.64 |
| Illegal | 1.63% | 0.63 | 0.60 | 1.15 | 1.14 |
| US-born | 2.55% | 1 | 1 | | |
| US-born whites | 1.42% | | | 1 | 1 |

- MI's year, state, and age fixed effects barely change anything
- MI never reports rates or counts, only odds ratios

### Correcting MI's definitions
Ages 18-54, 2006-2024 pooled. Rate ratio = foreign-born rate ÷ US-born rate

**Arrived by 15 (MI's main sample)**
| Definition | US-born rate | Foreign-born rate | Rate ratio |
|---|---|---|---|
| MI: men, territories = foreign-born | 2.56% | 1.73% | 0.67 |
| Men, territories = US-born | 2.57% | 1.57% | 0.61 |
| Men + women, territories = US-born | 1.47% | 0.87% | 0.60 |

**All arrival ages**
| Definition | US-born rate | Foreign-born rate | Rate ratio |
|---|---|---|---|
| MI: men, territories = foreign-born | 2.56% | 1.21% | 0.47 |
| Men, territories = US-born | 2.57% | 1.10% | 0.43 |
| Men + women, territories = US-born | 1.47% | 0.60% | 0.41 |

### Pooling hides the trend
Rate ratio (foreign-born ÷ US-born). MI = men, territories = foreign-born; Corrected = men + women, territories = US-born

**Arrived by 15 (MI's main sample)**
| Definition | Pooled 2006-2024 | 2022-2024 | 2024 |
|---|---|---|---|
| MI | 0.67 | 0.54 | 0.58 |
| Corrected | 0.60 | 0.49 | 0.52 |

**All arrival ages**
| Definition | Pooled 2006-2024 | 2022-2024 | 2024 |
|---|---|---|---|
| MI | 0.47 | 0.40 | 0.43 |
| Corrected | 0.41 | 0.35 | 0.37 |

### 2024 only
MI definitions, men 18-54, raw odds ratios

**Arrived by 15 (MI's main sample)**
| Group | Rate | vs. US-born | vs. US-born whites |
|---|---|---|---|
| All immigrants | 1.21% | 0.58 | 1.03 |
| Legal | 0.92% | 0.44 | 0.78 |
| Illegal* | 2.40% | 1.16 | 2.07 |
| US-born | 2.08% | 1 | |
| US-born whites | 1.17% | | 1 |

**All arrival ages**
| Group | Rate | vs. US-born | vs. US-born whites |
|---|---|---|---|
| All immigrants | 0.85% | 0.40 | 0.72 |
| Legal | 0.60% | 0.29 | 0.51 |
| Illegal* | 1.36% | 0.65 | 1.17 |
| US-born | 2.08% | 1 | |
| US-born whites | 1.17% | | 1 |

*Includes ICE detention (counted as institutional group quarters)