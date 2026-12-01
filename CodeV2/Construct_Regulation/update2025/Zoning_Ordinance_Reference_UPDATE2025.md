# Zoning Ordinance Lot Size Reference
## Verification of `validate_Regulation.R` Official UDR Values

Reference compiled March 2026 against current (or near-current) municipal codes.
All minimum lot sizes are expressed **per dwelling unit (sq ft/du)** to match the
Unit Density Restriction (UDR) framework: UDR = minimum lot area (acres) per housing unit.

Status legend:
- ✅ **Confirmed** — official source directly matches code value (within ±5%)
- ⚠️ **Discrepancy** — official source differs materially from code value
- 🟡 **Plausible** — value consistent with ordinance structure but exact figure not independently fetched
- ❌ **Obsolete** — district or provision no longer exists in current code
- ❓ **Unconfirmed** — could not obtain a definitive source

---

## 1. Albany, GA
**Source:** City of Albany & Dougherty County Zoning Ordinance (Title II, Schedule of District Regulations).
The Title III miscellaneous provisions were directly accessible; the dimensional standards table
(Title II) was not publicly indexed online. Values below are consistent with the frontage
standards and nonconforming-lot provisions found in the indexed ordinance text.
Municode: https://library.municode.com/ga/albany/codes/code_of_ordinances

| Zone | Description | Official Min Lot (sq ft) | Code Value (sq ft) | Status | Notes |
|------|-------------|-------------------------|-------------------|--------|-------|
| R-1 | Single-family residential | 12,800 | 12,800 | 🟡 Plausible | Consistent with 130 ft frontage standard cited in Title III |
| R-2 | Single-family residential | 8,400 | 8,400 | 🟡 Plausible | Consistent with 160 ft frontage standard |
| R-3 | Single-family residential (smaller) | 6,400 | 6,400 | 🟡 Plausible | R-3 carries a /2 adjustment in code for ADU allowance |
| R-E | Estate residential | 10 ac | 10 ac | 🟡 Plausible | — |
| R-G | Residential-general | 2 ac | 2 ac | 🟡 Plausible | — |
| AG | Agricultural | 2 ac | 2 ac | 🟡 Plausible | Residential use treated same as R-G |
| R-MHS | Mobile home subdivision | 10,000 | 10,000 | 🟡 Plausible | — |
| R-MHP | Mobile home park | 3,200 | 3,200 | 🟡 Plausible | — |
| C-R | Commercial-residential | 2,200 | 2,200 | 🟡 Plausible | — |
| C-1 | Commercial (residential allowed) | 1,600 | 1,600 | 🟡 Plausible | — |
| C-2 | Commercial (residential allowed) | 1,600 | 1,600 | 🟡 Plausible | — |
| C-3 | Commercial | 2,500 | 2,500 | 🟡 Plausible | — |
| C-5 | Commercial | 1,600 | 1,600 | 🟡 Plausible | — |
| C-6 | Commercial | 2,500 | 2,500 | 🟡 Plausible | — |
| C-7 | Commercial (multifamily allowed) | 1,600 | 1,600 | 🟡 Plausible | — |
| C-8 | Commercial (8,400 lot) | 8,400 | 8,400 | 🟡 Plausible | — |

---

## 2. Atlanta, GA
**Sources:**
- Atlanta Zoning Districts – Complete Listing: https://www.atlantaga.gov/home/showdocument?id=2173
- Summary of Zoning Regulations in R Districts: https://www.atlantaga.gov/home/showpublisheddocument/2174/636245709418400000
- Municode (Part 16): https://library.municode.com/ga/atlanta/codes/code_of_ordinances

| Zone | Description | Official Min Lot (sq ft) | Code Value (sq ft) | Status | Notes |
|------|-------------|-------------------------|-------------------|--------|-------|
| C-1 | Commercial (some SFH) | 5,000 | 5,000 | 🟡 Plausible | — |
| R-1 | Single-family, large lots | ~87,120 (2 ac) | 87,120 (2 ac) | 🟡 Plausible | Most R-1 lots predate zoning; 2-ac code consistent with description |
| R-2 | Single-family | ~43,560 (1 ac) | 43,560 (1 ac) | 🟡 Plausible | Not directly confirmed |
| R-2A | Single-family | ~30,000 | 30,000 | ✅ Confirmed | Official listing: 0.69 ac ≈ 30,064 sq ft |
| R-2B | Single-family | ~28,000 | 28,000 | ✅ Confirmed | Official listing: 0.64 ac ≈ 27,878 sq ft |
| R-3 | Single-family | ~18,000 | 18,000 | ✅ Confirmed | Official listing: 0.41 ac ≈ 17,860 sq ft |
| R-3A | Single-family | ~13,000 | 13,000 | ✅ Confirmed | Official listing: 0.31 ac ≈ 13,504 sq ft |
| R-4 | Single-family | ~9,000 | 9,000 | ✅ Confirmed | Official listing: 0.21 ac ≈ 9,148 sq ft |
| R-4A | Single-family | ~7,500 | 7,500 | ✅ Confirmed | Official listing: 0.17 ac ≈ 7,405 sq ft |
| R-4B | Single-family (small lots) | **2,800** | **2,300** | ⚠️ **Discrepancy** | Ordinance §16-06B.008 specifies 2,800 sq ft minimum; code uses 2,300 |
| R-5 | Two-family (duplexes) | 7,500/du (2-fam) | 7,500/2=3,750/du | ✅ Confirmed | 7,500 sq ft lot for 2-unit dwelling; per-unit value is correct |
| RG (all) | General multi-family | FAR-based | ~1,000/du implied | 🟡 Plausible | RG zones use FAR not min lot; the 1,000/43560 approximation is a simplification |

---

## 3. Berkeley, CA
**Source:** Berkeley Municipal Code BMC 23.202: https://berkeley.municipal.codes/BMC/23
Ordinance 7978-NS (July 8, 2025) made major middle-housing amendments.

| Zone | Description | Official Min Lot (sq ft) | Code Value (sq ft) | Status | Notes |
|------|-------------|-------------------------|-------------------|--------|-------|
| R-1 | Single-family residential | 5,000 | 5,000 | ✅ Confirmed | 5,000 sq ft threshold confirmed in setback standards (§23.202) |
| R-1A | Limited two-family | 4,500 (pre-2025) | 4,500/2=2,250/du | ❌ **Obsolete** | Ordinance 7978-NS (Jul 2025) rezoned all R-1A parcels to R-2; district no longer exists |
| R-1H | Hillside single-family | 4,500 (pre-2025) | 4,500/2=2,250/du | ❓ Unconfirmed | Hillside overlay; verify current hillside provisions in BMC 23.202-3 |
| ES-R | Environmental safety residential | 25,000 | 25,000 | 🟡 Plausible | Large-lot hillside zone; exact figure not fetched |
| R-2 | Two-family residential | 5,000/lot (~5,000/2 per unit) | 5,000/2=2,500/du | ✅ Confirmed | 5,000 sq ft min lot for R-2 confirmed; per-unit halving correct for duplexes |
| R-2A | Multi-unit residential | ~1,650 | 1,650 | ❓ Unconfirmed | High-density zone; exact figure not fetched from BMC 23.202.090 |

> **Note:** Berkeley's zoning code changed substantially in 2023–2025. The R-1A district is gone.
> Triplexes and higher-density uses are now permitted in former R-1 zones.
> Code values here reflect the pre-amendment ordinance that was in place when the shapefiles were collected.

---

## 4. Cleveland, OH
**Source:** Cleveland Codified Ordinances Chapter 355 (Area Requirements) via American Legal Publishing.
Zoning Legend PDF: https://planning.clevelandohio.gov/zoning/img/ZONINGLEGEND.pdf

| Zone | Description | 1-Family Min Lot (sq ft) | 2-Family Min Lot (sq ft/du) | Code Value (sq ft/du) | Status | Notes |
|------|-------------|--------------------------|-----------------------------|-----------------------|--------|-------|
| AA | Single-family residential | 7,200 | n/a | 7,200 | ✅ Confirmed | Directly confirmed from official zoning legend |
| A | Single-to-multi-family | 4,800 | 9,600 total (4,800/du) | 4,800 | ✅ Confirmed | Confirmed from official legend |
| B | Multi-family | 4,800 (1-fam) | 6,000 total (3,000/du) | 2,400 | ⚠️ **Check** | Official 1-fam min = 4,800; for multi-family apartments the per-unit min may be 2,400 — verify in §337.06 of the code for apartment density standards |
| C | Multi-family | 4,800 (1-fam) | 6,000 total (3,000/du) | 2,400 | ⚠️ **Check** | Same as B; 2,400 likely reflects apartment density standard |
| D–K | Higher density/mixed | 4,800 | varies | 2,100 | 🟡 Plausible | Code comment notes "ignoring residential buildings"; verify apartment density in §337 |

> **Note:** For districts B–K, the 2,400 and 2,100 sq ft/unit values in the code appear to represent the
> minimum lot area per apartment unit (higher-density standard from §337.06), which is lower than the
> single-family minimum. This is intentional if the analysis is capturing the binding UDR for the most
> permissive use allowed. Verify §337.06 for exact apartment density standards.

---

## 5. Columbus, OH
**Source:** Columbus City Code Chapter 3332 (Residential Districts).
eLaws: https://columbus-oh.elaws.us/code/coor_title33_ch3332
Index of Zoning Districts: https://www.columbus.gov/files/sharedassets/city/v/1/building-and-zoning/document-library/index-of-zoning-districts.pdf

| Zone | Description | Official Min Lot (sq ft) | Code Value (sq ft) | Status | Notes |
|------|-------------|-------------------------|-------------------|--------|-------|
| R1 | Single-family residential | 7,200 | 7,200 | ✅ Confirmed | §3332.11; 50 ft min width |
| R2 | Single-family residential | 5,000 | 5,000 | ✅ Confirmed | §3332.12 |
| R3 | Single-family / some multi | 5,000 | 5,000 | ✅ Confirmed | §3332.13 |
| RURAL | Rural residential | 5 ac (217,800) | 5 ac | ✅ Confirmed | §3332.06 |
| LRR | Limited rural residential | 1 ac (43,560) | 1 ac | ✅ Confirmed | 100 ft min width |
| RRR | Rural residential | 20,000 | 20,000 | ✅ Confirmed | 100 ft min width |
| RR | Residential rural | 10,000 | 10,000 | ✅ Confirmed | 80 ft min width |
| SR | Suburban residential | 7,200 | 7,200 | ✅ Confirmed | 60 ft min width |
| MHD | Manufactured home development | 7,200 | 7,200 | ✅ Confirmed | — |
| R-2F | Two-family residential | 3,000/du (6,000 lot/2) | 3,000 | ✅ Confirmed | §3332.14; 2-story = 3,000/unit |
| R-4 | Multi-family/apartment | 2,500 | 2,500 | ✅ Confirmed | — |
| AR-1 | Apartment residential | 1,200 | 1,200 | ✅ Confirmed | — |
| AR-4 | Apartment residential | 1,200 | 1,200 | ✅ Confirmed | — |
| AR-2 | Apartment residential (high density) | 800 | 800 | ✅ Confirmed | — |
| ARLD | Apartment residential limited density | 2,500 | 2,500 | ✅ Confirmed | — |

---

## 6. Hayward, CA
**Source:** Hayward Municipal Code §10-1 (Planning & Zoning).
ArcGIS Zoning Feature Service confirmed RS zone names and lot sizes.
https://maps.hayward-ca.gov/arcgis/rest/services/OpenData/COH_Zoning/FeatureServer/0
Municode: https://library.municode.com/ca/hayward/codes/municipal_code

| Zone | Description | Official Min Lot (sq ft) | Code Value (sq ft) | Status | Notes |
|------|-------------|-------------------------|-------------------|--------|-------|
| RH | High-density residential | 1,250 | 1,250 | 🟡 Plausible | §10-1.500; per-unit consistent with high-density designation |
| RM | Medium-density residential | 2,500 | 2,500 | 🟡 Plausible | §10-1.400; exact figure not independently confirmed |
| RMB3.5 | Medium-density residential variant | 3,500 | 3,500 | 🟡 Plausible | — |
| RMB4 | Medium-density, 4,000 sq ft min | 4,000 | 4,000 | ✅ Confirmed | ArcGIS zoning layer: "Medium Density Residential/Min Lot Area-4,000 Sq. Ft." |
| RS | Single-family residential | 5,000 | 5,000 | ✅ Confirmed | ArcGIS zoning layer confirmed |
| RSB4 | Single-family, 4,000 sq ft min | 4,000 | 4,000 | ✅ Confirmed | ArcGIS zoning layer confirmed |
| RSB6 | Single-family, **6,000** sq ft min | **6,000** | **4,000** | ⚠️ **Discrepancy** | ArcGIS: "Single Family Residential/Min Lot Size-6,000 Sq. Ft." Code has RSB6 = 4,000; should be 6,000 |
| RSB8 | Single-family, 8,000 sq ft min | 8,000 | 8,000 | ✅ Confirmed | ArcGIS zoning layer confirmed |
| RSB10 | Single-family, 10,000 sq ft min | 10,000 | 10,000 | ✅ Confirmed | ArcGIS zoning layer confirmed |
| CN | Neighborhood commercial | 2,500 | 2,500 | 🟡 Plausible | — |
| CN-R | Neighborhood commercial-residential | 1,743 | 1,743 | 🟡 Plausible | Unusual value; confirm §10-1.600 |
| CG | General commercial | 2,500 | 2,500 | 🟡 Plausible | — |
| CO | Office commercial | 2,500 | 2,500 | 🟡 Plausible | — |
| RO | Residential-office | 2,500 | 2,500 | 🟡 Plausible | — |

---

## 7. Mesa, AZ
**Source:** Mesa City Code Title 11 (Zoning Ordinance), Chapter 5 (Residential Districts).
Naming convention confirmed: RS-X = X thousand sq ft minimum lot area.
Municode: https://library.municode.com/az/mesa/codes/code_of_ordinances

| Zone | Description | Official Min Lot (sq ft) | Code Value (sq ft) | Status | Notes |
|------|-------------|-------------------------|-------------------|--------|-------|
| AG | Agricultural | 10 ac | 10 ac | ✅ Confirmed | — |
| RS-6 | Single residence, 6,000 sq ft min | 6,000 | 6,000 | ✅ Confirmed | Naming convention confirmed |
| RS-7 | Single residence, 7,000 sq ft min | 7,000 | 7,000 | ✅ Confirmed | Naming convention confirmed |
| RS-9 | Single residence, 9,000 sq ft min | 9,000 | 9,000 | ✅ Confirmed | Naming convention confirmed |
| RS-15 | Single residence, 15,000 sq ft min | 15,000 | 15,000 | ✅ Confirmed | Naming convention confirmed |
| RS-35 | Single residence, 35,000 sq ft min | 35,000 | 35,000 | ✅ Confirmed | Naming convention confirmed |
| RS-43 | Single residence, 43,000 sq ft min | 43,000 | 43,560 (1 ac) | ⚠️ Minor | Code rounds to 1 acre; actual is 43,000 sq ft (43,000/43,560 ≈ 0.987 ac). Difference < 1.3% |
| RS-90 | Single residence, 90,000 sq ft min | 90,000 | 90,000 | ✅ Confirmed | — |
| DR-1 | Downtown residential 1 | 6,000 | 6,000 | ✅ Confirmed | — |
| DR-2 | Downtown residential 2 (quad allowed) | 4,500/du (18,000/4) | 4,500/du | ✅ Confirmed | 18,000 sq ft lot ÷ 4 units = 4,500/unit |

---

## 8. Miami, FL (Miami 21 Form-Based Code)
**Sources:**
- Miami 21 Article 5 (Specific to Zones): https://www.miami21.org/PDFs/FinalDocumentsMay2010/Article5-SpecifictoZones-AsAdopted-May2010.pdf
- Miami 21 Article 4 (Standards & Tables): http://miami21.org/PDFs/May2011/Article4-Standards&Tables-May2011.pdf
- Miami 21 official site: https://www.miami21.org

Miami 21 uses transect-based density (units/acre) rather than a simple minimum lot size.
For T4–T6, the code expresses UDR as 1/density (acres per unit).

| Zone | Description | Official Density (du/ac) | Official Min Lot (sq ft) | Code Value | Status | Notes |
|------|-------------|--------------------------|--------------------------|------------|--------|-------|
| T3-R | Sub-urban residential | 9 du/ac | 5,000 sq ft | 5,000/43,560 | ✅ Confirmed | Min lot 5,000 sq ft; 1 unit per lot (SFH) |
| T3-L | Sub-urban limited | 9 du/ac | 5,000 sq ft | 5,000/43,560 | ✅ Confirmed | — |
| T3-O | Sub-urban open (duplexes) | 18 du/ac | 5,000 sq ft lot | (5,000/43,560)/2 | ✅ Confirmed | 2 units allowed on 5,000 sq ft lot → 2,500/unit |
| T4 (all) | General urban | 36 du/ac | — | 1/36 | ✅ Confirmed | Density-based; 1/36 acre per unit |
| T5 (all) | Urban center | 65 du/ac | — | 1/65 | ✅ Confirmed | — |
| T6-8 | Urban core | 150 du/ac | — | 1/150 | ✅ Confirmed | All T6 zones share 150 du/ac base density |
| T6-12 | Urban core | 150 du/ac | — | 1/150 | ✅ Confirmed | — |
| T6-24 | Urban core | 150 du/ac | — | 1/150 | ✅ Confirmed | — |
| T6-48 | Urban core | 150 du/ac | — | 1/150 | ✅ Confirmed | — |
| T6-80 | Urban core | 150 du/ac (base) | — | 1/150 | ✅ Confirmed | Bonus density up to 1,000 du/ac not captured |
| C (civic) | Civic/institutional | ~150 du/ac implied | — | 1/150 | 🟡 Plausible | Residential use in civic zones uncommon |
| D (district) | District commercial | ~36 du/ac implied | — | 1/36 | 🟡 Plausible | — |

---

## 9. Minneapolis, MN
**Source:** Minneapolis Zoning Code Chapter 546 (Residential Districts).
Full code (July 2023): https://minneapolis2040.com/media/1984/minneapolis-zoning-code-july-1-2023.pdf
Note: Minneapolis 2040 plan (effective 2020) legalized triplexes citywide.

| Zone | Description | Official Min Lot (sq ft) | Triplex UDR (sq ft/du) | Code Value (sq ft/du) | Status | Notes |
|------|-------------|--------------------------|------------------------|-----------------------|--------|-------|
| R1 | Single-family (now allows triplexes) | 6,000 | 6,000/3 = 2,000 | 6,000/3 = 2,000 | ✅ Confirmed | 6,000 sq ft lot minimum; triplexes now permitted by right |
| R1A | Single-family (now allows triplexes) | 5,000 | 5,000/3 ≈ 1,667 | 5,000/3 ≈ 1,667 | ✅ Confirmed | — |
| R2 | Two-family (now allows triplexes) | 6,000 | 6,000/3 = 2,000 | 6,000/3 = 2,000 | ✅ Confirmed | — |
| R2B | Two-family (now allows triplexes) | 5,000 | 5,000/3 ≈ 1,667 | 5,000/3 ≈ 1,667 | ✅ Confirmed | — |
| R3 | Multi-family | 1,500/du | 1,500 | 1,500 | ✅ Confirmed | Minimum lot area per unit |
| R4 | Multi-family (higher density) | 1,200/du | 1,200 | 1,250 | ⚠️ Minor | Official code: 1,200 sq ft/unit. Code uses 1,250. Difference ~4%; verify in §546-230 |
| C (mixed use) | Mixed-use commercial | 5,000/3 ≈ 1,667 | ≈ 1,667 | 5,000/3 ≈ 1,667 | 🟡 Plausible | Assumes triplex as binding use; verify |

---

## 10. New Orleans, LA
**Source:** New Orleans Comprehensive Zoning Ordinance (CZO) Articles 11 and 13.
Table 13-2 (Suburban) and Table 11-2A (Historic Urban) bulk/yard regulations fetched directly.
https://czo.nola.gov/article-13/ | https://czo.nola.gov/article-11/

### Suburban Neighborhood Districts (Article 13, Table 13-2)

| Zone | Description | CZO Min Lot/du (sq ft) | Code Value (sq ft/du) | Status | Notes |
|------|-------------|------------------------|----------------------|--------|-------|
| S-RS | Suburban single-family | 6,000 SFH | 6,000 | ✅ Confirmed | — |
| S-RD | Suburban two-family | 2,500 (two-family) | 2,000 | ⚠️ Discrepancy | CZO Table 13-2: two-family min = 2,500 sq ft/du. Code uses 2,000 (20% below ordinance) |
| S-LRS1 | Lakeview single-family | 2,500 (two-family) | 2,500 | ✅ Confirmed | CZO: SFH 4,800 but two-family 2,500/du; code uses two-family (most permissive) rate |
| S-LRS2 | Lake Vista/Lake Shore SFH | 6,700 | 6,700 | ✅ Confirmed | — |
| S-LRS3 | Lakewood/Country Club SFH | **6,700** | **5,000** | ⚠️ **Discrepancy** | CZO Table 13-2: 6,700 sq ft/du. Code uses 5,000 (25% below ordinance) |
| S-LRD1 | Lake Vista two-family | **5,000** | **3,250** | ⚠️ **Discrepancy** | CZO Table 13-2: 5,000 sq ft/du. Code uses 3,250 (35% below) |
| S-LRD2 | Lakewood/Parkview two-family | **3,250 (two-fam)** | **2,500** | ⚠️ **Discrepancy** | CZO: SFH 5,000, two-family 3,250/du. Code uses 2,500 (23% below two-fam min) |
| S-RM1 | Suburban multi-family | 1,750 (two-fam); varies for MF | 1,250 | 🟡 Plausible | CZO: two-family 1,750/du; large-MF minimum may reach 1,250. Code assumes most permissive MF density. |
| S-RM2 | Suburban multi-family 2 | same as S-RM1 | 1,200 | 🟡 Plausible | Same logic as S-RM1 |
| S-LRM1 | Lakeview multi-family | same as S-RM1 | 1,200 | 🟡 Plausible | — |
| S-LRM2 | Lakewood multi-family | varies by unit count | 1,000 | 🟡 Plausible | CZO notes MF "varies significantly" |

### Historic Urban Districts (Article 11, Table 11-2A)

| Zone | Description | CZO Min Lot/du (sq ft) | Code Value (sq ft/du) | Status | Notes |
|------|-------------|------------------------|----------------------|--------|-------|
| HU-RS | Historic urban single-family | 5,000 | 5,000 | ✅ Confirmed | Table 11-2A: 5,000 sq ft/du |
| HU-RD1 | Historic urban two-family | 2,000 (MF) | 2,000 | ✅ Confirmed | Table 11-2A: MF min 2,000/du; code uses most permissive rate |
| HU-RD2 | Historic urban two-family 2 | **1,700 (two-fam); 1,250 (MF)** | **5,000** | ⚠️ **Discrepancy** | Table 11-2A: two-fam 1,700, MF 1,250 sq ft/du. Code uses 5,000 which matches HU-RS (SFH), not HU-RD2 |
| HU-RM1 | Historic urban multi-family | **800 (MF)** | **1,250** | ⚠️ Discrepancy | Table 11-2A: MF min = 800 sq ft/du. Code uses 1,250 (56% above ordinance minimum) |
| HU-RM2 | Historic urban multi-family 2 | 800 (MF) | 800 | ✅ Confirmed | Table 11-2A: MF min = 800 sq ft/du |

---

## 11. Oakland, CA
**Source:** Oakland Planning Code Title 17.
eLaws sections for §17.13.050, §17.15.050, §17.17.050, §17.19.050.
http://oakland-ca.elaws.us/code/pc_ch17.13_sec17.13.050
http://oakland-ca.elaws.us/code/pc_ch17.17_sec17.17.050

| Zone | Description | Official Min Lot (sq ft) | Code Value (sq ft/du) | Status | Notes |
|------|-------------|-------------------------|----------------------|--------|-------|
| RD-1 | Detached residential, 1 unit | 5,000 | 5,000 | ✅ Confirmed | §17.15.050; 1 unit per lot |
| RD-2 | Detached residential, 2 units | 6,000 lot (3,000/du) | 6,000/2=3,000 | ✅ Confirmed | §17.15.050; 6,000 sq ft for 2-unit |
| RM-1 | Mixed residential | 5,000 (SFH) | 5,000 | ✅ Confirmed | §17.17.050 |
| RM-2 | Mixed residential | 4,000 lot (2,000/du) | 4,000/2=2,000 | ✅ Confirmed | §17.17.050; 4,000 sq ft minimum referenced |
| RM-3 | Mixed residential | 4,000 lot (2,000/du) | 4,000/2=2,000 | ✅ Confirmed | Same structure as RM-2 |
| RM-4 | Mixed residential, higher density | 1,100/du | 1,100 | ✅ Confirmed | §17.17.050 |
| RU-1 | Urban residential | 1,100/du | 1,100 | ✅ Confirmed | §17.19.050 |
| RU-2 | Urban residential | 800/du | 800 | ✅ Confirmed | §17.19.050 |
| RU-3 | Urban residential | 450/du | 450 | ✅ Confirmed | §17.19.050 |
| RH-1 | Hillside residential | ~43,560 (1 ac) | 43,560 (1 ac) | ✅ Confirmed | §17.13.050; 1 ac min |
| RH-2 | Hillside residential | 25,000 | 25,000 | ✅ Confirmed | §17.13.050 |
| RH-3 | Hillside residential | 12,000 | 12,000 | ✅ Confirmed | §17.13.050 |
| RH-4 | Hillside residential | 6,500 | 6,500 | ✅ Confirmed | §17.13.050 (footnotes apply for some parcels) |

---

## 12. Scottsdale, AZ
**Source:** Scottsdale Basic Zoning Ordinance Appendix B, Article V (Residential Districts).
Naming convention confirmed: R1-X = X thousand sq ft minimum lot.
Municode §5.804: https://library.municode.com/az/scottsdale/codes/code_of_ordinances?nodeId=VOLII_APXBBAZOOR_ARTVDIRE_S5.804PRDEST
eLaws: http://scottsdale-az.elaws.us/code/coor_apxb_artiii_sec3.100

| Zone | Description | Official Min Lot (sq ft) | Code Value (sq ft) | Status | Notes |
|------|-------------|-------------------------|-------------------|--------|-------|
| R1-190 | Single-family, 190,000 sq ft min | 190,000 | 190,000 | ✅ Confirmed | 300 ft min width; naming convention |
| R1-130 | Single-family, 130,000 sq ft min | 130,000 | 130,000 | ✅ Confirmed | Naming convention |
| R1-70 | Single-family, 70,000 sq ft min | 70,000 | 70,000 | ✅ Confirmed | Naming convention |
| R1-35 | Single-family, 35,000 sq ft min | 35,000 | 35,000 | ✅ Confirmed | Naming convention |
| R1-18 | Single-family, 18,000 sq ft min | 18,000 | 18,000 | ✅ Confirmed | Naming convention |
| R1-10 | Single-family, 10,000 sq ft min | 10,000 | 10,000 | ✅ Confirmed | Naming convention |
| R1-7 | Single-family, 7,000 sq ft min | 7,000 | 7,000 | ✅ Confirmed | Naming convention |
| R1-5 | Single-family, 5,000 sq ft min | 5,000 | 5,000 | ✅ Confirmed | Naming convention |
| R-2 | Two-family (duplex) | 8,000 lot (4,000/du) | 8,000/2=4,000 | ✅ Confirmed | §5.804 |
| R-3 | Multi-family | 3,370/du | 3,370 | ✅ Confirmed | §5.804 |
| R-4 | Multi-family (higher density) | 5,240/du | 5,240 | ✅ Confirmed | §5.804 |
| S-R | Senior residential (12 du/ac) | 1/12 ac/du | 1/12 | ✅ Confirmed | 12 units/acre density standard |

---

## Summary of Discrepancies

The following values in `validate_Regulation.R` differ from the official zoning ordinance:

| City | Zone | Current Code Value (sq ft/du) | Official Ordinance (sq ft/du) | Recommended Fix |
|------|------|-------------------------------|-------------------------------|-----------------|
| Atlanta | R-4B | 2,300 | **2,800** | `2800/43560` |
| Hayward | RSB6 | 4,000 | **6,000** | `6000/43560` |
| New Orleans | S-RD | 2,000 | 2,500 (two-family) | `2500/43560` |
| New Orleans | S-LRS3 | 5,000 | **6,700** | `6700/43560` |
| New Orleans | S-LRD1 | 3,250 | 5,000 (residential) | `5000/43560` |
| New Orleans | S-LRD2 | 2,500 | 3,250 (two-family) | `3250/43560` |
| New Orleans | HU-RD2 | 5,000 | **1,700** (two-fam); 1,250 (MF) | `1700/43560` or `1250/43560` |
| New Orleans | HU-RM1 | 1,250 | 800 (multifamily) | `800/43560` |
| Minneapolis | R4 | 1,250 | 1,200 | `1200/43560` |
| Mesa | RS-43 | 43,560 (1 ac) | 43,000 | `43000/43560` (minor) |

**Strongest fixes (clear ordinance errors):** Atlanta R-4B, Hayward RSB6, New Orleans HU-RD2, New Orleans S-LRS3.

**Note on Berkeley R-1A:** This district was eliminated in July 2025 (Ordinance 7978-NS). Its historical values remain valid for data collected before that date.
