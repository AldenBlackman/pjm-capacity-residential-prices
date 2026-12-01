# Input data

The data files aren't stored in this repository. Download them from the sources below, save them here under these names, and run the script from the repository root.

| File name | Source | Notes |
|---|---|---|
| `sales_revenue.xlsx` | [EIA-861M, Monthly Electric Power Industry Report](https://www.eia.gov/electricity/data/eia861m/) → "Sales and revenue" | Sheet `Monthly-States`; residential and commercial revenue and sales by state and month |
| `Sales_Ult_Cust_2024.xlsx` | [EIA-861 annual, 2024](https://www.eia.gov/electricity/data/eia861/) → zip file `f8612024` | Sheet `States`; provides the balancing-authority code used to measure PJM share |
| `annual_generation_state.xlsx` | [EIA, net generation by state by type of producer by energy source](https://www.eia.gov/electricity/data/state/) | Used for gas share of generation, 2021–2024 |
| `degree_days_by_state_delivery_year.csv` | [NOAA nClimDiv](https://www.ncei.noaa.gov/pub/data/cirs/climdiv/) (`climdiv-hddcst`, `climdiv-cddcst`) | Statewide heating and cooling degree days, summed by June–May delivery year. Columns: `state`, `hdd_dy2020` … `hdd_dy2025`, `cdd_dy2020` … `cdd_dy2025` |
| `epri_dc_capacity_by_state.csv` | [EPRI (2026), report 3002034696](https://www.epri.com/research/products/3002034696) | State-level data-center MW. Columns: `State`, `2021`, `2022`, `2023`, `2024 Low`, `2024 Medium`, `2024 High`. Not redistributed here; see EPRI's terms of use |
