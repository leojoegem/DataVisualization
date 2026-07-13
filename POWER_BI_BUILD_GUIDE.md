# Power BI Report Build Guide (Part 2 & 3)

This project cannot publish to your university Office 365 account from this Mac (Power BI Desktop is Windows-only; publishing requires your login). Use the prepared CSVs below in Power BI Desktop / Power BI Service, then publish and share the dashboard link via your course upload form.

## Leading KPI (from R)

- **Leading KPI (independent / leading):** Food Quality  
- **Lagging KPI (dependent):** Customer Status (Active / Dormant)  
- **Odds Ratio (Active):** 128.76 · **95% CI:** [10.70, 1548.79] · **p = .00013**

## Files to import

Import these from the `powerbi/` folder (Get Data → Text/CSV):

| File | Role |
|------|------|
| `DimCustomer.csv` | Dimension table |
| `FactCustomerFeedback.csv` | Fact / measure table |
| `OddsRatioResults.csv` | OR table for visual + text support |
| `LeadingKPI_ByStatus.csv` | KPI cards |
| `LeadingKPI_Status_Crosstab.csv` | Clustered/stacked bar |
| `CustomerLevelRatings.csv` | Optional scatter / detail |

## Model relationships

1. Relate `DimCustomer[CustomerNumber]` **1 → *** `FactCustomerFeedback[CustomerNumber]`
2. Keep `OddsRatioResults`, `LeadingKPI_ByStatus`, and crosstab as disconnected support tables (or use them only on the report page)

## Recommended visuals (one report page)

1. **Card — Leading KPI name:** `"Food Quality"` (from `LeadingKPI_ByStatus[LeadingKPIName]` or a text box)
2. **Card — Odds Ratio:** `128.76` (or `MAX(OddsRatioResults[OddsRatio])` filtered to Food Quality)
3. **Card — Active / Dormant counts:** distinct customers or feedback counts by `CustomerStatus`
4. **Clustered column chart:** Axis = `LeadingKPIScore` (or crosstab `Rating`); Legend = `CustomerStatus`; Values = count
5. **Horizontal bar chart:** Axis = `OddsRatioResults[Predictor]`; Values = `OddsRatio` (sort descending)
6. **Text box:** paste the full content of `output/APA_Academic_Statement.txt` (APA + business analysis + limitations + OR interpretation)

## Suggested DAX measures

```dax
Active Customers =
CALCULATE(
    DISTINCTCOUNT(FactCustomerFeedback[CustomerNumber]),
    FactCustomerFeedback[CustomerStatus] = "Active"
)

Dormant Customers =
CALCULATE(
    DISTINCTCOUNT(FactCustomerFeedback[CustomerNumber]),
    FactCustomerFeedback[CustomerStatus] = "Dormant"
)

Avg Food Quality =
AVERAGE(FactCustomerFeedback[FoodQuality])

Leading KPI OR =
CALCULATE(
    MAX(OddsRatioResults[OddsRatio]),
    OddsRatioResults[IsLeadingKPI] = TRUE()
)
```

## Publish & share (Part 3)

1. Open Power BI Desktop (Windows lab / Azure Virtual Desktop if you are on Mac).
2. Build the report as above and save as `Siwaka_FoodQuality_CustomerStatus.pbix`.
3. **Home → Publish** to your university Power BI workspace (Office 365 account).
4. In Power BI Service: open the report → **Pin live page** (or pin visuals) to a new **Dashboard**.
5. Dashboard **Share** → copy the link → submit via the course upload form.

## Ready-made visual reference

If you need a finished visual now (for screenshots or as a layout reference while building Power BI), open:

`output/Siwaka_FoodQuality_KPI_Dashboard.html`
