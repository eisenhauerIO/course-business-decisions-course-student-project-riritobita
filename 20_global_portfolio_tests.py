import numpy as np
import pandas as pd

factor_names = ["Mkt-RF", "SMB", "HML", "RMW", "CMA"]
portfolio_keys = ["Region", "Sort", "Portfolio"]

returns = pd.read_csv("section_3_portfolio_months.csv")
factors = pd.read_csv("section_3_developed_factors.csv").rename(
    columns={"month": "Month"}
)

# Match returns and factors by month
assert not returns.duplicated(portfolio_keys + ["Month"]).any()
monthly = returns.merge(factors, on="Month", how="left", validate="many_to_one")
assert monthly[factor_names].notna().all().all(), (
    "Missing Developed factor values after matching by month"
)

# Regress each portfolio on the Developed factors
results = []
for (region, sort, portfolio), group in monthly.groupby(portfolio_keys):
    sample = group.dropna(subset=["Excess return (%)"])
    y = sample["Excess return (%)"].to_numpy()
    x = np.column_stack((np.ones(len(sample)), sample[factor_names].to_numpy()))

    estimates, _, rank, _ = np.linalg.lstsq(x, y, rcond=None)
    assert rank == x.shape[1] and len(y) > rank

    residuals = y - x @ estimates
    residual_variance = (residuals @ residuals) / (len(y) - rank)
    alpha_se = np.sqrt(residual_variance * np.linalg.inv(x.T @ x)[0, 0])

    results.append(
        {
            "Region": region,
            "Sort": sort,
            "Portfolio": portfolio,
            "Months": len(sample),
            "Alpha (bp/month)": 100 * estimates[0],
            "t-stat": estimates[0] / alpha_se,
        }
    )

alphas = pd.DataFrame(results)
assert len(alphas) == 684


# Which regions have mostly positive or negative alphas?
def summarize(group):
    alpha = group["Alpha (bp/month)"]
    return pd.Series(
        {
            "Portfolios": len(group),
            "Positive alphas": int((alpha > 0).sum()),
            "Negative alphas": int((alpha < 0).sum()),
            "Median alpha (bp/month)": alpha.median(),
        }
    )


by_region = pd.DataFrame(
    [
        {"Region": region, **summarize(group).to_dict()}
        for region, group in alphas.groupby("Region")
    ]
)
by_sort = pd.DataFrame(
    [
        {"Region": region, "Sort": sort, **summarize(group).to_dict()}
        for (region, sort), group in alphas.groupby(["Region", "Sort"])
    ]
)

alphas.to_csv("section_3_global_portfolio_alphas.csv", index=False)
by_region.to_csv("section_3_global_portfolios_by_region.csv", index=False)
by_sort.to_csv("section_3_global_portfolios_by_sort.csv", index=False)

print(by_region.round(2).to_string(index=False))
print("\nMonths used per regression:")
print(alphas["Months"].value_counts().sort_index().to_string())
