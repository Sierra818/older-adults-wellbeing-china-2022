#!/usr/bin/env python3
"""LASSO variable selection only, using scikit-learn, for the 4,184-person sample."""

from __future__ import annotations

import csv
import math
import warnings
from pathlib import Path

import numpy as np
import sklearn
from sklearn.exceptions import ConvergenceWarning
from sklearn.linear_model import Lasso
from sklearn.model_selection import KFold
from sklearn.preprocessing import StandardScaler


ROOT = Path(__file__).resolve().parent
INPUT = ROOT / "data" / "analysis_dataset" / "Wellbeing_Primary_4184_Analysis_Data.csv"
OUT = ROOT / "outputs" / "sensitivity_excluding_eq5d"

SEED = 42
N_FOLDS = 10
N_ALPHAS = 100
ALPHA_MAX = 10.0
ALPHA_MIN = 1e-3
MAX_ITER = 50_000
TOL = 1e-6
SELECTION_EPS = 1e-10

# Continuous predictors are standardized after this block. Binary indicators
# retain their original 0/1 spacing. Lasso(fit_intercept=True) centers both
# blocks internally and estimates an unpenalized intercept.
CONTINUOUS = [
    "extraversion",
    "agreeableness",
    "conscientiousness",
    "neuroticism",
    "openness",
    "self_efficacy",
    "family_social_status",
    "perceived_social_support",
    "family_health_score",
    "neighbourhood_relationships",
    "loneliness_score",
    "sleep_quality",
]

CATEGORICAL = [
    "age",
    "gender",
    "region",
    "residence_code",
    "marital_status",
    "number_of_children",
    "alcohol_intake",
    "smoking_status",
    "household_income",
    "number_of_chronic_diseases",
]

BLOCKS = {
    "age": "Predisposing — demographic/lifestyle",
    "gender": "Predisposing — demographic/lifestyle",
    "region": "Predisposing — demographic/lifestyle",
    "residence_code": "Predisposing — demographic/lifestyle",
    "marital_status": "Predisposing — demographic/lifestyle",
    "number_of_children": "Predisposing — demographic/lifestyle",
    "alcohol_intake": "Predisposing — demographic/lifestyle",
    "smoking_status": "Predisposing — demographic/lifestyle",
    "extraversion": "Predisposing — psychological/social",
    "agreeableness": "Predisposing — psychological/social",
    "conscientiousness": "Predisposing — psychological/social",
    "neuroticism": "Predisposing — psychological/social",
    "openness": "Predisposing — psychological/social",
    "self_efficacy": "Predisposing — psychological/social",
    "family_social_status": "Predisposing — psychological/social",
    "household_income": "Enabling",
    "perceived_social_support": "Enabling",
    "family_health_score": "Enabling",
    "neighbourhood_relationships": "Enabling",
    "loneliness_score": "Need",
    "sleep_quality": "Need",
    "quality_of_life": "Need",
    "number_of_chronic_diseases": "Need",
}

LABELS = {
    "age_1": "Age ≥70 years (ref: 60–69 years)",
    "gender_1": "Female (ref: male)",
    "region_1": "Central China (ref: eastern)",
    "region_2": "Western China (ref: eastern)",
    "region_3": "Northeast China (ref: eastern)",
    "residence_code_1": "Urban residence (ref: rural)",
    "marital_status_1": "Married (ref: unmarried/divorced/widowed)",
    "number_of_children_1": "One child (ref: none)",
    "number_of_children_2": "Two or more children (ref: none)",
    "alcohol_intake_1": "Current alcohol intake (ref: never/former)",
    "smoking_status_1": "Current smoking (ref: never/former)",
    "household_income_2": "Income 3,001–5,000 RMB (ref: ≤3,000)",
    "household_income_3": "Income ≥5,001 RMB (ref: ≤3,000)",
    "number_of_chronic_diseases_1": "One chronic disease (ref: none)",
    "number_of_chronic_diseases_2": "Two or more chronic diseases (ref: none)",
    "extraversion": "Extraversion (BFI-10)",
    "agreeableness": "Agreeableness (BFI-10)",
    "conscientiousness": "Conscientiousness (BFI-10)",
    "neuroticism": "Neuroticism (BFI-10)",
    "openness": "Openness (BFI-10)",
    "self_efficacy": "Self-efficacy (NGSES-SF)",
    "family_social_status": "Perceived family social status",
    "perceived_social_support": "Perceived social support (PSSS)",
    "family_health_score": "Family health (FHS-SF)",
    "neighbourhood_relationships": "Neighbourhood relationships (SANR)",
    "loneliness_score": "Loneliness (T-ILS)",
    "sleep_quality": "Sleep quality (B-PSQI)",
    "quality_of_life": "Health-related quality of life (EQ-5D-5L)",
}


def parent_variable(encoded_name: str) -> str:
    for name in sorted(CONTINUOUS + CATEGORICAL, key=len, reverse=True):
        if encoded_name == name or encoded_name.startswith(name + "_"):
            return name
    raise KeyError(f"Cannot map encoded feature: {encoded_name}")


def load_design() -> tuple[np.ndarray, np.ndarray, list[str]]:
    with INPUT.open("r", encoding="utf-8-sig", newline="") as handle:
        rows = list(csv.DictReader(handle))
    if len(rows) != 4184:
        raise ValueError(f"Expected 4,184 rows, found {len(rows)}")

    y = np.array([float(row["well_being"]) for row in rows], dtype=np.float64)
    if not np.isfinite(y).all():
        raise ValueError("Outcome contains missing or non-finite values")

    # Construct continuous predictors first, matching the original Python design.
    continuous_matrix = np.array(
        [[float(row[col]) for col in CONTINUOUS] for row in rows],
        dtype=np.float64,
    )
    if not np.isfinite(continuous_matrix).all():
        raise ValueError("Continuous predictors contain missing or non-finite values")
    feature_names = list(CONTINUOUS)
    parts = [continuous_matrix]

    # Age enters LASSO as the prespecified 60–69 vs ≥70 contrast.
    encoded_values: dict[str, list[str]] = {}
    for col in CATEGORICAL:
        if col == "age":
            values = ["1" if float(row["age"]) >= 70 else "0" for row in rows]
            encoded_values[col] = values
        else:
            source = "disease_count" if col == "number_of_chronic_diseases" else col
            values = [str(int(float(row[source]))) for row in rows]
            encoded_values[col] = values

    # Numeric category labels are explicitly sorted numerically.
    for col in CATEGORICAL:
        values = encoded_values[col]
        categories = sorted(set(values), key=float)
        if len(categories) < 2:
            raise ValueError(f"Categorical variable has fewer than two levels: {col}")
        for category in categories[1:]:
            encoded_name = f"{col}_{category}"
            feature_names.append(encoded_name)
            parts.append(
                np.array([1.0 if value == category else 0.0 for value in values])
            )

    x = np.column_stack(parts).astype(np.float64, copy=False)
    if x.shape != (4184, 27):
        raise ValueError(f"Unexpected design matrix shape: {x.shape}")
    if not np.isfinite(x).all():
        raise ValueError("Design matrix contains missing or non-finite values")
    return x, y, feature_names


def scale_continuous(
    x_train: np.ndarray, x_other: np.ndarray | None, n_continuous: int
) -> tuple[np.ndarray, np.ndarray | None]:
    scaler = StandardScaler()
    train_scaled_cont = scaler.fit_transform(x_train[:, :n_continuous])
    train_scaled = np.column_stack([train_scaled_cont, x_train[:, n_continuous:]])
    if x_other is None:
        return train_scaled, None
    other_scaled_cont = scaler.transform(x_other[:, :n_continuous])
    other_scaled = np.column_stack([other_scaled_cont, x_other[:, n_continuous:]])
    return train_scaled, other_scaled


def fit_warm_start_path(
    x: np.ndarray, y: np.ndarray, alphas: np.ndarray
) -> tuple[np.ndarray, np.ndarray, list[int]]:
    model = Lasso(
        alpha=float(alphas[0]),
        fit_intercept=True,
        precompute=True,
        max_iter=MAX_ITER,
        tol=TOL,
        warm_start=True,
        selection="cyclic",
        random_state=SEED,
    )
    coef_path = np.zeros((len(alphas), x.shape[1]), dtype=np.float64)
    intercept_path = np.zeros(len(alphas), dtype=np.float64)
    n_iter = []
    for idx, alpha in enumerate(alphas):
        model.set_params(alpha=float(alpha))
        model.fit(x, y)
        coef_path[idx, :] = model.coef_
        intercept_path[idx] = model.intercept_
        n_iter.append(int(model.n_iter_))
    return intercept_path, coef_path, n_iter


def write_csv(path: Path, rows: list[dict[str, object]]) -> None:
    if not rows:
        raise ValueError(f"No rows to write: {path}")
    with path.open("w", encoding="utf-8-sig", newline="") as handle:
        writer = csv.DictWriter(handle, fieldnames=list(rows[0].keys()))
        writer.writeheader()
        writer.writerows(rows)


def main() -> None:
    OUT.mkdir(parents=True, exist_ok=True)
    x, y, feature_names = load_design()
    n, p = x.shape
    n_continuous = len(CONTINUOUS)
    alphas = np.logspace(math.log10(ALPHA_MAX), math.log10(ALPHA_MIN), N_ALPHAS)

    folds = list(KFold(n_splits=N_FOLDS, shuffle=True, random_state=SEED).split(x))
    fold_mse = np.zeros((N_FOLDS, len(alphas)), dtype=np.float64)
    convergence_warnings: list[str] = []

    for fold_idx, (train_idx, test_idx) in enumerate(folds, start=1):
        x_train, x_test = scale_continuous(
            x[train_idx], x[test_idx], n_continuous
        )
        y_train, y_test = y[train_idx], y[test_idx]
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always", ConvergenceWarning)
            intercepts, coef_path, _ = fit_warm_start_path(
                x_train, y_train, alphas
            )
            for item in caught:
                convergence_warnings.append(
                    f"fold {fold_idx}, alpha {item.message}: {item.category.__name__}"
                )
        predictions = intercepts[:, None] + coef_path @ x_test.T
        fold_mse[fold_idx - 1, :] = np.mean(
            (y_test[None, :] - predictions) ** 2, axis=1
        )

    mse_mean = fold_mse.mean(axis=0)
    mse_std = fold_mse.std(axis=0, ddof=1)
    mse_se = mse_std / math.sqrt(N_FOLDS)
    idx_min = int(np.argmin(mse_mean))
    lambda_min = float(alphas[idx_min])
    idx_1se = int(np.flatnonzero(mse_mean <= mse_mean[idx_min] + mse_se[idx_min])[0])
    lambda_1se = float(alphas[idx_1se])
    if idx_1se > idx_min:
        raise RuntimeError("1-SE lambda must not be smaller than lambda.min")

    # Refit the complete LASSO path on the full analysis sample. Continuous
    # predictors are standardized on that full sample for reporting.
    x_full, _ = scale_continuous(x, None, n_continuous)
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always", ConvergenceWarning)
        full_intercepts, full_path, full_n_iter = fit_warm_start_path(
            x_full, y, alphas
        )
        for item in caught:
            convergence_warnings.append(
                f"full sample, alpha {item.message}: {item.category.__name__}"
            )

    coef_min = full_path[idx_min, :]
    coef_1se = full_path[idx_1se, :]
    selected_min = np.abs(coef_min) > SELECTION_EPS
    selected_1se = np.abs(coef_1se) > SELECTION_EPS

    cv_rows = []
    for j, alpha in enumerate(alphas):
        cv_rows.append(
            {
                "alpha": format(alpha, ".17g"),
                "log10_alpha": format(math.log10(alpha), ".17g"),
                "cv_mse_mean": format(mse_mean[j], ".17g"),
                "cv_mse_sd_across_folds": format(mse_std[j], ".17g"),
                "cv_mse_se": format(mse_se[j], ".17g"),
                "one_se_threshold": format(
                    mse_mean[idx_min] + mse_se[idx_min], ".17g"
                ),
                "within_one_se": int(mse_mean[j] <= mse_mean[idx_min] + mse_se[idx_min]),
                "selected_lambda_min": int(j == idx_min),
                "selected_lambda_1se": int(j == idx_1se),
            }
        )
    write_csv(OUT / "Lasso_CV_Results_Excluding_EQ5D_4184.csv", cv_rows)

    path_rows = []
    for j, alpha in enumerate(alphas):
        for k, feature in enumerate(feature_names):
            parent = parent_variable(feature)
            path_rows.append(
                {
                    "alpha": format(alpha, ".17g"),
                    "log10_alpha": format(math.log10(alpha), ".17g"),
                    "variable": feature,
                    "label": LABELS[feature],
                    "parent_variable": parent,
                    "andersen_domain": BLOCKS[parent],
                    "coefficient": format(full_path[j, k], ".17g"),
                }
            )
    write_csv(OUT / "Lasso_Coefficient_Path_Excluding_EQ5D_4184.csv", path_rows)

    selected_rows = []
    for k, feature in enumerate(feature_names):
        parent = parent_variable(feature)
        selected_rows.append(
            {
                "variable": feature,
                "label": LABELS[feature],
                "parent_variable": parent,
                "andersen_domain": BLOCKS[parent],
                "predictor_type": "continuous (per 1 SD)" if k < n_continuous else "binary indicator (0/1)",
                "coefficient_lambda_min": format(coef_min[k], ".17g"),
                "selected_lambda_min": int(selected_min[k]),
                "coefficient_lambda_1se": format(coef_1se[k], ".17g"),
                "selected_lambda_1se": int(selected_1se[k]),
                "direction_lambda_1se": (
                    "Positive"
                    if coef_1se[k] > SELECTION_EPS
                    else "Negative"
                    if coef_1se[k] < -SELECTION_EPS
                    else "Not selected"
                ),
            }
        )
    write_csv(OUT / "Lasso_Selected_Coefficients_Excluding_EQ5D_4184.csv", selected_rows)

    pred = full_intercepts[idx_1se] + x_full @ coef_1se
    sse = float(np.sum((y - pred) ** 2))
    sst = float(np.sum((y - y.mean()) ** 2))
    apparent_r2 = 1.0 - sse / sst

    metadata = [
        ("input_file", str(INPUT)),
        ("n", n),
        ("candidate_encoded_predictors", p),
        ("continuous_predictors", n_continuous),
        ("binary_indicators", p - n_continuous),
        ("outcome", "WHO-5 well-being total score (continuous, 0–25)"),
        ("sklearn_version", sklearn.__version__),
        ("numpy_version", np.__version__),
        ("folds", N_FOLDS),
        ("fold_method", "KFold(shuffle=True, random_state=42)"),
        ("random_seed", SEED),
        ("alpha_grid", "np.logspace(1, -3, 100)"),
        ("lasso_max_iter", MAX_ITER),
        ("lasso_tol", TOL),
        ("lasso_selection", "cyclic"),
        ("standardization", "Continuous predictors standardized within each training fold for CV and on the full sample for reporting; binary indicators kept on 0/1 scale; intercept unpenalized"),
        ("lambda_min", format(lambda_min, ".17g")),
        ("lambda_1se", format(lambda_1se, ".17g")),
        ("cv_mse_min", format(mse_mean[idx_min], ".17g")),
        ("cv_mse_se_at_min", format(mse_se[idx_min], ".17g")),
        ("one_se_threshold", format(mse_mean[idx_min] + mse_se[idx_min], ".17g")),
        ("cv_mse_at_lambda_1se", format(mse_mean[idx_1se], ".17g")),
        ("selected_at_lambda_min", int(selected_min.sum())),
        ("selected_at_lambda_1se", int(selected_1se.sum())),
        ("apparent_in_sample_r2_at_lambda_1se", format(apparent_r2, ".17g")),
        ("apparent_r2_note", "Descriptive in-sample fit only; not an external or cross-validated performance estimate"),
        ("convergence_warning_count", len(convergence_warnings)),
    ]
    write_csv(
        OUT / "Lasso_Model_Metadata_Excluding_EQ5D_4184.csv",
        [{"item": key, "value": value} for key, value in metadata],
    )

    print(f"scikit-learn {sklearn.__version__}; NumPy {np.__version__}")
    print(f"n={n}; encoded candidate predictors={p}")
    print(
        f"lambda.min={lambda_min:.10g} (CV MSE {mse_mean[idx_min]:.6f}); "
        f"selected={int(selected_min.sum())}"
    )
    print(
        f"lambda.1se={lambda_1se:.10g} (CV MSE {mse_mean[idx_1se]:.6f}); "
        f"selected={int(selected_1se.sum())}"
    )
    print(f"Convergence warnings: {len(convergence_warnings)}")
    print("Selected at lambda.1se:")
    for row in selected_rows:
        if row["selected_lambda_1se"]:
            print(
                f"  {row['label']}: {float(row['coefficient_lambda_1se']):+.8f} "
                f"[{row['andersen_domain']}]"
            )


if __name__ == "__main__":
    main()
