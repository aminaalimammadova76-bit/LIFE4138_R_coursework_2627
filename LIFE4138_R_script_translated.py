import pandas as pd
import numpy as np

# Description of code function: This script loads an insect growth dataset, reshapes and cleans it, calculates summary statistics and percentage growth over time, and exports all results to CSV files.

#Input and output filenames
INPUT_CSV = "insect_growth.csv"
OUTPUT_LONG = "insect_growth_long.csv"
OUTPUT_SUMMARY = "growth_summary.csv"
OUTPUT_GROWTH = "percentage_growth.csv"
OUTPUT_GROWTH_SUMMARY = "percentage_growth_summary.csv"
OUTPUT_WIDE = "growth_summary_wide.csv"
OUTPUT_TRANSPOSED = "growth_summary_transposed.csv"

#Valid treatment names and measurement days
TREATMENTS = ["Low", "Moderate", "High"]
MEASUREMENT_DAYS = [0, 7, 14, 21]

#Reading the input file and checking that it has the required structure
def load_data(filename):
        
    df = pd.read_csv(filename)
    
    required_columns = [
        "individual",
        "treatment",
        "mass_day0",
        "mass_day7",
        "mass_day14",
        "mass_day21"
    ]
    
    #Stop with a specific message if any required columns are missing
    missing = [col for col in required_columns if col not in df.columns]
    if missing:
          raise ValueError(f"Missing required columns: {', '.join(missing)}")
        
    #Each individual should has unique row in the original wide-format data
    if df["individual"].duplicated().any():
        raise ValueError("Duplicate individual identifiers found")
        
    #Verify that all mass measurement columns contain numeric data
    mass_columns = [
        "mass_day0",
        "mass_day7",
        "mass_day14",
        "mass_day21"
    ]
    for col in mass_columns:
        if not pd.api.types.is_numeric_dtype(df[col]):
            raise ValueError(f"Body mass column '{col}' must contain numeric values")
            
    return df
    
#Convert wide mass columns into long format
def reshape_data(df):
   
    #Reshape the dataframe from wide to long using pandas melt
    long_data = pd.melt(
        df,
        id_vars=["individual", "treatment"], #Columns to keep fixed as identifiers
        value_vars=[col for col in df.columns if col.startswith("mass_day")],
        var_name="day",
        value_name="mass_mg"
    )
    
    #Extract exact numeric day values from column names (e.g., 'mass_day14' -> 14)
    long_data["day"] = long_data["day"].str.replace("mass_day", "").astype(float)
    
    return long_data
    
#Filter valid treatments, days, and positive non-missing mass values
def clean_data(df):
    
    #Keep only valid treatment groups defined in TREATMENTS
    df = df[df["treatment"].isin(TREATMENTS)]
    
    #Keep only valid measurement days
    df = df[df["day"].isin(MEASUREMENT_DAYS)]
    
    #Remove rows with missing mass values
    df = df.dropna(subset=["mass_mg"])
    
    #Remove biologically impossible zero or negative mass values
    df = df[df["mass_mg"] > 0]
    
    #Sort data cleanly by treatment, individual, and day
    df = df.sort_values(by=["treatment", "individual", "day"]).reset_index(drop=True)
    
    return df
    
#Calculate mean, standard deviation, sample size and SEM by treatment and day
def calculate_summary(df):
    
    summary = df.groupby(["treatment", "day"]).agg(
        mean_mass=("mass_mg", "mean"),
        sd_mass=("mass_mg", "std"),
        n=("mass_mg", "count")
    ).reset_index()
    
    #Compute standard error of the mean (SEM)
    summary["sem"] = summary["sd_mass"] / np.sqrt(summary["n"])
    
    #Order summary table by treatment and day
    summary = summary.sort_values(by=["treatment", "day"]).reset_index(drop=True)
    
    return summary
    
#Calculate percentage growth from day 0 to day 21 for each individual
def calculate_growth(df):
    
    #Filter dataset to baseline (day 0) and final (day 21) measurements
    growth_data = df[df["day"].isin([0, 21])]
    
    #Pivot back to wide format to place day 0 and day 21 side by side
    growth_data = growth_data.pivot(
        index=["individual", "treatment"],
        columns="day",
        values="mass_mg"
    ).reset_index()
    
    #Rename columns for clarity
    growth_data.columns.name = None
    growth_data = growth_data.rename(columns={0.0: "day0", 21.0: "day21"})

    #Retain only individuals with valid measurements at both day 0 and day 21
    growth_data = growth_data.dropna(subset=["day0", "day21"])
    
    #Calculate true percentage growth
    growth_data["percentage_growth"] = ((growth_data["day21"] - growth_data["day0"]) / growth_data["day0"]) * 100
    
    #Sort output by treatment and individual
    growth_data = growth_data.sort_values(by=["treatment", "individual"]).reset_index(drop=True)
    
    return growth_data
    
#Summarise percentage growth across treatment groups
def summarise_growth(df):
    
    growth_summary = df.groupby("treatment").agg(
        mean_growth=("percentage_growth", "mean"),
        sd_growth=("percentage_growth", "std"),
        n=("percentage_growth", "count")
    ).reset_index()
    
    #Calculate SEM for percentage growth
    growth_summary["sem"] = growth_summary["sd_growth"] / np.sqrt(growth_summary["n"])
    
    return growth_summary
    
#Reshape mean mass summary into wide and transposed formats
def reshape_summary(summary):
   
    mean_data = summary[["treatment", "day", "mean_mass"]]
    
# Pivot so each treatment group is a separate column
    wide_summary = mean_data.pivot(
        index="day",
        columns="treatment",
        values="mean_mass"
    ).reset_index()
    wide_summary.columns.name = None #Removes the auxiliary header name (treatment) left over from the pivot operation.
    
# Ensure rows are ordered chronologically by day
    wide_summary = wide_summary.sort_values(by="day").reset_index(drop=True)
    
# Transpose so rows are treatments and columns are days
    transposed = wide_summary.set_index("day")[TREATMENTS].T
    transposed.columns = [f"day{int(day)}" for day in transposed.columns]
    transposed = transposed.reset_index().rename(columns={"index": "treatment"})
    
    return {
        "wide": wide_summary,
        "transposed": transposed
    }
    
#Export all generated data frames to CSV files
def export_results(long_data, summary, growth_data, growth_summary, reshaped):
    
    long_data.to_csv(OUTPUT_LONG, index=False)
    summary.to_csv(OUTPUT_SUMMARY, index=False)
    growth_data.to_csv(OUTPUT_GROWTH, index=False)
    growth_summary.to_csv(OUTPUT_GROWTH_SUMMARY, index=False)
    reshaped["wide"].to_csv(OUTPUT_WIDE, index=False)
    reshaped["transposed"].to_csv(OUTPUT_TRANSPOSED, index=False)
    
    print("All results exported successfully.")

#Main execution pipeline
if __name__ == "__main__":
    df = load_data(INPUT_CSV)
    long_data = reshape_data(df)
    long_data = clean_data(long_data)
    summary = calculate_summary(long_data)
    growth_data = calculate_growth(long_data)
    growth_summary = summarise_growth(growth_data)
    reshaped = reshape_summary(summary)
    
    print("\nBody mass summary:")
    print(summary)
    
    print("\nPercentage growth summary:")
    print(growth_summary)
    
    export_results(long_data, summary, growth_data, growth_summary, reshaped)