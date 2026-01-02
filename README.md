# Capstone Project: Data Analysis and Predictive Modeling

This repository contains the capstone project focused on constituent demographics and peer-to-peer donation analysis.

## Project Structure

```
capstone-project/
├── notebooks/          # Jupyter notebooks for analysis and modeling
├── scripts/           # R and Python scripts
├── docs/             # Documentation and reports
└── data/             # Data files (not tracked in git)
```

## Notebooks

### Cons_Demo_Cleaning_Setup.ipynb
Data cleaning and preprocessing for constituent demographic data.

### cons_demo_inference_v3.ipynb
Inference and prediction models for constituent demographics.

### p2p_donations_notebook_v4.ipynb
Analysis of peer-to-peer donation patterns and behavior.

## Scripts

### ms150_rcm_v3.r
R script for recency, frequency, monetary (RFM) analysis.

## Setup

### Python Environment
```bash
# Create virtual environment
python -m venv venv
source venv/bin/activate  # On Windows: venv\Scripts\activate

# Install dependencies
pip install -r requirements.txt
```

### R Environment
```R
# Install required packages
install.packages(c("tidyverse", "caret", "other_packages"))
```

## Usage

1. Start with the cleaning notebook to preprocess raw data
2. Run inference models using cons_demo_inference_v3.ipynb
3. Analyze donation patterns with p2p_donations_notebook_v4.ipynb

## Requirements

- Python 3.8+
- R 4.0+
- Jupyter Notebook/Lab

## License

[Choose appropriate license]

## Contact

[Your contact information]
