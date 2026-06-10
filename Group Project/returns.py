# ---
# jupyter:
#   jupytext:
#     cell_metadata_filter: -all
#     formats: py:percent,ipynb:percent
#     text_representation:
#       extension: .py
#       format_name: percent
#       format_version: '1.3'
#       jupytext_version: 1.19.1
# ---

# %%
# Libraries

# %%
import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
from pandas.core import missing
import seaborn as sns
from pandas.core.methods import describe
from sklearn.experimental import enable_iterative_imputer  # Required for this feature
from sklearn.impute import IterativeImputer


# Load and look at the data
# %%
train_stock = pd.read_csv("./data/train.csv")

# Check the missing values
# %%
train_stock_tr = train_stock.transpose()
train_stock_tr['counts'] = train_stock_tr.count(1) # Get the non-missing value count
nobs = len(train_stock.index)
train_stock_tr['missing_prop'] = 1-(train_stock_tr['counts']/nobs)

# %%
# Eplore the Missing values
train_stock_tr = train_stock_tr.sort_values('missing_prop', ascending=True)
plt.rcParams['figure.dpi'] = 120  # Crisp lines
plt.rcParams['font.size'] = 9     # Legible labels
num_features = len(train_stock_tr)
dynamic_height = max(6, num_features * 0.22)
fig, ax = plt.subplots(figsize=(10, dynamic_height))

families = [i[0] for i in train_stock_tr.index]
palette = sns.color_palette("viridis", n_colors=len(set(families)))
family_map = {fam: palette[i] for i, fam in enumerate(sorted(set(families)))}
colors = [family_map[f] for f in families]
ax.barh(train_stock_tr.index, train_stock_tr['missing_prop'], color=colors)
ax.set_title(f'Missingness Ranking (N={num_features})', fontsize=14, pad=20)
ax.set_xlabel('Proportion of Missing Values', fontsize=11)
ax.grid(axis='x', linestyle='--', alpha=0.4)
sns.despine(left=True, bottom=True)
plt.savefig('misingness_ranking.png')
plt.show()



# Drop the variables with more than 50% missing observations
# %%
train_stock_tr = train_stock_tr[train_stock_tr['missing_prop'] < 0.5]
train_stock = train_stock[train_stock_tr.index]

# Check the chronology of the remaining missing data
# %%
missing_props = train_stock.isnull().mean()
still_missing = missing_props[missing_props > 0].index.tolist()
still_missing_sorted = missing_props[still_missing].sort_values(ascending=False).index.tolist()

sns.heatmap(train_stock[still_missing_sorted].isnull(), cbar=False, cmap='viridis')
plt.title(f"Tier 2 Feature Audit ({len(still_missing)} variables)")
plt.xlabel("Features (Sorted by amount of missingness)")
plt.ylabel("Time (date_id)")
plt.show()

# Check which date index is best to start from
# %%
missing_props = missing_props.index.tolist()
record_start_idx = {col: train_stock[col].first_valid_index() for col in missing_props}
record_start = pd.DataFrame([record_start_idx.values()],columns = record_start_idx.keys())
record_start = record_start.transpose()
record_start['vars'] = record_start.index
record_start.index = range(1, len(record_start)+1)
record_start_count = record_start.groupby(0).count()
record_start_count['cumulative']=record_start_count['vars'].cumsum()
record_start_count

# %%
plt.step(record_start_count.index, record_start_count['cumulative'], 
         where='post', color='teal', linewidth=2, label='Active Features')


plt.title('Feature Onboarding: Identifying the Stable Regime', fontsize=14)
plt.xlabel('date_id', fontsize=12)
plt.ylabel('Total Number of Features', fontsize=12)
plt.grid(axis='y', linestyle='--', alpha=0.7)
plt.legend()

plt.show()

# %%
cutoff_date_id = int(record_start_count['vars'].idxmax())
print(cutoff_date_id) # Identify

# %%
train_stock = train_stock[train_stock['date_id']>=cutoff_date_id] # Filter out the data_id, before most of tha variables are introduced

# [markodown]
# Check the remaining missing

# %%
latercomers = record_start[record_start[0] > 1006]
latercomers = latercomers.sort_values(0)
latercomers['time_late'] = latercomers[0] - 1006
latercomers


print(f"Number of latecomers: {len(latercomers)}")
print(latercomers)

# %%
train_stock[latercomers['vars']].tail()

# %%
# 'initial_strategy' fills with median first, then improves it iteratively
imputer = IterativeImputer(max_iter=10, random_state=42, initial_strategy='median')

# This will 'learn' the relationships between features to fill the 14 latecomers
train_stock_imputed = imputer.fit_transform(train_stock)

train_stock_final = pd.DataFrame(train_stock_imputed, columns=train_stock.columns, index=train_stock.index)

# %%
cols_with_nans = train_stock.columns[train_stock.isna().any()].tolist()

for col in cols_with_nans:
    # 1 indicates 'this was an imputed guess', 0 indicates 'this is real'
    train_stock_final[f'{col}_was_missing'] = train_stock[col].isna().astype(int)
