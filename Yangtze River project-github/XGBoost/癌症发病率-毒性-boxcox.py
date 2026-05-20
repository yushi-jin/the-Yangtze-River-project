import numpy as np
import pandas as pd
from xgboost import XGBRegressor
from sklearn.model_selection import train_test_split, GridSearchCV,cross_val_score
import shap
import pickle
import matplotlib.pyplot as plt
from sklearn.metrics import mean_squared_error, r2_score
from scipy import stats
import openpyxl



file_path = 'data.csv'  
data = pd.read_csv(file_path)
tox_data = data.iloc[:,19:58]
cols = list(range(19)) + list(range(27, data.shape[1]))
wat_data = data.iloc[:, cols]
wat_data= wat_data.dropna()

X = tox_data.iloc[:, :8]
for col in X:
        X[col], lambda_value = stats.boxcox(X[col] + 1e-6) 

y = tox_data.iloc[:, 8:]

X_train, X_test, y_train, y_test = train_test_split(X, y, test_size=0.1, random_state=random_seed)

xgb = XGBRegressor(learning_rate=0.3, n_estimators=50, max_depth=4, colsample_bytree=0.8, subsample=0.1, reg_lambda=0.1)
param_grid = {
    'learning_rate': [0.001,0.01,0.1],
    'n_estimators': [25, 50, 100],
    'max_depth': [1, 2, 4],
    'colsample_bytree': [0.6, 0.8, 1.0],
    'subsample': [0.1, 1.0],
    'reg_lambda': [0, 0.1, 1.0]
}

best_models = []          
best_params_list = []     
best_cv_scores = []       
test_metrics = []         
l_shap = []               

for i in range(y.shape[1]):
    print(f"training label {i+1}...")
    
    y_train_i = y_train.iloc[:, i] 
    y_test_i = y_test.iloc[:, i]
    
    gs = GridSearchCV(
        estimator=xgb,
        param_grid=param_grid,
        cv=5,                     
        scoring='r2',             
        n_jobs=-1,                
        verbose=1                 
    )
    
    gs.fit(X_train, y_train_i)
    
    best_model = gs.best_estimator_
    best_params = gs.best_params_
    best_cv_score = gs.best_score_   
    with open(f'best_model_boxcox_{i+1}_gs.pkl', 'wb') as file:
        pickle.dump(best_model, file)
    