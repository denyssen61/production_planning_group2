# EMU341 – Production Planning | Group 2

**Hacettepe University – Department of Industrial Engineering**

## Project Links

- **Live Application:** [Posit Cloud](https://denyssen61-production-planning-group2.share.connect.posit.cloud/)
- **Source Code:** [GitHub Repository](https://github.com/denyssen61/production_planning_group2)

## Project Overview

This project is an interactive decision-support application developed using R and Shiny for the EMU341 Production Planning course.

The application brings together the production planning methods covered in the lectures and assignments. Users can enter their own data, adjust model parameters, compare alternative solutions, and analyze the results through tables and graphs.

The application consists of six main subject areas: Learning Curve, Forecasting, Aggregate Planning, Facility Layout, Facility Location, and Inventory Management.

## 1. Learning Curve

This module examines how production time decreases as cumulative production experience increases.

- **Inputs:** Initial production time, learning rate, and production quantity.
- **Outputs:** Estimated production times and graphical representation of the learning effect.

## 2. Forecasting

This module estimates future demand using historical observations and allows users to compare forecasting methods for different demand patterns.

| Method | Description |
|---|---|
| Moving Average (MA) | Forecasts demand using the average of recent observations. |
| Weighted Moving Average (WMA) | Assigns different weights to recent observations. |
| Simple Exponential Smoothing (SES) | Updates forecasts using a smoothing parameter. |
| Quick and Dirty Method | Estimates seasonal factors from historical demand. |
| Holt's Method | Forecasts demand by considering level and trend components. |
| Seasonal Decomposition | Separates trend and seasonal effects to generate forecasts. |
| Winters' Method | Forecasts demand by considering level, trend, and seasonality. |
| Box-Jenkins (AR, MA, ARMA, ARIMA) | Models time-series dependence and generates forecasts. |
| Linear and Quadratic Regression | Estimates demand using fitted trend relationships. |

The module provides forecast tables, actual-versus-forecast graphs, and forecast accuracy measures such as MAD, MSE, and MAPE, where applicable.

The Box-Jenkins section also provides ACF and PACF plots and residual diagnostics.

## 3. Aggregate Planning

This module develops medium-term production plans by considering demand, workforce, production capacity, inventory, and relevant costs.

| Method | Description |
|---|---|
| Chase Strategy | Adjusts workforce and production according to demand. |
| Level Strategy | Maintains a stable workforce while managing inventory. |
| Mixed Strategy | Combines workforce adjustments with periods of stable workforce. |
| Linear Programming (LP) | Determines a cost-minimizing production plan subject to model constraints. |
| Transportation Method | Allocates production capacity using the Northwest Corner and Cheapest Cell methods. |
| Disaggregation | Allocates an aggregate production plan among individual products using the square-root rule. |

The module provides period-by-period production plans, workforce levels, hiring and firing decisions, inventory levels, overtime and subcontracting decisions where applicable, and total planning costs.

Users can compare planning strategies and evaluate different demand, capacity, and cost scenarios.

## 4. Facility Layout

This module evaluates department arrangements and assignment decisions to improve facility efficiency and reduce material handling costs.

| Method | Description |
|---|---|
| From-To Chart | Calculates material handling costs based on flows, distances, and unit handling costs. |
| Hungarian Method | Determines minimum-cost assignments. |
| Pairwise Exchange (Simplified CRAFT) | Iteratively evaluates department exchanges to reduce material handling costs. |

The module provides cost matrices, assignment results, layout configurations, and total cost comparisons where applicable.

## 5. Facility Location

This module supports the evaluation of alternative facility locations and the determination of suitable locations for new facilities.

| Method | Description |
|---|---|
| Factor Rating | Compares candidate locations using weighted evaluation criteria. |
| Break-Even Analysis | Compares fixed and variable costs at different production volumes. |
| Load-Distance Method | Evaluates locations using weighted distances and material flows. |
| Center of Gravity | Estimates facility location using weighted coordinates. |
| Weighted Median | Determines a single-facility location under rectilinear distance. |
| Weiszfeld Method | Iteratively determines a single-facility location under Euclidean distance. |

The module provides comparative scores, cost comparisons, break-even points, location coordinates, and graphical results depending on the selected method.

## 6. Inventory Management

This module supports inventory classification and replenishment decisions under deterministic and stochastic demand.

| Method | Description |
|---|---|
| ABC Analysis | Classifies inventory items according to annual consumption value. |
| Economic Order Quantity (EOQ) | Determines an economic order quantity by balancing ordering and holding costs. |
| Economic Production Quantity (EPQ) | Determines an economic production lot size under a finite production rate. |
| All-Units Quantity Discounts | Compares feasible order quantities and total costs across different price tiers. |
| Newsvendor Model - Normal Demand | Determines a single-period order quantity under normally distributed demand. |
| Newsvendor Model - Discrete Demand | Determines a single-period order quantity using a discrete demand distribution. |

The module provides inventory classifications, recommended order quantities, production lot sizes, reorder points, relevant cost calculations, and graphical results where applicable.

## Assignment Alignment

The application follows the progression of the EMU341 course assignments.

| Assignment | Related Application Content |
|---|---|
| Assignment 1 | R/Shiny project structure, Learning Curve, and Moving Average |
| Assignment 2 | Forecasting methods and forecast accuracy evaluation |
| Assignment 3 | Aggregate Planning, Transportation, and Disaggregation |
| Assignment 4 | Facility Layout and Facility Location |
| Assignment 5 | Inventory Management under deterministic and stochastic demand |

## How to Use the Application

1. Open the live application using the Posit Cloud link.
2. Select the desired subject area and method from the navigation menu.
3. Use the example data, enter your own values, or upload data where an upload option is available.
4. Set the required model parameters and perform the calculation.
5. Review the resulting tables, graphs, recommended decisions, and cost or error measures.
6. Adjust the inputs to analyze alternative scenarios and compare results.

## Technologies Used

- **R:** Numerical calculations, statistical methods, and optimization.
- **Shiny:** Interactive web application interface.
- **GitHub:** Source code management and team collaboration.
- **Posit Connect Cloud:** Application deployment and online access.

## Group Members

| Name | Student ID |
|---|---|
| Abdulhamid Arlı | 2230469058 |
| Denys Şen | 2230469031 |
| İbrahim Arıçoban | 2230469029 |
| İrem Top | 2230469024 |
