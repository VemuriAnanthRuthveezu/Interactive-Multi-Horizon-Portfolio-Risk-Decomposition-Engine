# Interactive-Multi-Horizon-Portfolio-Risk-Decomposition-Engine
A complete end to end R model to measure tail risk. The model runs on complete user defined inputs and is customizable. It computes tail risk in 3 paths FHS, VaR and ES. It provides a executive summary tables on portfolio risk ,component risk ,FHS and error sensitivity and back tests . The model explores parametric and non-parametric (like GARCH , EMWA and Monte Carlo respectively) methods in computation of volatility and provides a comparison table. The results are back tested &amp; and a gist of the back tests gets attached at the end of the summary tables. The model produces two graphical illustrations based on the results and back tests . The first is the illustration of tail risks as measured by various paths on bell curve .Second is the back test showcasing the breaches of anticipated tail risks.

**ASSUMPTIONS**

1.If the portfolio contains a newly listed stock then to account for their usual less volatility and tight trading ranges the model assumes a daily volatility floor of 1.25% or   0.025 

2.Stocks with only 60-249 days of trading data may have earning jumps and circuit hits with may inflate the volatility to reduce this model uses empirical bayes shrinkage         n/(n+k) where k=120 (assumed)

3.To reduce the peer bias if compared with peer  and understated risk if compared with index the model uses 50/50 blend

4.The above assumptions are non existent if the overall input portfolio has more than 500 days of data

5.If the risk horizon is set as more than 1 day the model automatically switches to Recursive Path-Dependent Monte Carlo method


**A well diversified stock portfolio with imaginary invested and return amounts has been taken (for privacy reason) to display the components of the model**

**PORTFOLIO RISK SUMMARY TABLE AND GRAPH**

<img width="652" height="204" alt="image" src="https://github.com/user-attachments/assets/10cf5044-6f6b-431a-8364-82c527725844" /> , <img width="941" height="388" alt="image" src="https://github.com/user-attachments/assets/639febf4-6786-4558-be1e-821d3495249b" />


**COMPONENT RISK ATTRIBUTION TABLE**

<img width="768" height="210" alt="image" src="https://github.com/user-attachments/assets/dec353bc-b117-4e69-9157-a624bcf5ebcb" />

**FILTERED HISTORICAL SIMULATION TABLE**

<img width="785" height="244" alt="image" src="https://github.com/user-attachments/assets/2aee83f3-7549-430f-871d-06f83fc797b1" />

**MONTE CARLO ERROR & SENSITIVITY ANALYSIS TABLE**

<img width="629" height="270" alt="image" src="https://github.com/user-attachments/assets/6da62116-4807-4d31-83f9-1ea862c9bf87" />

**TRUE MULTIVARIATE VaR & ES BACKTESTING TABLE**

<img width="933" height="401" alt="image" src="https://github.com/user-attachments/assets/346793d9-220d-4eca-8bf7-a54e2484c366" /> , <img width="944" height="386" alt="image" src="https://github.com/user-attachments/assets/5d123bd7-275c-462c-bdf0-374aa720adbd" />









