# Viva guide — Roman Urdu + English
**Project kya hai?** PortStoch maritime ports ka historical congestion detect karta hai, monthly dwell time forecast karta hai aur hypothetical capacity scenarios evaluate karta hai. R mein HMM, GP aur Queuing Theory implement ki hain.

**HMM kyun?** Congestion state directly observed nahi hoti. Dwell time observations se Low, Moderate aur High latent states infer karte hain. Transition matrix state change ki probabilities batati hai.

**GP kyun?** Future dwell time ki prediction ke saath uncertainty milti hai. Kernel time points ki similarity define karta hai. Cholesky decomposition covariance calculations stable banati hai.

**Queue kya hai?** Vessels customers aur effective service channels servers hain. Lambda berth-entry proxy hai, mu service-rate proxy. Rho >= 1 par steady-state queue unstable hoti hai. Erlang-C waiting probability deta hai.

**Simulation kyun?** Mathematical model ko same assumptions ke under stochastic replications se compare kiya. 240 replications hui; eight scenarios mein theoretical waiting confidence interval ke andar thi. Ye real-world validation nahi hai.

**Best model?** GP ka mean RMSE 0.3373 days tha; persistence 0.3641. HMM three ports par best, GP Savannah par, persistence Seattle par. Har port ke liye same model best nahi.

**46/46 ka matlab?** Structural checks pass hain, forecasting accuracy 100% nahi. GP coverage 97.78% hai, jo interval coverage hai, accuracy nahi.

**Integration kaise?** HMM historical state, GP forecast risk, aur queue scenario ek decision-support output mein combine hote hain. Dwell time ko arrival rate mein directly convert nahi kiya.

**Limitations?** Missing months, AIS mode inconsistency, time-only GP, fixed HMM state count, January 2025 queue proxies, assumed distributions, hypothetical server counts, and unvalidated 2026 forecasts.

**Demo:** Overview, HMM states, GP interval, queue comparison, capacity planner, validation. LA 35 and Seattle 11 simulation-supported effective servers; LA mathematical standard 33. Explain that these are scenarios, not actual berth inventories.
