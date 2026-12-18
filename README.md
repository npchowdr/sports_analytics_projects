Neel Chowdri — Sports Analytics

I'm a sports data analyst who turns sport and fan data into decisions teams can act on, from draft evaluation and in-game win probability to season-ticket retention. I work in Python and R with player-tracking, play-by-play and business data, and I focus on models that are both accurate and explainable to coaches and front offices. I'm currently studying data science with a specialization in sports analytics and looking for roles in sport analytics.

📧 chowdri.neel@gmail.com · 💼 https://www.linkedin.com/in/neel-chowdri/ · 📊 https://www.kaggle.com/neelchowdri

<u>Projects</u>
The ARC Index: Combine tracking that predicts edge-rush success (NFL Big Data Bowl 2027, team submission) · Python	Built a Combine index from the 10-yard split and radius-matched "bend" measured in drill tracking. Across 37 edge rushers it predicts pressure beyond draft expectation (r = +0.38, p = 0.021), nearly 3× the 40-yard dash, and improves a pre-draft board when added to NGS scouting grades.

Defensive line pass rush: what the Combine predicts · Python	Built a situation-adjusted pressure-over-expected model from 2023–2025 game tracking (down, distance, formation, stance depth, game state), then tested which Combine traits predict it. Found that Run the Hoop drill tracking, measured as how sharply a player changes direction, relates to pressure over expected, while the 40-yard dash adds little. Checked results with bootstrap intervals, shuffled-player baselines and split-half reliability.	

NFL win probability model · R	Logistic regression win probability model on 2018–2019 nflfastR play-by-play. Added features for a score lead that matters more as time runs out, a pregame spread that fades during the game, timeouts left and which team gets the second-half kickoff. About 78% accuracy on a held-out test set, with win probability charts for individual games.	

Season ticket holder retention · R	Using an NFL team's ticketing data, built a random forest to predict which season ticket holders renew (82.5% accuracy). Then a logistic regression to explain why: holders who resell more of their games and non-PSL owners renew less, and attendance looks harmful only until you account for season (Simpson's paradox).	

Colts game analysis: integrity-first EDA · R Markdown	Pulled the Colts' 2025 Week 1 game with nflreadr and ran data integrity checks (key uniqueness, referential integrity, missingness, range and team consistency) before analyzing tempo, EPA, situational success rate, drives, players, penalties and play-calling trends.

</u>Technical skills</u>
Languages: Python (pandas, NumPy, SciPy, statsmodels, matplotlib), R (tidyverse, dplyr, ggplot2), SQL
Sports data: NFL Next Gen Stats player tracking, Combine sensor tracking, nflfastR / nflreadr play-by-play, ticketing and CRM data
Modeling: logistic and linear regression, random forests, expected-value models (pressure over expected, EPA), win probability, empirical Bayes shrinkage, signal filtering of tracking data
Evaluation: train/test splits, confusion matrices, AUC, bootstrap and permutation testing, out-of-sample validation
Tools: Jupyter, Kaggle Notebooks, RStudio, R Markdown, Git/GitHub