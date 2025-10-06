-Visitor-Crow-Interactions in Zoo Schönbrunn-

Kleptoparasitism is used by many species to acquire food to reduce the costs of foraging. 
However, stealing from others comes with risks and can lead to conflicts, especially in the context of human-animal relationships. 
In this study we want to find out whether crows target specific types of humans for stealing. 
We observed wild crow populations in the Zoo Schönbrunn at four different sites, two of them containing kiosks to buy food and two without.
Data was collected on events of stealing, visitor density, age of visitors, group size, type of food and large objects the visitors carried with them. 
We predicted that crows would avoid large groups of visitors and prefer stealing from humans carrying large objects. 
Our results showed that kleptoparasitism rarely ever happens but that crows are purposely fed by the visitors most of the time. 
Recorded human-animal interactions occurred more often in larger visitor groups. The objects they carried with them did not seem to have an impact. 
All in all, this study shows that interactions between crows and visitors are generally of a mutualistic nature.

Overview
	•	Data: feeding and robbery are continuous proportions constrained to [0, 1]. Predictors are categorical (some ordinal, some nominal).
	•	Core aims: (1) test mean differences across categories; (2) when an order exists, test for monotonic trends.
Preprocessing
	1	Lock factor levels for reproducibility and meaningful ordering: Group_size: Single < Pair < Group; age: Child < Child and Adult < Adult < Old; visitor_density: Low < Middle < High; place: Polar bears, Cheetah, Nyala, Budgerigars.
	2	Ensure numeric for outcomes and drop NAs within each analysis block.
Assumption checks (normality & homoscedasticity)
	•	Before ANOVA, check:
	◦	Residual normality: shapiro.test(residuals(model)), plus QQ-plots.
	◦	Equal variances: car::leveneTest() (or Bartlett under normality).
	•	Bounded responses often show skew/heteroskedasticity. If normal approximation is doubtful:
	◦	Kruskal–Wallis as a nonparametric alternative,
	◦	Beta regression (after adjusting 0/1),
	◦	or transformation (e.g., logit, arcsin√) followed by linear models.
	•	In this script, ANOVA provides a simple, comparable summary; Spearman supplements it for ordinal predictors to capture monotonicity.
Rationale by analysis block
1) Group size
	•	Plots: Boxplot+jitter to show distribution; mean+normal-approx CI; bar charts for compact summaries.
	•	Tests:
	◦	Spearman (ordinal coding 1–3) to assess monotonic association.
	◦	ANOVA for mean differences across the three groups.
	•	Assumptions: check residual normality/variance; use Kruskal–Wallis if violated.
2) Weather (Cloudy/Rainy/Sunny)
	•	Plots: Mean bars with CI.
	•	Test: ANOVA (nominal 3-level factor). Mean differences are primary; correlation is not meaningful here.
3) Age
	•	Plots: Boxplot+jitter and mean bars.
	•	Tests:
	◦	Spearman for the ordered age levels (trend).
	◦	ANOVA for mean differences.
4) Visitor density
	•	Plots: Boxplot+jitter and mean bars.
	•	Tests:
	◦	Spearman for the ordered density levels (trend).
	◦	ANOVA for mean differences.
5) Food type
	•	Plots: Mean bars with a gradient fill; Boxplot+jitter for distribution.
	•	Test: ANOVA across multiple nominal levels (primary inference).
	•	Note on Spearman: Ranking food_type is arbitrary (nominal), so Spearman is exploratory only; rely on ANOVA for formal conclusions.
6) Place (+Kiosk)
	•	Plots: Mean bars with kiosk (With/Without) as the fill to visualize conditional patterns.
	•	Test: ANOVA across places; optionally extend to a 2-factor model (Place × Kiosk) if factorial inference is desired.
Effect sizes & post hoc (recommended)
	•	Report η²/ω² with ANOVA.
	•	If significant, follow up with Tukey HSD (parametric) or Dunn with BH after Kruskal–Wallis.
Visualization notes
	•	Boxplot+jitter reveals distribution, outliers, and sample size cues;
	•	Bar(mean)+CI is compact but hides distribution; consider bootstrap CIs when normal approximation is doubtful.
Interpretation guide
	•	Spearman r: sign gives direction of monotonic trend with ordered categories.
	•	ANOVA p: if p < .05, at least one group mean differs → report post hoc contrasts.
	•	Proportions: boundary masses at 0/1 can distort normal-based inferences; always pair plots with statistics.
