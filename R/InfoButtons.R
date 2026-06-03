### Disclaimer ####
disclaimer_text <- '
<h2>bmco-pwr: Bayesian analysis with Multiple Categorical Outcomes - Power analysis </h2>
<p>Version 0.0.2, created by <a href="https://www.researchgate.net/profile/Xynthia-Kavelaars">Xynthia Kavelaars</a>    
<a id="cy-effective-orcid-url" class="underline" href="https://orcid.org/0000-0003-1600-3153" target="orcid.widget"
rel="me noopener noreferrer" style="vertical-align: top"> <img src="https://orcid.org/sites/default/files/images/orcid_16x16.png"
style="width: 1em; margin-inline-start: 0.5em" alt="ORCID iD icon"/></a>
<a href="https://github.com/XynthiaKavelaars" target="_blank">
  <i class="fa-brands fa-github"></i>
</a><p>

<p>This Shiny App is designed to help users compute required sample sizes for group comparison with multiple binary outcomes with Bayesian techniques.
A technical background of the analysis method and sample size computations is given in the following papers, which you might consider citing when using this app:<p>
<ul>
<li><p>Kavelaars, X., Mulder, J. & Kaptein, M. (2020) Decision-making with multiple correlated binary outcomes in clinical trials. 
<em>Statistical Methods in Medical Research, 29(11)</em>:3265-3277. 
<a href="http://doi.org/10.1177/0962280220922256">doi: 10.1177/0962280220922256<a></p></li>
<li><p>Kavelaars, X., Mulder, J. & Kaptein, M. (2020)  
Bayesian Multivariate Logistic Regression for Superiority and Inferiority Decision-Making under Observable Treatment Heterogeneity. 
<em>Multivariate Behavioral Research, 59</em>(4), 859–882. 
<a href="https://doi.org/10.1080/00273171.2024.2337340">doi:10.1080/00273171.2024.2337340<a></p></li>
</ul>

<p>A non-technical introduction to the Bayesian multivariate analysis procedure for binary outcome variables is given in:</p>
<ul>
<li>
<p>Kavelaars (2020). Going multivariate in clinical trial studies: A Bayesian framework for multiple binary outcomes. In R. Van de Schoot & M. Miocevic (Eds.) <em>Small Sample Size Solutions: A Guide for Applied Researchers and Practitioners</em> (pp. 139 - 154). London: Routledge. 
<a href="https://doi.org/10.4324/9780429273872">doi: 10.4324/9780429273872</a></p>
</li>
</ul>
<p></p>

<p>A vignette can soon be found at <a href="https://xynthiakavelaars.github.io/OpenInferenceLab">Teh Open Inference Lab</a></p>


<p>Bayesian analyses with multiple correlated binary outcomes can be performed with the <code>bmco</code> package in <code>R</code>. 
The <code>bmco</code> package can be found at <a href="https://www.github.com/XynthiaKavelaars/bmco">https://www.github.com/XynthiaKavelaars/bmco</a>.</p>

<p>The app repository can be found at <a href="https://www.github.com/XynthiaKavelaars/bmco-pwrShiny">https://www.github.com/XynthiaKavelaars/bmco-pwrShiny</a>
and issues can be left at <a href="https://www.github.com/XynthiaKavelaars/bmco-pwrShiny/issues">https://www.github.com/XynthiaKavelaars/bmco-pwrShiny/issues</a>.</p>

<center><img src="https://mirrors.creativecommons.org/presskit/buttons/88x31/png/by-nc.png" alt="CC-BY-NC License" width="100" height="40"/></center>
'

### Input information ####
input_text <- "
<p>This app supports three types of input information for the analysis of two binary outcome variables:</p>
<ul>
<li>Succes probabilities: For each treatment, estimated success probabilities of all individual outcomes should be entered, along with an estimate of the correlation between these outcomes.</li>
<li>Joint response probabilities: For each treatment, estimated probabilities of each possible response combination should be entered. 
</li>
<li>Anticipated data: For each treatment, estimated frequencies of each possible responde combination should be entered.</li>
</ul>
<br>
<p>Only one of these input types has to be entered.</p>
"

#### Joint responsibilities ####
phi_text <- "
<p>For each treatment (A and B), estimated probabilities of each possible response combination (e.g., success on both outcomes, succes on outcome 1 and failure on outcome 2, etc.) should be entered. 
The margins of the input table show the success and failure probabilities of individual outcomes.</p>

<p>Each of the joint response categories can handle values between 0 and 1. 
The sum of the four joint response categories should equal exactly 1, and is shown in the cell in the lower right corner.</p>
"

#### Success probabilities ####
theta_text <- "
<p>For each treatment (A and B), estimated success probabilities of individual outcome variables (e.g., succes on outcome 1, etc.) should be entered. 
Further, the estimated correlation between outcome variables should be entered. </p>

<p>Success probabilities can handle values between 0 and 1, while correlations can handle values between -1 and +1.</p>
"

#### Anticipated data ####
s_text <- "
<p>For each treatment (A and B), estimated frequencies of each possible response combination (e.g., success on both outcomes, succes on outcome 1 and failure on outcome 2, etc.) should be entered. 
The margins of the input table show the success and failure frequencies of individual outcomes.</p>
"

### Decision rules ####
#### Single rule ####
rule_single_text <- "
<p>Under the Single rule, a treatment is considerd superior (inferior)
when there is sufficient evidence (i.e., when the Bayesian posterior probability is large enough) 
that the treatment difference is larger (smaller) than zero on the primary outcome. 
All other outcomes variables are ignored in decision-making and the results of the analyses are 
identical to the univariate equivalent of the analysis based on a beta prior distribution and a Bernoulli likelihood.</p>
<p>This decision rule requires the primary outcome to be prespecified prior to the data analysis.</p>
"

#### All rule ####
rule_all_text <- "
Under the All rule, a treatment is considered superior (inferior)
when there is sufficient evidence (i.e., when the Bayesian posterior probability is large enough)
that the treatment difference on both outcome variables is larger (smaller) than zero."

#### Any rule ####
rule_any_text <- "
<p>Under the Any rule, a treatment is considered superior (inferior)
when there is sufficient evidence (i.e., when the Bayesian posterior probability is large enough)
that the treatment difference on one of the outcome variables is larger (smaller) than zero.
For this rule, no primary outcome variable has to be specified in advance.</p> 

<p>Since this rule basically performs two hypothesis tests (one for each outcome), a Bonferroni correction is applied to account for multiple testing.
This should be applied in the analysis to achieve the anticipated power.</p>
"

#### Compensatory rule ####
rule_comp_text <- "
<p>Under the Compensatory rule, a treatment is considered superior (inferior)
when there is sufficient evidence (i.e., when the Bayesian posterior probability is large enough)
that the treatment difference on the (weighted) combination of outcome variables is larger (smaller) than zero.</p>

<p>This decision rule has the following properties: 
<ul>
<li>Outcomes with different importances can be formally integrated in a single decision, 
without the need to a) weigh different analysis results manually and combine them into a decision; or b) disregard secondary outcomes altogether in the decision. 
For example, a primary and a secondary outcome variable can be combined by assigning the primary outcome more weight than the secondary outcome.</li>
<li>The rule has a compensatory mechanism, implying that a small negative effect can still lead to a superiority decision when compensated by a larger positive effect. 
The assignment of weights automatically adjusts the stringency of the compensatory property: the larger the weight, the smaller the acceptable negative effect.
</li>
</ul>
</p>
<p>For this rule, weights of each outcome have to be specified in advance.
The weights sum to one.</p> 
"
## Test info ####
#### One-sided test ####
os_test_text <- "
<p>The one-sided test tests whether treatment A is superior to treatment B, according to the specified decision rule.</p>
"

#### Two-sided test ####
ts_test_text <- "
<p>The two-sided test tests whether treatment A is superior or inferior to treatment B according to the specified decision rule.</p>
"

### Plots ####
#### Plot power curves ####
plot_power_text <- "
<p>If desired, power curves can be requested. 
These power curves give some idea of uncertainty around the selected sample size. 
The power curves demonstrate how statistical power would change when 
<ul>
<li> One parameter changes, while all other parameters remain the same.
If small changes in the parameter show large effects on power, then one should be aware of a serious risk of under- or overpowerment;</li>
<li> The sample size changes, while all other parameters remain the same. </li>
</ul>
</p>
"

#### Plot success probabilities ####
plot_theta_text <- "
Here information about plot of bivariate posterior success probabilities"

#### Plot treatment difference ####
plot_delta_text <- "Herer information about plot of bivariate posterior treatment difference"