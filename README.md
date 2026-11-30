# jamirt

Item Response Theory (IRT) for [jamovi](https://www.jamovi.org), built on the R package [mirt](https://cran.r-project.org/package=mirt).

## Analyses

### Model types
The module allows for fitting a wide variety of Item Response Theory models. 1PL, 2PL, 3PL, 4PL and asymmetric models are available for dichotomous items, while the graded response model, generalized partial credit model, nominal response model and the nested logistic family of models are available for polytomous items. Furthermore, the module includes ideal point models for dichotomous and polytomous data, including the ideal point model, hyperbolic cosine model and generalized graded unfolding model. Besides this, the module also allows for fitting the unipolar log-logistic model. More restrictive versions of some of these models are also supported.

Multidimensional IRT models are also supported by the module; a choice between compensatory and partly compensatory models is provided when possible.

### Model fit and assumptions
The module offers various global and local fit indices and tests, including limited-information indices such as *M<sub>2</sub>*. Relative fit indices and person fit indices are also included in the package. Visual methods for fit assessment are also supported.

The module also allows for testing local dependence and calculating residual correlations.

### Visualisation
The module offers visualisation tools for item characteristic curves, category characteristic curves and test characteristic curves (surfaces in case of multidimensional models), as well as various supporting curves such as operating characteristic curves and subjective category curves.

### Item and test information
The module contains functions for calculation and visualisation of information provided by the items and test as a whole and also allows for calculating derived indices, such as the standard error of measurement or the conditional reliability function and information loss plot.

### Item and scale analysis and item features
The module includes a number of utility functions and graphs, such as the scatterplot of the item discriminations vs. difficulties, the item-person map (Wright map) or the Guttman scalogram.

Furthermore, the module offers functionalities for testing item features (i.e. fitting a mixed model to predict the item difficulty parameters).

### Model comparison
Nested and non-nested (i.e. Vuong test) tests are offered to compare between different models or model versions.

### Differential item and test functioning
The package supports options to fit multiple-group IRT models and conduct various tests of differential item and test functioning. The module offers backward and forward DIF tests with an option for sequential tests. Various visualisation methods for DIF and DTF are supported, as well as calculation of effect size.

### Aberrant responses
The module includes various indices of aberrant responses, functionalities for flagging such respondents, and visualisation methods for the person response function.

### Calibration design
Contains functionalities for planning an optimal single-stage and multistage designs for calibrating item parameters.

### Optimal test design
Offers an interface to assemble a test of target length to fit a desired information curve shape.

### Test form equating
Calculation of linking coefficients between two test forms and linked item parameters is also supported by the module.

### Test security
The module contains various indices and flagging functionalities for detecting answer copying, answer similarity and item preknowledge on suspected leaked items.

## License

GPL (>= 3). See [LICENSE](LICENSE).

## Author

Dr. phil. Augustin Mutak (mutak94@gmail.com)