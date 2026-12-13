# Activity 2 (Group). Distance-Based Methods Applied to a Medical Analysis

## Objectives

The goal of this activity is to develop two distance-based models, one supervised and one unsupervised, on a dataset that allows studying the concept of frailty in older adults.

## Guidelines

In aging medicine, frailty is studied as a construct that includes basic and instrumental activities of daily living, health status, psychological characteristics, and so on. In general, a set of binary variables is studied to indicate the presence or absence of deficits.

The idea of this activity is to analyze data from a longitudinal sample in a study of older adults covering 2012 and 2015. Among many other variables, it includes information on deficits in 2012 and whether the individual dies or not between 2012 and 2015 based on 2015 information.

### 1. Supervised Model: KNN Classifier

Consider the data (`Base_deficit_y_muertos_112017_conesposos.dta`), which includes whether individuals died between 2012 and 2015 (variable `fallecido_15`) based on a set of 35 deficits. The goal is to build a KNN classifier to determine whether new individuals in one wave of the study will have a higher likelihood of dying or not in the next wave. This enables the possibility of implementing an intervention to reduce that risk.

It may be convenient to select only the variables to be studied. This can be done, for example, in R as follows (the activity can be solved in another software such as Python, so this is only illustrative):

```r
myvars2 <- c("h13_12_d_2", "h5_12_d_2", "h15d_12_d", "h17d_12_d", "h16d_12_d", "h19d_12_d", 
             "h7_12_d_2", "h11_12_d_2", "h27c_12_d_2", "h26c_12_d_2", "h28c_12_d_2", "h29c_12_d_2", 
             "c64_12_d", "c1_12_d", "c2a_12_d", "c73_12_d", "c49_8_12_d", "h3_12_d_2", 
             "c49_2_12_d", "c49_1_12_d", "c49_4_12_d", "c49_5_12_d", "c49_9_12_d", "c4_12_d", 
             "c22a_12_d", "c25b_12_d", "c26_12_d", "c12_12_menos10_d", "c6_12_d", "c32_12_d", 
             "c19_12_d", "e1b_12_d", "c69a_12_d", "fallecido_15", "c70_12_d", "c50b_12_d")

newdata2 <- Base_esp[myvars2]
```

And then rename the variables to something more indicative of what they represent:

```r
colnames(newdata2) <- c("Dress", "In_out_chair", "Walk", "Eat", "Groom", "Toilet",
                        "Stairs", "Lift", "Shop", "Meals", "Meds", "Finance", 
                        "Lost_weight", "Health", "H_change", "Bed", "Tired", "Walk_out", 
                        "Effort", "Depressed", "No_Happy", "Lone", "No_Energy", "High_BP", 
                        "Heart_attack", "CHF", "Stroke", "Cancer", "Diabetes", "Arthritis", 
                        "CLD", "Memory", "Grip", "Dead", "Anorexia", "Exercise")
```

In this way, the variables indicate difficulty (value `1`) or no difficulty (value `0`) with dressing, getting in and out of a chair, walking, eating, grooming, using the toilet, lifting heavy objects, shopping, cooking meals, taking medications, managing finances, as well as unexplained weight loss, health problems, health changes, getting out of bed, feeling tired, walking outside, feeling that everything is an effort, being depressed or not, being unhappy, feeling lonely, feeling without energy, having high blood pressure since the last follow-up, heart attack, chronic heart failure, stroke, cancer, diabetes, arthritis, lung problems, memory issues, difficulty grasping objects, whether death was reported between 2012 and 2015, having anorexia, and having difficulty exercising.

Then:

* Missing data is assumed to follow a Missing Completely at Random (MCAR) mechanism, so remove all observations with missing values in any of the variables.
* Since the number of individuals who die is low compared to those who do not, first use **precision** (remember this concept is different from accuracy) as the metric to determine the efficiency of the classifier. Remember to vary the value of $K$ up to an optimal value, meaning no overfitting while still obtaining good values for the metric of interest.
* Repeat the analysis using **sensitivity** (recall) as the metric to determine the efficiency of the classifier and the optimal value of $K$.

### 2. Unsupervised Model: K-Means Clustering

The researcher wants to determine whether, based on the deficits that make up the frailty set, groups of individuals with similar characteristics can be identified, and thus determine whether there are groups of individuals with similar frailty. To do so, using the filtered dataset after removing missing values from the previous step:

* Generate clusters using **k-means** to identify individuals with similar characteristics. Remember to vary $k$ to find the most appropriate value according to some measure, for example total within-cluster variation or another metric you know, such as silhouette.
* Once the clusters are obtained, identify which individuals belong to each group by creating an additional variable in the dataset indicating each individual's group membership, and try to give an interpretation to each group. For example, how each cluster might be named or what type of individuals make up each cluster based on the proportion of individuals presenting each deficit in each group.
* Regardless of the optimal $k$ chosen, run *k-means* with $k = 2$ and add a variable to the dataset indicating which group each individual belongs to. Again, try to give an interpretation to each cluster. The constructed variable will be useful in other activities used in some of the degree's transversal projects.

## Length and Format

The student must submit a **report in PDF of no more than ten pages** detailing the points above.

## Rubric

| Distance-Based Methods | Description | Max Score (points) | Weight (%) |
| :--- | :--- | :---: | :---: |
| **Criterion 1** | KNN development | 3 | 30% |
| **Criterion 2** | K-means development | 3 | 30% |
| **Criterion 3** | Comparison | 2 | 20% |
| **Criterion 4** | Future work | 1 | 10% |
| **Criterion 5** | Presentation | 1 | 10% |
| **Total** | | **10** | **100%** |