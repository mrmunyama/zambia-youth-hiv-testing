So "mutate" adds columns to a table- which is essentially adding a new variable
- "if else" is condition based and is used when the outcome is binary. So if this, then A, otherwise B
- "case when" is also a condition and is used when there are multiple outcomes and we wish to state many rules.
* the above is particularly essential because survey data is rarely as you want it. 

THE PATTERN
** IF ELSE
- data(name) <- mutate(data, new_variable_name = value_if_true, value_if_false)
if_else() with a fixed "if false" value, as in your first Task B attempt
if_else() with a column as the "if false" value, to change only some rows

**CASE WHEN
- data(name) <- mutate(data, new_variable_name = case_when(
condition_1 - value_1,
condition_2 - value_2, 
.default = value_otherwise
))


PIPELINES
= There are pipelines, which are lines of code strung together to allow for R to run them consecutively. 
- The principle is 
data |> step 1 |> step 2 |> step 3

In our case, for exploratory purposes, we wished to obtain percentages at each age band. This required a couple of things: 
1. Filter- to take a particular column from a set and work with only that
2. Count (grouping variable, outcome)= this allows for counting rows of the outcome in each particular group
3. mutate to create a new column
4. arithmetic= n/sum(n)*100 for percentage
5. Add ungroup to avoid confusion-   mutate(pct = n / sum(n) * 100) |>
  ungroup()
6. count(): tally how many rows have each value
sum(n): add up the tally to get the total
n / sum(n): each value's share of the total
group_by(): make sum(n) the total within each group instead of overall

LOOKING FOR VARIABLES
var_label(ir_youth$v536)    # What is this question?
val_labels(ir_youth$v536)   # What do the codes mean?
count(ir_youth, v536)       # How many people have each answer?


Classifying visits reported as "one year ago" as within the 12-month window changed the share of young male visitors never tested only slightly, from 48.0% (95% CI 46.1–49.9) to 49.3% (47.5–51.1), and did not alter the pattern by age.