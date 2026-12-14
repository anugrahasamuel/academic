# Unequal Discipline: Texas K–12 Disciplinary Equity

**Course:** EPPS 6356 – Data Visualization  
**Student:** Anugraha Samuel Gloria  
**Assignment 8 – Dashboard Project Plan**

## 1. Research Question and Audience

How do disciplinary risks vary across racial and ethnic groups in Texas public school districts, and how have these patterns changed over time? The project aims to help education policymakers, school administrators, researchers, and education equity advocates understand disparities in school discipline through accessible and interactive visualizations.

## 2. Data

The project uses publicly available disciplinary records from the Texas Education Agency (TEA). The preliminary dashboard focuses on three academic years, 2018–19 through 2020–21, using 10,821 district-year-action observations. Key variables include district identification, academic year, enrollment, disciplinary action type, overall disciplinary risk, and disciplinary risk among Black, Hispanic, and White students.

The analysis examines in-school suspensions (ISS), out-of-school suspensions (OSS), and Disciplinary Alternative Education Program (DAEP) placements. Missing observations will be excluded from the relevant calculations rather than treated as zero.

## 3. Proposed Visualizations

- **Line chart — Comparison over time:** Illustrates changes in disciplinary risk across academic years.
- **Grouped column chart — Comparison among items:** Compares disciplinary risks across racial and ethnic groups using a common measurement scale.
- **Horizontal bar chart — Comparison among items:** Compares typical district-level disciplinary risks across the three disciplinary action categories.

The chart selections follow Andrew Abela's *Chart Suggestions: A Thought-Starter* framework.

## 4. Interaction

The dashboard will provide interactive hover tooltips, chart zooming, and selectable legend categories through Plotly. Users will be able to examine individual values and compare disciplinary patterns across student groups and academic years. Future development will introduce more advanced filtering and geographic comparisons.

## 5. Deployment

The prototype will be developed using R and Quarto Dashboard with Plotly for interactivity. It will be published on GitHub Pages through the academic website. This approach supports accessible browser-based visualization, reproducibility, and future expansion into a fully reactive dashboard.

## References

Texas Education Agency. Discipline Reports. https://tea.texas.gov/data-reports/student-data/discipline-data-products/discipline-reports

Abela, Andrew. 2009. *Chart Suggestions: A Thought-Starter.* Extreme Presentation.