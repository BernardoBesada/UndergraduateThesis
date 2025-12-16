---
output: html_document
---
<style type="text/css">
  body {
    font-size: 12pt;
  }
  .center {
    text-align: center;
    padding: 30px 0;
  }
  img {
    width: 70%;
  }
</style>

## About

The webapp is divided into three sections:

### 1. User guide

This section describes the use of the webapp. It defines the expected user input as well as how the results are displayed.

### 2. Results

This section shows the results of the method application. On the left it shows the weights assigned to each criterion and on the right a choropleth map where it's possible to hover to see the score assigned by the model to each alternative.

Initially it shows the results for the data used in the paper, but if the user provides their own data it will show the weights for each criterion provided by the user and an option to download a CSV with the scores for each alternative. If the user also provides a shapefile, the webapp will also plot the choropleth map.

<div class="center">
  <img src="www/results_screen.png" alt="results screen">
</div>

### 3. Data

This section is where the data used in the paper is shown and the user can upload their own data.

Here the user can choose whether they want to use the data used in the research or input their own data. If they choose to use the research data, the options will be blocked and the results tab will show the results for the research data.

<div class="center">
  <img src="www/research_data_data_screen.png" alt="research data">
</div>

If they choose to not use the research data, they will be prompted to upload a CSV. The separator on the CSV must be a comma and the decimal separator of numeric values must be a point and they can't have thousand separators. The user must also upload a zip file with two folder, where each folder will contain a .xlsx with the historic data for a source for each alternative to be evaluated. There will also be a prompt asking if the user wishes to upload a shapefile, if they do, a space to upload it will appear.

<div class="center">
  <img src="www/upload_files.png" alt="upload files">
</div>

After uploading the CSV and zip file, the user will have to select the name of the column containing the name of the alternatives and the name of the column containing the id of the alternatives. For example, in the research data each municipality has a name and an associated numeric id, because there can be multiple municipalities with the same name. Those two columns can be equal, however if a shapefile was uploaded the id column name must have a column with the same name and same values in it.

There is also a space where the user can select the cost-type attributes, in other words, the criteria which are meant to be minimized. As an example, in the research, alternatives with more employment are desired, so the box for the employed population criterion is ticked. On the other side, alternatives with higher wind speeds are considered better, so the box with wind speed criterion is not ticked.

In the end of the section there is also a table displaying the data being used.

<div class="center">
  <img src="www/data_names_choices.png" alt="user choices">
</div>
