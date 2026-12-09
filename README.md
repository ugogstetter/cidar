# cidar
  [![R-CMD-check](https://github.com/ugogstetter/cidar/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/ugogstetter/cidar/actions/workflows/R-CMD-check.yaml)
  
`cidar` is an R package named with the acronym "Community-Involved Data Analysis in R". `cidar` was created for use by nonprofit staff, city planners, and anyone else within the United States interested in accessing, sharing, visualizing, and/or collecting data on their city or neighborhood. `cidar` seeks to make retrieval of existing data, merging of existing datasets, sharing of existing data, and collection of new data more accessible for individuals with limited time, resources, and data expertise.

`cidar`'s `retrieve_aggregated` and `retrieve_point_polygon` functions allow users to access data on a variety of variables from online datasets across disparate sources, for user-selected years and geographic areas. Thus, `cidar` addresses the issue of broad-scale data access.

Furthermore, `cidar`'s `web_app` function provides a method for users to easily create a web app which can display existing data as well as collect additional data from community members, thus addressing the issues of community data access and community inclusion in data collection. `web_app` can assist in balancing the need for community data collection with the limited time and resources of potential data collectors (e.g. urban planners and nonprofit staff) and of potential respondents (community members). Web apps created through `cidar` are less intensive for data collectors to facilitate than other forms of data collection, and allow for input from community members without involving them in lengthy, higher-commitment research processes.

To install `cidar`, run:

```
remotes::install_github("ugogstetter/cidar")
```
