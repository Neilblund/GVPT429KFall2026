library(tidyverse)
library(tidycensus)
library(igraph)
library(visNetwork)
# downloading wave 2 data (covers 2021 through 2024)

ccc <- dataverse::get_dataframe_by_name(filename = 'ccc_compiled_20212024.tab',
                                          dataset = 'doi:10.7910/DVN/9MMYDI',
                                          server = 'dataverse.harvard.edu',
                                          original =TRUE,
                                          .f = read_csv
                                          
)


# This is a lot of data, and it will be very slow and probably unreadable if you
# try to graph everything. Before building the network, you should try to filter
# the data to only retain events that are relevant for your analysis. Consider
# filtering based on a date, claim, organization, or issue_tag. Or consider
# filtering the "orglist" data frame created below to eliminate groups that
# appeared at only a handful of events.

# Here, I'm filtering to include ONLY right wing events focused on LGBTQI people:
ccc_filtered<-ccc|>
  filter(valence==2)|>
  filter(str_detect(issue_tags_summary, "lgbtqi"))

# getting a full list of organizations along with the number of times they
# appear in the data and a unique ID for each event.
orglist<-ccc_filtered|>
  mutate(orgs = str_split(organizations, "; "),
         rowid = row_number()
         
  )|>
  unnest_longer(orgs)|>
  mutate(orgs = str_squish(orgs)|>tolower())|>
  select(orgs, rowid)|>
  drop_na()|>
  group_by(orgs)|>
  mutate(count = n())|>
  ungroup()|>
  filter(nchar(orgs)>0)|>
  # only including orgs that showed up at at least one event
  filter(count > 1)

# converting to an edgelist for network analysis. An edge here means both
# organizations appeared at the same event. Higher weights indicate more shared
# events.
edgelist <- orglist |>
  inner_join(orglist, by = "rowid", relationship = "many-to-many") |>
  filter(orgs.x < orgs.y) |>      # Removes self-loops (A-A) and duplicates (B-A)
  count(from = orgs.x, to = orgs.y, name = "weight")



g <- graph_from_data_frame(edgelist, 
                           directed=FALSE)


# network plot -----------------------------------------------------------------
set.seed(555)
comm <- cluster_louvain(g)
length(comm)
palette <- palette.colors(length(comm), palette = "Okabe-Ito")


# Assign community membership to the 'group' vertex attribute
V(g)$group <- clusters
V(g)$label <- as.character(V(g))
# adding a "value" attribute to ensure visIgraph shows a weighted edge:
E(g)$value <- E(g)$weight
# make a palette and color code nodes

V(g)$color <- palette[membership(comm)]
# Option A: Quick direct plot using visIgraph()
visIgraph(g, layout = "layout_with_fr") |>
  visOptions(highlightNearest = TRUE,nodesIdSelection = TRUE)|>
  visEdges(color = list(opacity = 0.3))




# here's an example of just showing nodes within at least 2 degrees from the Proud Boys
ego_graph<-make_ego_graph(g, order = 2, nodes ='proud boys')[[1]]
visIgraph(ego_graph, layout = "layout_with_fr") |>
  visOptions(highlightNearest = TRUE,nodesIdSelection = TRUE)|>
  visEdges(color = list(opacity = 0.3))



