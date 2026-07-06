stts_display<-function(x) {
  print(summary(x))
  pairwise<-TukeyHSD(x)$`Site:Seedling_density`
  pairwise<-as.data.frame(pairwise)
  pairwise$contrast<-row.names(pairwise)
  pairwise <- pairwise %>%
    tidyr::separate(contrast, into = c("Group1", "Group2"), sep = "-")
  # Extract pairwise comparisons within High marsh
  pairwise_high_marsh <- pairwise %>%
    filter(grepl("High marsh", Group1) & grepl("High marsh", Group2))
  
  # Extract pairwise comparisons within Mid marsh
  pairwise_mid_marsh <- pairwise %>%
    filter(grepl("Mid marsh", Group1) & grepl("Mid marsh", Group2))
  
  # Extract pairwise comparisons within Low marsh
  pairwise_low_marsh <- pairwise %>%
    filter(grepl("Low marsh", Group1) & grepl("Low marsh", Group2))
  print(pairwise_high_marsh[,4:5])
  print(pairwise_mid_marsh[,4:5])
  print(pairwise_low_marsh[,4:5])
}