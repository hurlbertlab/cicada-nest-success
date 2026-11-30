# Function to create and initialize a trend table, based off a list of the names of columns
make_trend_table <- function(cols_list, rows_list = c("NA")) {
  #make trend table
  trend_table <- as.data.frame(matrix(ncol = length(cols_list), nrow = 0))
  #name the columns
  colnames(trend_table) <- cols_list
  #initiate trend table with first row, fill with NAs
  trend_table[1,] <- NA
  
  #if first column (rows_list) is not NA, fill it in
  if(rows_list[1] == "NA") {
    #do nothing
  } else {
    #add in the list that makes up the data in the first column
    for(s in 1:length(rows_list)) {
      
      trend_table[s,1] <- rows_list[s]
      
    }
  }
  
  return(trend_table)
}


#hm. I want summary plots like I have for the nestwatch data.
make_n_labels = function(df = summary_data, 
                         filter_species = "Eastern Bluebird", 
                         labs = "before/after" #options = before/after or cicada/non
) {
  
  df <- df |>
    filter(Species.Name == filter_species)
  if(labs == "before/after") {
    lab = paste0("n = ",
                 df$n[df$cicada_year == -1], 
                 ", ",
                 df$n[df$cicada_year == -0], 
                 ", ",
                 df$n[df$cicada_year == 1]
    )
  } else if(labs == "cicada/non")
    lab = paste0("n = ",
                 df$n[df$cicada_year_binary == 0], 
                 ", ",
                 df$n[df$cicada_year_binary == 1] #when cicadas have emerged
    )
}


#function to add segments
add_segments <- function(df,
                         y,
                         x_displacement = 0.2,
                         y0, #string
                         y1, #string
                         signif, #string
                         signif_on = FALSE,
                         color,
                         lwd = 3,
                         bar_width = 0.15,
                         stars = NA,
                         stars_displacement = NA) {
  
  if(signif_on == FALSE) {
    #don't plot changes in pch and line type based on significance, so just change everything to signif
    for(i in 1:length(signif)) {
      signif[i] = TRUE
    }
  }
  
  points(x = df$sp_id + x_displacement,
         y = y, 
         pch = ifelse(signif == TRUE, 16, 1),
         col = color,
         cex = 2)
  
  segments(y0 = y0, 
           y1 = y1,
           x0 = df$sp_id + x_displacement,
           x1 = df$sp_id + x_displacement,
           lwd = lwd,
           lty = ifelse(signif == TRUE, "solid", "dotted"),
           col = color)
  #add bars at bottom + top to make it more clear these are credible intervals.
  segments(y0 = y0,
           y1 = y0,
           x0 = df$sp_id + x_displacement - bar_width,
           x1 = df$sp_id + x_displacement + bar_width,
           col = color,
           lwd = lwd)
  segments(y0 = y1,
           y1 = y1,
           x0 = df$sp_id + x_displacement - bar_width,
           x1 = df$sp_id + x_displacement + bar_width,
           col = color,
           lwd = lwd)
  #add stars
  if(length(stars) > 1) {
    text(x = df$sp_id + x_displacement,
           y = y1 + stars_displacement,
           col = color,
           cex = 2.2,
           labels = stars)
  }
  
  
}



# Horizontal version of add_segments(): species (sp_id) on y, effect size on x
add_segments_h <- function(df,
                           x,                       # effect estimate
                           y_displacement = 0.2,    # offset along the species axis
                           x0,                      # CI lower bound
                           x1,                      # CI upper bound
                           signif,
                           signif_on = FALSE,
                           color,
                           lwd = 3,
                           bar_width = 0.15,        # half-height of CI end caps (species units)
                           pt_cex = 2,
                           stars = NA,
                           stars_displacement = NA
                           ) {  
  
  if (signif_on == FALSE) {
    signif <- rep(TRUE, length(signif))   # ignore significance for pch / line type
  }
  
  yy <- df$sp_id + y_displacement
  
  points(x = x, y = yy,
         pch = ifelse(signif == TRUE, 16, 1),
         col = color,
         cex = pt_cex)
  
  segments(x0 = x0, x1 = x1, y0 = yy, y1 = yy,
           lwd = lwd,
           lty = ifelse(signif == TRUE, "solid", "dotted"),
           col = color)
  
  # end caps
  segments(x0 = x0, x1 = x0, y0 = yy - bar_width, y1 = yy + bar_width,
           col = color, lwd = lwd)
  segments(x0 = x1, x1 = x1, y0 = yy - bar_width, y1 = yy + bar_width,
           col = color, lwd = lwd)
  
  # stars to the right of the upper CI end
  if (length(stars) > 1) {
    text(x = x1 + stars_displacement,
         y = yy,
         col = color,
         cex = 2.2,
         labels = stars)
  }
}
