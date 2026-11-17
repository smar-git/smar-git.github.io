#install.packages("bib2df")
library(bib2df)
library(tidyverse)

format_authors <- function(author_str) {
  
  authors <- author_str
  authors <- ifelse(
    authors %in% c("Sara Martino", "Martino, Sara"),
    paste0("**", authors, "**"),
    authors
  )
  
  paste(authors, collapse = ", ")
}


format_pub <- function(subset_row) {
  
  pieces <- c()
  
  # authors
  if (subset_row$AUTHOR != "") {
    pieces <- c(pieces, format_authors(subset_row$AUTHOR[[1]]))
  }
  
  # title
  if (subset_row$TITLE != "") {
    pieces <- c(pieces, paste0("*", subset_row$TITLE, "*."))
  }
  
  # venue
  if (subset_row$JOURNAL != "") {
    pieces <- c(pieces, paste0(subset_row$JOURNAL, "."))
  }
  
  # optional category line (clean empty-line handling!)
  category_line <- if (subset_row$CATEGORY != "") {
    str_to_sentence(subset_row$CATEGORY)
  } else {
    NULL
  }
  
  # DOI / URL
  if (subset_row$DOI != "") {
    pieces <- c(pieces, paste0("[DOI](", subset_row$DOI, ")."))
  } else if (subset_row$URL != "") {
    pieces <- c(pieces, paste0("[Link](", subset_row$URL, ")."))
  }
  
  # final publication line
  pub_line <- paste0("- ", paste(pieces, collapse = " "))
  
  # return as vector (IMPORTANT)
  if (!is.null(category_line)) {
    return(paste(pub_line, " [", category_line, "].", sep = ""))
  } else {
    return(pub_line)
  }
}

df <- bib2df("publication.bib")
df <- df %>%
  mutate(across(where(is.character), ~ ifelse(is.na(.), "", .)))

n = dim(df)[1]


# sort by year descending
df <- df[order(-df$YEAR), ] 

years <- sort(unique(df$YEAR), decreasing = TRUE)

out <- c(
  "---",
  "title: \"Publications\"",
  "---",
  "",
  "Sorted by year",
  ""
)

for (y in years) {
  
  out <- c(out, paste0("## ", y), "")
  
  subset <- df[df$YEAR == y, ]
  
  for (i in seq_len(nrow(subset))) {
    
    out <- c(out, format_pub(subset[i, ]), "")
  }
  
  out <- c(out, "")
}

writeLines(out, "publications.qmd")
