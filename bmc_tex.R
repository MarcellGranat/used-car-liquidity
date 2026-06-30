doc <- readLines("manuscript.tex")

hypertarget_lines <- doc |> 
  map_lgl(str_detect, "hypertarget") |> 
  which()

doc[hypertarget_lines] <- ""

doc[hypertarget_lines + 1] <- doc[hypertarget_lines + 1] |> 
  str_replace("\\}\\}", "\\}")

doc <- doc |> 
  str_replace("citet", "cite")

doc <- doc |> 
  str_replace("citep", "cite")

doc <- doc |> 
  str_replace("width=0.95\\\\linewidth", "")

doc <- doc |> 
  str_replace("\\\\url", "")



cat(doc, file = "manuscript2.tex", sep = "\n")

tools::texi2pdf("manuscript2.tex")
