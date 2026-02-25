# setwd("~/R_analysis/2025.11.05_Native_species_problems/2026.02.03_Change_XML_WEC")


# This code will check native species XML file follow this structure:
#   <Species name="Alder" code="AR">  
#   <Regions>  
#   <Region code="1"/>  
#   …  
#   </Regions>  
#   </Species>

# The structure is determines by the reference file so make sure that one is okay.   

if (!requireNamespace("xml2", quietly = TRUE)) install.packages("xml2")  
library(xml2)

library(xml2)

# ── Helpers ───────────────────────────────────────────────────────────────────

is_well_formed <- function(path) {
  # Read as text to handle UTF-8 BOM which trips up read_xml()
  txt <- paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  tryCatch({ read_xml(txt); TRUE }, error = function(e) FALSE)
}

# Fixes missing opening OR closing tags by scanning with a tag stack:
#   Missing opener: </Foo> appears but <Foo> was never opened
#                   -> insert <Foo> right after the current parent's opener
#   Missing closer: </Bar> appears but <Foo> is still on top of the stack
#                   -> insert </Foo> immediately before </Bar>
fix_structure <- function(lines) {
  lines <- gsub("\r$", "", lines)
  open_re  <- "^(\\s*)<([A-Za-z][A-Za-z0-9_.-]*)(?:\\s[^>]*)?>\\s*$"
  close_re <- "^(\\s*)</([A-Za-z][A-Za-z0-9_.-]*)>\\s*$"
  stack <- list(); result <- character(0); fixes <- 0L
  
  for (i in seq_along(lines)) {
    line <- lines[i]
    if (grepl("^\\s*(<[?!]|<!--|$)", line)) { result <- c(result, line); next }
    if (grepl("^\\s*<[^>]+/>\\s*$",  line)) { result <- c(result, line); next }
    
    if (grepl(open_re, line)) {
      result <- c(result, line)
      stack  <- c(stack, list(list(tag = sub(open_re, "\\2", line), after = length(result))))
      next
    }
    if (grepl(close_re, line)) {
      tag    <- sub(close_re, "\\2", line)
      indent <- sub(close_re, "\\1", line)
      
      if (length(stack) > 0 && stack[[length(stack)]]$tag == tag) {
        # Normal match — pop and keep
        stack <- stack[-length(stack)]; result <- c(result, line)
        
      } else if (tag %in% sapply(stack, `[[`, "tag")) {
        # Tag is deeper in the stack — items above it are missing their closers
        while (length(stack) > 0 && stack[[length(stack)]]$tag != tag) {
          result <- c(result, paste0(indent, "</", stack[[length(stack)]]$tag, ">"))
          cat(sprintf("  [FIX] Line %d: inserted </%s> (missing closer)\n", i, stack[[length(stack)]]$tag))
          stack <- stack[-length(stack)]; fixes <- fixes + 1L
        }
        stack <- stack[-length(stack)]; result <- c(result, line)
        
      } else {
        # Tag not in stack at all — missing opener
        ins <- if (length(stack) > 0) stack[[length(stack)]]$after else 0L
        result <- c(result[seq_len(ins)], paste0(indent, "<", tag, ">"),
                    if (ins < length(result)) result[seq(ins + 1L, length(result))] else character(0),
                    line)
        for (j in seq_along(stack)) if (stack[[j]]$after >= ins) stack[[j]]$after <- stack[[j]]$after + 1L
        cat(sprintf("  [FIX] Line %d: inserted <%s> (missing opener)\n", i, tag))
        fixes <- fixes + 1L
      }
      next
    }
    result <- c(result, line)
  }
  # Anything left unclosed at end of file
  while (length(stack) > 0) {
    result <- c(result, paste0("</", stack[[length(stack)]]$tag, ">"))
    cat(sprintf("  [FIX] End of file: inserted </%s> (unclosed tag)\n", stack[[length(stack)]]$tag))
    stack <- stack[-length(stack)]; fixes <- fixes + 1L
  }
  if (fixes == 0L) cat("  No fixes needed.\n")
  result
}


# Regex-based species extractor — works on malformed XML too
extract_species <- function(path) {
  raw <- gsub("\r", "", paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n"))
  get_nodes <- function(section, node) {
    blk <- regmatches(raw, regexpr(paste0("<", section, ">([\\s\\S]*?)</", section, ">"), raw, perl = TRUE))
    if (!length(blk)) return(data.frame(name = character(), code = character()))
    hits <- regmatches(blk, gregexpr(paste0("<", node, "[^>]+>"), blk, perl = TRUE))[[1]]
    data.frame(
      name = sub('.*\\bname\\s*=\\s*"([^"]+)".*', "\\1", hits, perl = TRUE),
      code = sub('.*\\bcode\\s*=\\s*"([^"]+)".*', "\\1", hits, perl = TRUE)
    )
  }
  list(trees = get_nodes("Trees", "Species"), shrubs = get_nodes("NativeShrubs", "Shrub"))
}

# ── Main functions ────────────────────────────────────────────────────────────

repair_xml <- function(ref_path, wrong_path, output_path = NULL) {
  if (is.null(output_path)) output_path <- sub("\\.xml$", "_fixed.xml", wrong_path, ignore.case = TRUE)
  cat("=== XML Repair ===\n\n")
  if (!is_well_formed(ref_path))   stop("Reference file is not well-formed.")
  if  (is_well_formed(wrong_path)) { cat("File already well-formed — nothing to do.\n"); return(invisible(NULL)) }
  
  cat("Applying fixes...\n")
  fixed <- fix_structure(readLines(wrong_path, encoding = "UTF-8", warn = FALSE))
  tryCatch(read_xml(paste(fixed, collapse = "\n")),
           error = function(e) stop("Still not parseable: ", e$message))
  writeLines(fixed, output_path, useBytes = FALSE)
  cat(if (is_well_formed(output_path)) sprintf("\nSUCCESS — written to: %s\n", output_path)
      else "\nWARNING — output still has issues.\n")
}

compare_species <- function(ref_path, other_path) {
  ref <- extract_species(ref_path); oth <- extract_species(other_path)
  rl  <- basename(ref_path);        ol  <- basename(other_path)
  w   <- max(nchar(rl), nchar(ol), 10)
  fmt <- paste0("%-20s  %", w, "s  %", w, "s\n")
  sep <- strrep("=", 24 + w * 2)
  
  cat("\n", sep, "\n", sep = "")
  cat(sprintf(fmt, "", rl, ol))
  cat(sep, "\n", sep = "")
  cat(sprintf(fmt, "Trees",  nrow(ref$trees),  nrow(oth$trees)))
  cat(sprintf(fmt, "Shrubs", nrow(ref$shrubs), nrow(oth$shrubs)))
  cat(strrep("-", 24 + w * 2), "\n", sep = "")
  cat(sprintf(fmt, "TOTAL", nrow(ref$trees) + nrow(ref$shrubs), nrow(oth$trees) + nrow(oth$shrubs)))
  cat(sep, "\n", sep = "")
  
  diff_section <- function(rdf, odf, label) {
    only_r <- setdiff(rdf$name, odf$name); only_o <- setdiff(odf$name, rdf$name)
    cat(sprintf("\n── %s\n", label))
    if (!length(only_r) && !length(only_o)) { cat("  ✔  Identical\n"); return(invisible()) }
    if (length(only_r)) { cat(sprintf("  Missing from %s (%d):\n", ol, length(only_r)))
      for (n in sort(only_r)) cat(sprintf("    - %-30s [%s]\n", n, rdf$code[rdf$name == n][1])) }
    if (length(only_o)) { cat(sprintf("  Extra in %s (%d):\n", ol, length(only_o)))
      for (n in sort(only_o)) cat(sprintf("    + %-30s [%s]\n", n, odf$code[odf$name == n][1])) }
  }
  diff_section(ref$trees,  oth$trees,  "TREES")
  diff_section(ref$shrubs, oth$shrubs, "SHRUBS")
  cat("\n")
}

# ── Run ───────────────────────────────────────────────────────────────────────

repair_xml(
  ref_path    = "NativeSpecies_Occupancy.xml",
  wrong_path  = "wrong_mod_NativeSpecies_Occupancy.xml",
  output_path = "fixed_NativeSpecies_Occupancy.xml"
)
# If file is okay it will say File already well-formed — nothing to do.

compare_species(
  ref_path   = "NativeSpecies_Occupancy.xml",
  other_path = "wrong_mod_NativeSpecies_Occupancy.xml"
)


