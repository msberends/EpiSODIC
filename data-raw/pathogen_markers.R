# ===================================================================== #
#  This open-source project is publicly available at:                   #
#  https://github.com/msberends/EpiSODIC                                #
#                                                                       #
#  Licensed as GPL-v2.0.                                                #
#                                                                       #
#  Developed at the University Medical Center Groningen, and non-profit #
#  organisation Certe Medical Diagnostics & Advice, in the Netherlands. #
#                                                                       #
#  This R package is free software; you can freely use and distribute   #
#  it for both personal and commercial purposes under the terms of the  #
#  GNU General Public License version 2.0 (GNU GPL-2), as published by  #
#  the Free Software Foundation.                                        #
#                                                                       #
#  We created this package for both routine data analysis and academic  #
#  research and it was publicly released in the hope that it will be    #
#  useful, but it comes WITHOUT ANY WARRANTY OR LIABILITY.              #
# ===================================================================== #

# Provenance script for inst/pathogens/episodic_markers.csv and
# inst/pathogens/episodic_marker_aliases.csv - not run at install or check
# time (data-raw/ is .Rbuildignore'd), kept so the shipped marker table can
# be regenerated or audited. Run it from the package root.
#
# A marker is a resistance or virulence finding that comes with a species:
# a gene (vanA), a family of enzymes (NDM), or the group itself (ESBL).
# Each row says which group of the pathogen catalogue
# (data-raw/pathogen_catalogue.R) a marker puts a case in. A marker has a
# meaning only for a species that lies within the taxon that group belongs
# to (its `parent` in the catalogue): NDM in Klebsiella pneumoniae is CPE,
# in Pseudomonas aeruginosa the catalogue's own group for that species, and
# in Staphylococcus aureus nothing.
#
# Sources, each opened on 26 December 2026:
# - EUCAST guidelines for detection of resistance mechanisms and specific
#   resistances of clinical and/or epidemiological importance, version 2.01
#   (July 2017). Chapter 2: KPC, NDM, VIM, IMP and OXA-48-like in
#   Enterobacterales (there "Enterobacteriaceae"); 3: ESBL; 6:
#   carbapenemases in P. aeruginosa and Acinetobacter; 7: mecA and mecC in
#   S. aureus; 9: vanA and vanB in Enterococcus.
# - Pitout JDD et al. 2019, abstract: OXA-48, OXA-181, OXA-232, OXA-204,
#   OXA-162 and OXA-244 are the most common enzymes of the OXA-48-like
#   group.
# - Kaper JB et al. 2004, the catalogue's own source for STEC. Its record
#   and abstract were opened; the abstract does not itself name the toxin
#   genes, and the full text was not read.
#
# Left out on purpose. The OXA carbapenemases of Acinetobacter (OXA-23,
# OXA-24/40, OXA-58) and the genes behind an ESBL (CTX-M, SHV, TEM): a
# marker not listed here is reported to the user, not guessed at.

eucast <- paste(
  "EUCAST guidelines for detection of resistance mechanisms and specific",
  "resistances of clinical and/or epidemiological importance, v2.01 (2017)"
)
pitout_2019 <- paste0(
  "Pitout JDD et al. Clin Microbiol Rev 2019;33(1):e00102-19, ",
  "doi:10.1128/CMR.00102-19"
)
kaper_2004 <- paste0(
  "Kaper JB, Nataro JP, Mobley HL. Nat Rev Microbiol 2004;2:123-140, ",
  "doi:10.1038/nrmicro818 (the catalogue's source for STEC; full text not verified for this table)"
)

# `numbered`: a number behind the marker is a variant of it (NDM-1, KPC-2)
# and is read as the marker itself. `whole_group`: the marker is the
# group itself (ESBL), rather than one of the findings that define it.
rule <- function(marker, label, group, source, numbered = FALSE, whole_group = FALSE) {
  data.frame(
    marker = marker, label = label, group = group, numbered = numbered,
    whole_group = whole_group, source = source, stringsAsFactors = FALSE
  )
}

# The order is the order markers are named in where a case has several,
# and the order two groups holding the same cases are ranked in when the
# instance's own configuration does not rank them.
markers <- rbind(
  rule("NDM", "NDM", c("G_CPE", "G_CPPA", "G_CPAB"), eucast, numbered = TRUE),
  rule("KPC", "KPC", c("G_CPE", "G_CPPA", "G_CPAB"), eucast, numbered = TRUE),
  rule("VIM", "VIM", c("G_CPE", "G_CPPA", "G_CPAB"), eucast, numbered = TRUE),
  rule("IMP", "IMP", c("G_CPE", "G_CPPA", "G_CPAB"), eucast, numbered = TRUE),
  rule("OXA48", "OXA-48", c("G_CPE", "G_CPPA", "G_CPAB"), paste(eucast, pitout_2019, sep = "; ")),
  rule("CPE", "CPE", "G_CPE", eucast, whole_group = TRUE),
  rule("CPPA", "CPPA", "G_CPPA", eucast, whole_group = TRUE),
  rule("CPAB", "CPAB", "G_CPAB", eucast, whole_group = TRUE),
  rule("MECA", "mecA", "G_MRSA", eucast),
  rule("MECC", "mecC", "G_MRSA", eucast),
  rule("MRSA", "MRSA", "G_MRSA", eucast, whole_group = TRUE),
  rule("VANA", "vanA", "G_VRE", eucast),
  rule("VANB", "vanB", "G_VRE", eucast),
  rule("VRE", "VRE", "G_VRE", eucast, whole_group = TRUE),
  rule("STX", "stx", "G_STEC", kaper_2004),
  rule("STEC", "STEC", "G_STEC", kaper_2004, whole_group = TRUE),
  rule("ESBL", "ESBL", "G_ESBL", eucast, whole_group = TRUE)
)

# Spellings beside the marker itself. Letter case, spaces, hyphens and
# underscores never matter, nor does "bla" in front or "positive" behind
# (R/pathogen_marker.R), so only what differs beyond that is listed. The
# names and aliases of a group in the catalogue are read as that group's
# marker and are not repeated here.
alias <- function(marker, alias) data.frame(marker = marker, alias = alias, stringsAsFactors = FALSE)
aliases <- rbind(
  alias("NDM", "New Delhi metallo-beta-lactamase"),
  alias("KPC", "Klebsiella pneumoniae carbapenemase"),
  alias("VIM", "Verona integron-encoded metallo-beta-lactamase"),
  alias("IMP", "Imipenemase"),
  alias("OXA48", c(
    "OXA-48-like", "OXA-48-type", "OXA-162", "OXA-181", "OXA-204", "OXA-232", "OXA-244"
  )),
  alias("STX", c(
    "stx1", paste0("stx1", c("a", "c", "d")), "stx2", paste0("stx2", letters[1:7]),
    "Shiga toxin", "Shigatoxin", "Shigatoxine"
  ))
)

catalogue <- utils::read.csv(file.path("inst", "pathogens", "episodic_pathogens.csv"))
stopifnot(
  all(markers$group %in% catalogue$id[catalogue$kind == "group" & nzchar(catalogue$parent)]),
  !anyDuplicated(markers[, c("marker", "group")]),
  all(aliases$marker %in% markers$marker),
  !anyDuplicated(tolower(aliases$alias))
)

write <- function(x, file) {
  utils::write.csv(x, file.path("inst", "pathogens", file), row.names = FALSE, fileEncoding = "UTF-8")
}
write(markers, "episodic_markers.csv")
write(aliases, "episodic_marker_aliases.csv")
