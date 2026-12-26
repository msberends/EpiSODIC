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
# in Staphylococcus aureus nothing. Acinetobacter baumannii is the one
# exception: laboratories often report it as the A. baumannii complex, so
# its group takes the whole complex.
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
# - Evans BA, Amyes SGB 2014, abstract: OXA-23, OXA-40 and OXA-58 made
#   A. baumannii resistant to carbapenems, and OXA-48 Enterobacterales;
#   every A. baumannii has an OXA-51-like enzyme of its own.
# - Aly M et al. 2014, abstract: OXA-40 is OXA-24; OXA-66, -69, -79, -82,
#   -92, -131, -132 and -197 are OXA-51-like. Evans BA et al. 2008,
#   abstract: OXA-71 as well. Alsultan AA et al. 2009, abstract: OXA-90 and
#   OXA-130 as well.
# - Turton JF et al. 2006, abstract: OXA-51-like in each of 141 isolates of
#   A. baumannii and in none of 22 other Acinetobacter species.
# - Livermore DM et al. 2019, abstract: OXA-1 is a penicillinase, found in
#   149 of 293 ESBL-producing Escherichia coli. Boyd DA, Mulvey MR 2006,
#   title: OXA-30 is OXA-1.
# - Antunes NT et al. 2014, abstract: OXA-2 and OXA-10, long taken for
#   narrow-spectrum enzymes, hydrolyse carbapenems about as well as some
#   recognised carbapenemases.
#
# Any OXA number is read as a carbapenemase, because a laboratory that
# reports one beside a species reports it as that. Two are known not to say
# so and add a case to no group: OXA-1, a penicillinase common in
# ESBL-producing E. coli, and OXA-51-like, which every A. baumannii
# carries. Numbers
# of the OXA-51-like family that are not among the ones above are read as
# any other OXA.
#
# Left out on purpose: TEM and SHV. TEM-1 and SHV-1 are no ESBL, so the
# name alone does not say. A marker not listed here is reported to the
# user, not guessed at.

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

evans_2014 <- "Evans BA, Amyes SGB. Clin Microbiol Rev 2014;27(2):241-263, doi:10.1128/CMR.00117-13 (abstract)"
antunes_2014 <- "Antunes NT et al. Antimicrob Agents Chemother 2014;58(4):2119-2125, doi:10.1128/AAC.02522-13 (abstract)"
livermore_2019 <- "Livermore DM et al. J Antimicrob Chemother 2019;74(2):326-333, doi:10.1093/jac/dky453 (abstract)"
turton_2006 <- "Turton JF et al. J Clin Microbiol 2006;44(8):2974-2976, doi:10.1128/JCM.01021-06 (abstract)"

# `numbered`: a number behind the marker is a variant of it (NDM-1, KPC-2)
# and is read as the marker itself. `whole_group`: the marker is the
# group itself (ESBL), rather than one of the findings that define it; of
# two for one group, the first is the one a case is filed under. A marker
# with an empty `group` is known, and adds a case to none.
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
  rule("OXA23", "OXA-23", c("G_CPE", "G_CPPA", "G_CPAB"), evans_2014),
  rule("OXA24", "OXA-24", c("G_CPE", "G_CPPA", "G_CPAB"), evans_2014),
  rule("OXA58", "OXA-58", c("G_CPE", "G_CPPA", "G_CPAB"), evans_2014),
  rule(
    "OXA", "OXA", c("G_CPE", "G_CPPA", "G_CPAB"),
    paste(evans_2014, antunes_2014, sep = "; "),
    numbered = TRUE
  ),
  rule("CPE", "CPE", "G_CPE", eucast, whole_group = TRUE),
  rule("CPPA", "CPPA", "G_CPPA", eucast, whole_group = TRUE),
  rule("CPAB", "CPAB", "G_CPAB", eucast, whole_group = TRUE),
  rule("CARBAPENEMASE", "carbapenemase", c("G_CPE", "G_CPPA", "G_CPAB"), eucast, whole_group = TRUE),
  rule("MECA", "mecA", "G_MRSA", eucast),
  rule("MECC", "mecC", "G_MRSA", eucast),
  rule("MRSA", "MRSA", "G_MRSA", eucast, whole_group = TRUE),
  rule("VANA", "vanA", "G_VRE", eucast),
  rule("VANB", "vanB", "G_VRE", eucast),
  rule("VRE", "VRE", "G_VRE", eucast, whole_group = TRUE),
  rule("STX", "stx", "G_STEC", kaper_2004),
  rule("STEC", "STEC", "G_STEC", kaper_2004, whole_group = TRUE),
  rule("CTXM", "CTX-M", "G_ESBL", eucast, numbered = TRUE),
  rule("ESBL", "ESBL", "G_ESBL", eucast, whole_group = TRUE),
  rule("OXA1", "OXA-1", "", livermore_2019),
  rule("OXA51", "OXA-51", "", paste(turton_2006, evans_2014, sep = "; "))
)

# Spellings beside the marker itself. Letter case, spaces, hyphens and
# underscores never matter, nor does "bla" in front or "positive" or
# "like" behind (R/pathogen_marker.R), so only what differs beyond that is
# listed. The
# names and aliases of a group in the catalogue are read as that group's
# marker and are not repeated here.
alias <- function(marker, alias) data.frame(marker = marker, alias = alias, stringsAsFactors = FALSE)
aliases <- rbind(
  alias("NDM", "New Delhi metallo-beta-lactamase"),
  alias("KPC", "Klebsiella pneumoniae carbapenemase"),
  alias("VIM", "Verona integron-encoded metallo-beta-lactamase"),
  alias("IMP", "Imipenemase"),
  alias("OXA48", c("OXA-162", "OXA-181", "OXA-204", "OXA-232", "OXA-244")),
  alias("OXA24", c("OXA-40", "OXA-24/40", "OXA-40/24")),
  alias("OXA1", "OXA-30"),
  alias("OXA51", paste0("OXA-", c(66, 69, 71, 79, 82, 90, 92, 130, 131, 132, 197))),
  alias("CARBAPENEMASE", c("carbapenemasa", "carbap\u00e9n\u00e9mase")),
  alias("CTXM", "CTX-M group"),
  alias("STX", c(
    "stx1", paste0("stx1", c("a", "c", "d")), "stx2", paste0("stx2", letters[1:7]),
    "Shiga toxin", "Shigatoxin", "Shigatoxine"
  ))
)

catalogue <- utils::read.csv(file.path("inst", "pathogens", "episodic_pathogens.csv"))
# The taxon a species has to lie within, by AMR's code.
markers$taxon <- catalogue$parent[match(markers$group, catalogue$id)]
markers$taxon[markers$group == "G_CPAB"] <- "B_ACNTB_BMNN-C"
markers$taxon[markers$group == ""] <- ""
markers <- markers[, c("marker", "label", "group", "taxon", "numbered", "whole_group", "source")]
stopifnot(
  all(markers$group %in% c("", catalogue$id[catalogue$kind == "group" & nzchar(catalogue$parent)])),
  all(markers$taxon %in% c("", as.character(AMR::microorganisms$mo))),
  !anyDuplicated(markers[, c("marker", "group")]),
  all(aliases$marker %in% markers$marker),
  !anyDuplicated(tolower(aliases$alias))
)

write <- function(x, file) {
  utils::write.csv(x, file.path("inst", "pathogens", file), row.names = FALSE, fileEncoding = "UTF-8")
}
write(markers, "episodic_markers.csv")
write(aliases, "episodic_marker_aliases.csv")
