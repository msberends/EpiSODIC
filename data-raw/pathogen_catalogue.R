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

# Provenance script for inst/pathogens/episodic_pathogens.csv and
# inst/pathogens/episodic_pathogen_aliases.csv - not run at install or
# check time (data-raw/ is .Rbuildignore'd), kept so the shipped
# catalogue can be regenerated or audited.
#
# The catalogue holds what `AMR::microorganisms` does not: viruses, and
# groups defined by a resistance mechanism or a pathotype (MRSA, CPE,
# STEC). Bacteria, fungi and parasites come from AMR itself.
#
# Selection. The viruses are those behind the viral diseases of the EU
# list of communicable diseases under epidemiological surveillance
# (Commission Implementing Decision (EU) 2018/945), and those of a
# routine diagnostic virology panel (data-raw/virus_tests_dutch_lab.txt).
# Each entry is a clinical entity: the unit a laboratory reports and an
# epidemiologist counts, which is a species, a genus, a virus within a
# species (SARS-CoV-2, poliovirus), a genogroup, or a group of species
# (herpes simplex virus 1 and 2).
#
# Names and taxonomy. Every taxon is looked up in the ICTV Virus Metadata
# Resource of Master Species List 41 (VMR_MSL41.v1.20260729), which gives
# the species, its ICTV identifier, the exemplar's virus name and its
# abbreviation. An entity's display name is the ICTV virus name with its
# first letter capitalised (ICTV writes virus names in lower case); a
# genus-level entity is named by its genus, and a group by the name in
# clinical use. Virus names are not italicised; genus names are taxa and
# are.
#
# Identifiers. NCBI Taxonomy, queried through E-utilities by the ICTV
# species name, or by the virus name where the entity is a virus below
# species rank. The query used is kept beside the result. Poliovirus has
# no identifier of its own: NCBI files its three serotypes separately,
# under Enterovirus C.
#
# Aliases. Matching is literal (case, spacing, hyphens and underscores
# normalised away), so an alias is only ever a name a laboratory writes
# for exactly this entity: the clinical name, its usual abbreviations,
# and the name in Dutch, German, French and Spanish. A generic
# abbreviation (NV, SV, RV, HRV, PV, MCV, MPV, CPV) is left out on
# purpose: it names more than one virus.
#
# Group definitions:
# - Resistance mechanisms: EUCAST guidelines for detection of resistance
#   mechanisms and specific resistances of clinical and/or epidemiological
#   importance, version 2.0 (2017).
# - E. coli pathotypes: Kaper JB, Nataro JP, Mobley HL. Pathogenic
#   Escherichia coli. Nat Rev Microbiol 2004;2:123-140,
#   doi:10.1038/nrmicro818.
# - High-risk HPV: IARC Monographs on the Evaluation of Carcinogenic Risks
#   to Humans, Volume 100B (2012), Group 1 types.

vmr_url <- "https://ictv.global/sites/default/files/VMR/VMR_MSL41.v1.20260729.xlsx"
vmr_release <- "ICTV VMR MSL41 (VMR_MSL41.v1.20260729)"

entity <- function(id,
                   name,
                   rank,
                   kind = "virus",
                   ictv_species = NA_character_,
                   ictv_genus = NA_character_,
                   ictv_virus = NA_character_,
                   parent = NA_character_,
                   ncbi_term = NA_character_,
                   definition = NA_character_,
                   source = NA_character_,
                   en = character(0),
                   nl = character(0),
                   de = character(0),
                   fr = character(0),
                   es = character(0)) {
  list(
    row = data.frame(
      id = id,
      name = name,
      kind = kind,
      rank = rank,
      parent = parent,
      ictv_species = ictv_species,
      ictv_genus = ictv_genus,
      ictv_virus = ictv_virus,
      ncbi_term = ncbi_term,
      definition = definition,
      source = source
    ),
    aliases = rbind(
      data.frame(id = character(0), alias = character(0), language = character(0)),
      if (length(en)) data.frame(id = id, alias = en, language = "en"),
      if (length(nl)) data.frame(id = id, alias = nl, language = "nl"),
      if (length(de)) data.frame(id = id, alias = de, language = "de"),
      if (length(fr)) data.frame(id = id, alias = fr, language = "fr"),
      if (length(es)) data.frame(id = id, alias = es, language = "es")
    )
  )
}

eucast_mechanisms <- paste(
  "EUCAST guidelines for detection of resistance mechanisms and specific",
  "resistances of clinical and/or epidemiological importance, v2.0 (2017)"
)
kaper_2004 <- "Kaper JB, Nataro JP, Mobley HL. Nat Rev Microbiol 2004;2:123-140, doi:10.1038/nrmicro818"

entities <- list(
  # ---- Respiratory -------------------------------------------------------
  entity("V_FLUAV", "Influenza A virus", "species",
    ictv_species = "Alphainfluenzavirus influenzae",
    en = c("Influenza A", "Flu A", "FLUAV", "Influenza virus A"),
    nl = c("Influenza A-virus", "Influenzavirus A"),
    de = c("Influenza-A-Virus", "Influenzavirus A"),
    fr = c("virus de la grippe A", "grippe A", "virus influenza A"),
    es = c("virus de la gripe A", "gripe A", "virus de la influenza A")
  ),
  entity("V_FLUBV", "Influenza B virus", "species",
    ictv_species = "Betainfluenzavirus influenzae",
    en = c("Influenza B", "Flu B", "FLUBV", "Influenza virus B"),
    nl = c("Influenza B-virus", "Influenzavirus B"),
    de = c("Influenza-B-Virus", "Influenzavirus B"),
    fr = c("virus de la grippe B", "grippe B", "virus influenza B"),
    es = c("virus de la gripe B", "gripe B", "virus de la influenza B")
  ),
  entity("V_FLUCV", "Influenza C virus", "species",
    ictv_species = "Gammainfluenzavirus influenzae",
    en = c("Influenza C", "FLUCV", "Influenza virus C"),
    nl = c("Influenza C-virus", "Influenzavirus C"),
    de = c("Influenza-C-Virus", "Influenzavirus C"),
    fr = c("virus de la grippe C", "grippe C"),
    es = c("virus de la gripe C", "gripe C")
  ),
  entity("V_HRSV", "Human respiratory syncytial virus", "species",
    ictv_species = "Orthopneumovirus hominis",
    en = c("RSV", "HRSV", "hRSV", "Respiratory syncytial virus"),
    nl = c("Respiratoir syncytieel virus", "Respiratoir syncytiaal virus"),
    de = c("RS-Virus", "Respiratorisches Synzytial-Virus", "Respiratorisches Synzytialvirus"),
    fr = c("virus respiratoire syncytial", "VRS"),
    es = c("virus respiratorio sincitial", "VSR")
  ),
  entity("V_HMPV", "Human metapneumovirus", "species",
    ictv_species = "Metapneumovirus hominis",
    en = c("hMPV", "HMPV", "Metapneumovirus"),
    nl = c("Humaan metapneumovirus"),
    de = c("Humanes Metapneumovirus"),
    fr = c("métapneumovirus humain"),
    es = c("metapneumovirus humano")
  ),
  entity("V_HPIV", "Human parainfluenza virus", "group",
    definition = "Human parainfluenza virus of any type (1 to 4), where the type is not reported.",
    en = c("Parainfluenza virus", "Parainfluenza", "HPIV"),
    nl = c("Parainfluenzavirus"),
    de = c("Parainfluenzavirus"),
    fr = c("virus parainfluenza", "virus parainfluenza humain"),
    es = c("virus parainfluenza", "virus parainfluenza humano")
  ),
  entity("V_HPIV1", "Human parainfluenza virus 1", "species",
    parent = "V_HPIV",
    ictv_species = "Respirovirus laryngotracheitidis",
    en = c("HPIV1", "HPIV-1", "Parainfluenza virus 1", "Parainfluenza virus type 1"),
    nl = c("Parainfluenzavirus type 1"),
    de = c("Parainfluenzavirus Typ 1"),
    fr = c("virus parainfluenza de type 1"),
    es = c("virus parainfluenza tipo 1")
  ),
  entity("V_HPIV2", "Human parainfluenza virus 2", "species",
    parent = "V_HPIV",
    ictv_species = "Orthorubulavirus laryngotracheitidis",
    en = c("HPIV2", "HPIV-2", "Parainfluenza virus 2", "Parainfluenza virus type 2"),
    nl = c("Parainfluenzavirus type 2"),
    de = c("Parainfluenzavirus Typ 2"),
    fr = c("virus parainfluenza de type 2"),
    es = c("virus parainfluenza tipo 2")
  ),
  entity("V_HPIV3", "Human parainfluenza virus 3", "species",
    parent = "V_HPIV",
    ictv_species = "Respirovirus pneumoniae",
    en = c("HPIV3", "HPIV-3", "Parainfluenza virus 3", "Parainfluenza virus type 3"),
    nl = c("Parainfluenzavirus type 3"),
    de = c("Parainfluenzavirus Typ 3"),
    fr = c("virus parainfluenza de type 3"),
    es = c("virus parainfluenza tipo 3")
  ),
  entity("V_HPIV4", "Human parainfluenza virus 4", "species",
    parent = "V_HPIV",
    ictv_species = "Orthorubulavirus hominis",
    en = c("HPIV4", "HPIV-4", "Parainfluenza virus 4", "Parainfluenza virus type 4"),
    nl = c("Parainfluenzavirus type 4"),
    de = c("Parainfluenzavirus Typ 4"),
    fr = c("virus parainfluenza de type 4"),
    es = c("virus parainfluenza tipo 4")
  ),
  entity("V_HCOV", "Seasonal human coronavirus", "group",
    definition = "Human coronavirus 229E, NL63, OC43 or HKU1, where the type is not reported.",
    en = c("Seasonal coronavirus", "Human coronavirus", "HCoV", "Seasonal human coronaviruses"),
    nl = c("Humaan coronavirus", "Seizoenscoronavirus"),
    de = c("Humanes Coronavirus", "Saisonales Coronavirus"),
    fr = c("coronavirus humain", "coronavirus saisonnier"),
    es = c("coronavirus humano", "coronavirus estacional")
  ),
  entity("V_HCOV229E", "Human coronavirus 229E", "species",
    parent = "V_HCOV",
    ictv_species = "Alphacoronavirus chicagoense",
    en = c("HCoV-229E", "Coronavirus 229E"),
    nl = c("Humaan coronavirus 229E"),
    de = c("Humanes Coronavirus 229E"),
    fr = c("coronavirus humain 229E"),
    es = c("coronavirus humano 229E")
  ),
  entity("V_HCOVNL63", "Human coronavirus NL63", "species",
    parent = "V_HCOV",
    ictv_species = "Alphacoronavirus amsterdamense",
    en = c("HCoV-NL63", "Coronavirus NL63"),
    nl = c("Humaan coronavirus NL63"),
    de = c("Humanes Coronavirus NL63"),
    fr = c("coronavirus humain NL63"),
    es = c("coronavirus humano NL63")
  ),
  entity("V_HCOVOC43", "Human coronavirus OC43", "species",
    parent = "V_HCOV",
    ictv_species = "Betacoronavirus gravedinis",
    en = c("HCoV-OC43", "Coronavirus OC43"),
    nl = c("Humaan coronavirus OC43"),
    de = c("Humanes Coronavirus OC43"),
    fr = c("coronavirus humain OC43"),
    es = c("coronavirus humano OC43")
  ),
  entity("V_HCOVHKU1", "Human coronavirus HKU1", "species",
    parent = "V_HCOV",
    ictv_species = "Betacoronavirus hongkongense",
    en = c("HCoV-HKU1", "Coronavirus HKU1"),
    nl = c("Humaan coronavirus HKU1"),
    de = c("Humanes Coronavirus HKU1"),
    fr = c("coronavirus humain HKU1"),
    es = c("coronavirus humano HKU1")
  ),
  entity("V_SARSCOV2", "Severe acute respiratory syndrome coronavirus 2", "virus",
    ictv_species = "Betacoronavirus pandemicum",
    ictv_virus = "severe acute respiratory syndrome coronavirus 2",
    ncbi_term = "Severe acute respiratory syndrome coronavirus 2",
    en = c("SARS-CoV-2", "SARS CoV 2", "COVID-19 virus"),
    nl = c("SARS-CoV-2-virus"),
    de = c("SARS-CoV-2-Virus"),
    fr = c("coronavirus du syndrome respiratoire aigu sévère 2"),
    es = c("coronavirus del síndrome respiratorio agudo grave 2")
  ),
  entity("V_SARSCOV", "Severe acute respiratory syndrome coronavirus", "virus",
    ictv_species = "Betacoronavirus pandemicum",
    ictv_virus = "severe acute respiratory syndrome coronavirus",
    ncbi_term = "Severe acute respiratory syndrome-related coronavirus",
    en = c("SARS-CoV", "SARS-CoV-1", "SARS coronavirus"),
    fr = c("coronavirus du syndrome respiratoire aigu sévère"),
    es = c("coronavirus del síndrome respiratorio agudo grave")
  ),
  entity("V_MERSCOV", "Middle East respiratory syndrome-related coronavirus", "species",
    ictv_species = "Betacoronavirus cameli",
    en = c("MERS-CoV", "MERS coronavirus", "Middle East respiratory syndrome coronavirus"),
    nl = c("MERS-coronavirus"),
    de = c("MERS-Coronavirus"),
    fr = c("coronavirus du syndrome respiratoire du Moyen-Orient"),
    es = c("coronavirus del síndrome respiratorio de Oriente Medio")
  ),
  entity("V_RHINO", "Rhinovirus", "group",
    ictv_species = "Enterovirus alpharhino|Enterovirus betarhino|Enterovirus cerhino",
    definition = "Rhinovirus A, B or C: the three rhinovirus species of the genus Enterovirus.",
    en = c("Human rhinovirus"),
    nl = c("Humaan rhinovirus"),
    de = c("Rhinoviren", "Humanes Rhinovirus"),
    fr = c("rhinovirus humain"),
    es = c("rinovirus", "rinovirus humano")
  ),
  entity("V_ENTERO", "Enterovirus", "group",
    ictv_species = "Enterovirus alphacoxsackie|Enterovirus betacoxsackie|Enterovirus coxsackiepol|Enterovirus deconjuncti",
    definition = "Human enterovirus of species A to D (coxsackieviruses, echoviruses, polioviruses, numbered enteroviruses), not rhinovirus.",
    en = c("Human enterovirus", "EV", "Non-polio enterovirus"),
    nl = c("Humaan enterovirus"),
    de = c("Enteroviren", "Humanes Enterovirus"),
    fr = c("entérovirus", "entérovirus humain"),
    es = c("enterovirus humano")
  ),
  entity("V_RHINOENTERO", "Rhinovirus/enterovirus", "group",
    definition = "A positive result of an assay that does not tell rhinovirus from enterovirus.",
    en = c("Rhinovirus/Enterovirus", "Enterovirus/rhinovirus", "Rhino/enterovirus", "RV/EV", "EV/RV", "HRV/EV"),
    nl = c("Rhinovirus/enterovirus"),
    de = c("Rhinovirus/Enterovirus"),
    fr = c("rhinovirus/entérovirus"),
    es = c("rinovirus/enterovirus")
  ),
  entity("V_EVD68", "Enterovirus D68", "virus",
    parent = "V_ENTERO",
    ictv_species = "Enterovirus deconjuncti",
    ictv_virus = "enterovirus D68",
    ncbi_term = "Enterovirus D68",
    en = c("EV-D68", "EV D68"),
    fr = c("entérovirus D68")
  ),
  entity("V_POLIO", "Poliovirus", "virus",
    parent = "V_ENTERO",
    ictv_species = "Enterovirus coxsackiepol",
    ictv_virus = "poliovirus 1",
    definition = "Poliovirus types 1, 2 and 3, wild-type or vaccine-derived.",
    en = c("Polio virus"),
    nl = c("Polio-virus"),
    de = c("Polio-Virus"),
    fr = c("virus de la poliomyélite"),
    es = c("virus de la poliomielitis")
  ),
  entity("V_HPEV", "Human parechovirus", "species",
    ictv_species = "Parechovirus ahumpari",
    en = c("Parechovirus", "HPeV", "Parechovirus A"),
    nl = c("Humaan parechovirus"),
    de = c("Humanes Parechovirus"),
    fr = c("paréchovirus", "paréchovirus humain"),
    es = c("parechovirus humano")
  ),
  entity("V_HADV", "Human adenovirus", "group",
    ictv_species = "Mastadenovirus adami|Mastadenovirus blackbeardi|Mastadenovirus caesari|Mastadenovirus dominans|Mastadenovirus exoticum|Mastadenovirus faecale|Mastadenovirus russelli",
    definition = "Human adenovirus of species A to G (human mastadenovirus A to G), any type.",
    en = c("Adenovirus", "HAdV", "AdV"),
    nl = c("Humaan adenovirus"),
    de = c("Adenoviren", "Humanes Adenovirus"),
    fr = c("adénovirus", "adénovirus humain"),
    es = c("adenovirus humano")
  ),
  entity("V_HADVF", "Human adenovirus F", "species",
    parent = "V_HADV",
    ictv_species = "Mastadenovirus faecale",
    definition = "Human adenovirus types 40 and 41, the enteric adenoviruses.",
    en = c("Adenovirus type 40/41", "Adenovirus 40/41", "Enteric adenovirus", "HAdV-F", "Adenovirus F"),
    nl = c("Adenovirus type 40/41"),
    de = c("Adenovirus Typ 40/41", "Enterisches Adenovirus"),
    fr = c("adénovirus 40/41", "adénovirus entérique"),
    es = c("adenovirus 40/41", "adenovirus entérico")
  ),
  entity("V_HBOV", "Human bocavirus", "group",
    ictv_species = "Bocaparvovirus primate1|Bocaparvovirus primate2",
    definition = "Human bocavirus 1 to 4.",
    en = c("Bocavirus", "HBoV"),
    nl = c("Humaan bocavirus"),
    de = c("Humanes Bocavirus"),
    fr = c("bocavirus humain"),
    es = c("bocavirus humano")
  ),
  # ---- Gastrointestinal --------------------------------------------------
  entity("V_NORO", "Norovirus", "genus",
    ictv_genus = "Norovirus",
    ncbi_term = "Norovirus",
    en = c("NoV", "Norwalk virus", "Norwalk-like virus"),
    nl = c("Norovirus"),
    de = c("Noroviren"),
    fr = c("norovirus"),
    es = c("norovirus")
  ),
  entity("V_NOROGI", "Norovirus genogroup I", "genogroup",
    parent = "V_NORO",
    ictv_genus = "Norovirus",
    ncbi_term = "Norovirus GI",
    en = c("Norovirus GI", "Norovirus genogroup 1", "NoV GI", "Norovirus G1"),
    nl = c("Norovirus genogroep 1", "Norovirus genogroep I"),
    de = c("Norovirus Genogruppe I", "Norovirus Genogruppe 1"),
    fr = c("norovirus génogroupe I"),
    es = c("norovirus genogrupo I")
  ),
  entity("V_NOROGII", "Norovirus genogroup II", "genogroup",
    parent = "V_NORO",
    ictv_genus = "Norovirus",
    ncbi_term = "Norovirus GII",
    en = c("Norovirus GII", "Norovirus genogroup 2", "NoV GII", "Norovirus G2"),
    nl = c("Norovirus genogroep 2", "Norovirus genogroep II"),
    de = c("Norovirus Genogruppe II", "Norovirus Genogruppe 2"),
    fr = c("norovirus génogroupe II"),
    es = c("norovirus genogrupo II")
  ),
  entity("V_SAPO", "Sapovirus", "genus",
    ictv_genus = "Sapovirus",
    ncbi_term = "Sapovirus",
    en = c("SaV", "Sapporo virus", "Sapporo-like virus"),
    de = c("Sapoviren"),
    fr = c("sapovirus"),
    es = c("sapovirus")
  ),
  entity("V_HASTV", "Human astrovirus", "species",
    ictv_species = "Mamastrovirus hominis",
    en = c("Astrovirus", "HAstV"),
    nl = c("Humaan astrovirus"),
    de = c("Astroviren", "Humanes Astrovirus"),
    fr = c("astrovirus", "astrovirus humain"),
    es = c("astrovirus humano")
  ),
  entity("V_ROTA", "Rotavirus", "genus",
    ictv_genus = "Rotavirus",
    ncbi_term = "Rotavirus",
    definition = "Rotavirus of any species, where the species is not reported.",
    de = c("Rotaviren"),
    fr = c("rotavirus"),
    es = c("rotavirus")
  ),
  entity("V_ROTAA", "Rotavirus A", "species",
    parent = "V_ROTA",
    ictv_species = "Rotavirus alphagastroenteritidis",
    en = c("RVA", "Group A rotavirus"),
    de = c("Rotavirus Gruppe A"),
    fr = c("rotavirus du groupe A"),
    es = c("rotavirus del grupo A")
  ),
  # ---- Hepatitis viruses -------------------------------------------------
  entity("V_HAV", "Hepatitis A virus", "species",
    ictv_species = "Hepatovirus ahepa",
    en = c("HAV", "Hepatitis A"),
    nl = c("Hepatitis A-virus", "Hepatitis-A-virus"),
    de = c("Hepatitis-A-Virus"),
    fr = c("virus de l'hépatite A"),
    es = c("virus de la hepatitis A")
  ),
  entity("V_HBV", "Hepatitis B virus", "species",
    ictv_species = "Orthohepadnavirus hominoidei",
    en = c("HBV", "Hepatitis B"),
    nl = c("Hepatitis B-virus", "Hepatitis-B-virus", "Hep B-virus"),
    de = c("Hepatitis-B-Virus"),
    fr = c("virus de l'hépatite B"),
    es = c("virus de la hepatitis B")
  ),
  entity("V_HCV", "Hepatitis C virus", "species",
    ictv_species = "Orthohepacivirus hominis",
    en = c("HCV", "Hepatitis C"),
    nl = c("Hepatitis C-virus", "Hepatitis-C-virus", "Hep C-virus"),
    de = c("Hepatitis-C-Virus"),
    fr = c("virus de l'hépatite C"),
    es = c("virus de la hepatitis C")
  ),
  entity("V_HDV", "Hepatitis D virus", "genus",
    ictv_genus = "Deltavirus",
    ncbi_term = "Deltavirus",
    definition = "Hepatitis delta virus of any of the eight species of the genus Deltavirus.",
    en = c("HDV", "Hepatitis delta virus", "Hepatitis D", "Hepatitis delta"),
    nl = c("Hepatitis D-virus", "Hepatitis-D-virus", "Hepatitis delta-virus"),
    de = c("Hepatitis-D-Virus", "Hepatitis-Delta-Virus"),
    fr = c("virus de l'hépatite D", "virus de l'hépatite delta"),
    es = c("virus de la hepatitis D", "virus de la hepatitis delta")
  ),
  entity("V_HEV", "Hepatitis E virus", "species",
    ictv_species = "Paslahepevirus balayani",
    en = c("HEV", "Hepatitis E"),
    nl = c("Hepatitis E-virus", "Hepatitis-E-virus"),
    de = c("Hepatitis-E-Virus"),
    fr = c("virus de l'hépatite E"),
    es = c("virus de la hepatitis E")
  ),
  # ---- Herpesviruses -----------------------------------------------------
  entity("V_HSV", "Herpes simplex virus", "group",
    ictv_species = "Simplexvirus humanalpha1|Simplexvirus humanalpha2",
    definition = "Herpes simplex virus 1 or 2, where the type is not reported.",
    en = c("HSV", "Herpes simplex", "Herpes simplex virus 1/2", "HSV-1/2"),
    nl = c("Herpes-simplexvirus", "Herpes simplex virus", "Herpes-simplexvirus type 1/2"),
    de = c("Herpes-simplex-Virus"),
    fr = c("virus herpès simplex", "virus de l'herpès simplex"),
    es = c("virus del herpes simple")
  ),
  entity("V_HSV1", "Herpes simplex virus 1", "species",
    parent = "V_HSV",
    ictv_species = "Simplexvirus humanalpha1",
    en = c("HSV-1", "HSV1", "Herpes simplex virus type 1", "Human alphaherpesvirus 1"),
    nl = c("Herpes-simplexvirus type 1"),
    de = c("Herpes-simplex-Virus Typ 1"),
    fr = c("virus herpès simplex de type 1"),
    es = c("virus del herpes simple tipo 1")
  ),
  entity("V_HSV2", "Herpes simplex virus 2", "species",
    parent = "V_HSV",
    ictv_species = "Simplexvirus humanalpha2",
    en = c("HSV-2", "HSV2", "Herpes simplex virus type 2", "Human alphaherpesvirus 2"),
    nl = c("Herpes-simplexvirus type 2"),
    de = c("Herpes-simplex-Virus Typ 2"),
    fr = c("virus herpès simplex de type 2"),
    es = c("virus del herpes simple tipo 2")
  ),
  entity("V_VZV", "Varicella-zoster virus", "species",
    ictv_species = "Varicellovirus humanalpha3",
    en = c("VZV", "Varicella zoster virus", "Human alphaherpesvirus 3"),
    nl = c("Varicella-zostervirus"),
    de = c("Varizella-Zoster-Virus"),
    fr = c("virus varicelle-zona"),
    es = c("virus de la varicela-zóster", "virus varicela-zóster")
  ),
  entity("V_HCMV", "Human cytomegalovirus", "species",
    ictv_species = "Cytomegalovirus humanbeta5",
    en = c("CMV", "HCMV", "Cytomegalovirus", "Human betaherpesvirus 5"),
    nl = c("Cytomegalovirus (CMV)"),
    de = c("Zytomegalievirus", "Humanes Zytomegalievirus", "Humanes Cytomegalievirus"),
    fr = c("cytomégalovirus", "cytomégalovirus humain"),
    es = c("citomegalovirus", "citomegalovirus humano")
  ),
  entity("V_EBV", "Epstein-Barr virus", "species",
    ictv_species = "Lymphocryptovirus humangamma4",
    en = c("EBV", "Human gammaherpesvirus 4"),
    nl = c("Epstein-Barr-virus", "Epstein-Barr-virus (EBV)"),
    de = c("Epstein-Barr-Virus"),
    fr = c("virus d'Epstein-Barr"),
    es = c("virus de Epstein-Barr")
  ),
  entity("V_HHV6", "Human herpesvirus 6", "group",
    ictv_species = "Roseolovirus humanbeta6a|Roseolovirus humanbeta6b",
    definition = "Human herpesvirus 6A or 6B.",
    en = c("HHV-6", "HHV6", "Human herpesvirus type 6"),
    nl = c("Humaan herpesvirus type 6", "Humaan herpesvirus 6"),
    de = c("Humanes Herpesvirus 6"),
    fr = c("herpèsvirus humain 6"),
    es = c("herpesvirus humano 6")
  ),
  entity("V_HHV7", "Human herpesvirus 7", "species",
    ictv_species = "Roseolovirus humanbeta7",
    en = c("HHV-7", "HHV7", "Human herpesvirus type 7", "Human betaherpesvirus 7"),
    nl = c("Humaan herpesvirus type 7", "Humaan herpesvirus 7"),
    de = c("Humanes Herpesvirus 7"),
    fr = c("herpèsvirus humain 7"),
    es = c("herpesvirus humano 7")
  ),
  entity("V_HHV8", "Kaposi's sarcoma-associated herpesvirus", "species",
    ictv_species = "Rhadinovirus humangamma8",
    en = c("KSHV", "HHV-8", "HHV8", "Human herpesvirus 8", "Human herpesvirus type 8", "Human gammaherpesvirus 8"),
    nl = c("Humaan herpesvirus type 8", "Humaan herpesvirus 8"),
    de = c("Humanes Herpesvirus 8", "Kaposi-Sarkom-Herpesvirus"),
    fr = c("herpèsvirus humain 8", "herpèsvirus associé au sarcome de Kaposi"),
    es = c("herpesvirus humano 8", "herpesvirus asociado al sarcoma de Kaposi")
  ),
  # ---- Vaccine-preventable and exanthematous ------------------------------
  entity("V_MEV", "Measles virus", "species",
    ictv_species = "Morbillivirus hominis",
    en = c("MeV", "Measles", "Rubeola virus"),
    nl = c("Mazelenvirus", "Mazelen-virus"),
    de = c("Masernvirus", "Masern-Virus"),
    fr = c("virus de la rougeole"),
    es = c("virus del sarampión")
  ),
  entity("V_MUV", "Mumps virus", "species",
    ictv_species = "Orthorubulavirus parotitidis",
    en = c("MuV", "Mumps"),
    nl = c("Bofvirus", "Bof-virus"),
    de = c("Mumpsvirus", "Mumps-Virus"),
    fr = c("virus des oreillons"),
    es = c("virus de la parotiditis", "virus de las paperas")
  ),
  entity("V_RUV", "Rubella virus", "species",
    ictv_species = "Rubivirus rubellae",
    en = c("RuV", "Rubella"),
    nl = c("Rubellavirus", "Rodehondvirus"),
    de = c("Rötelnvirus", "Röteln-Virus"),
    fr = c("virus de la rubéole"),
    es = c("virus de la rubéola")
  ),
  entity("V_B19V", "Human parvovirus B19", "species",
    ictv_species = "Erythroparvovirus primate1",
    en = c("Parvovirus B19", "B19V", "Parvovirus", "Erythrovirus B19"),
    nl = c("Parvovirus B19"),
    de = c("Parvovirus B19", "Humanes Parvovirus B19"),
    fr = c("parvovirus B19", "parvovirus humain B19"),
    es = c("parvovirus B19", "parvovirus humano B19")
  ),
  entity("V_BKPYV", "BK polyomavirus", "species",
    ictv_species = "Betapolyomavirus hominis",
    en = c("BK virus", "BKV", "BKPyV"),
    nl = c("BK-virus"),
    de = c("BK-Virus", "BK-Polyomavirus"),
    fr = c("virus BK", "polyomavirus BK"),
    es = c("virus BK", "poliomavirus BK")
  ),
  entity("V_JCPYV", "JC polyomavirus", "species",
    ictv_species = "Betapolyomavirus secuhominis",
    en = c("JC virus", "JCV", "JCPyV"),
    nl = c("JC-virus"),
    de = c("JC-Virus", "JC-Polyomavirus"),
    fr = c("virus JC", "polyomavirus JC"),
    es = c("virus JC", "poliomavirus JC")
  ),
  entity("V_HPV", "Human papillomavirus", "group",
    ictv_genus = "Alphapapillomavirus|Betapapillomavirus|Gammapapillomavirus|Mupapillomavirus|Nupapillomavirus",
    definition = "Human papillomavirus of any type, where the type or risk group is not reported.",
    en = c("HPV", "Papillomavirus"),
    nl = c("Humaan papillomavirus"),
    de = c("Humanes Papillomvirus", "Humanes Papillomavirus"),
    fr = c("papillomavirus humain", "VPH"),
    es = c("virus del papiloma humano", "VPH")
  ),
  entity("V_HRHPV", "High-risk human papillomavirus", "group",
    parent = "V_HPV",
    definition = "Human papillomavirus types 16, 18, 31, 33, 35, 39, 45, 51, 52, 56, 58 and 59 (IARC Group 1).",
    source = "IARC Monographs on the Evaluation of Carcinogenic Risks to Humans, Volume 100B (2012)",
    en = c("hrHPV", "HR-HPV", "High risk HPV", "High-risk HPV"),
    nl = c("Hoog-risico-humaan papillomavirus", "Hoog-risico-HPV", "hrHPV"),
    de = c("Hochrisiko-HPV", "Hochrisiko-Papillomviren"),
    fr = c("papillomavirus humain à haut risque", "HPV à haut risque"),
    es = c("virus del papiloma humano de alto riesgo", "VPH de alto riesgo")
  ),
  entity("V_MCV", "Molluscum contagiosum virus", "species",
    ictv_species = "Molluscipoxvirus molluscum",
    en = c("Molluscum contagiosum"),
    de = c("Molluscum-contagiosum-Virus"),
    fr = c("virus du molluscum contagiosum"),
    es = c("virus del molusco contagioso")
  ),
  # ---- Poxviruses --------------------------------------------------------
  entity("V_OPXV", "Orthopoxvirus", "genus",
    ictv_genus = "Orthopoxvirus",
    ncbi_term = "Orthopoxvirus",
    definition = "Orthopoxvirus not identified to species.",
    en = c("OPXV"),
    de = c("Orthopockenvirus"),
    fr = c("orthopoxvirus"),
    es = c("ortopoxvirus")
  ),
  entity("V_MPXV", "Monkeypox virus", "species",
    parent = "V_OPXV",
    ictv_species = "Orthopoxvirus monkeypox",
    en = c("MPXV", "Mpox virus", "Mpox", "Monkeypox"),
    nl = c("Mpox-virus", "Apenpokkenvirus"),
    de = c("Mpox-Virus", "Affenpockenvirus"),
    fr = c("virus mpox", "virus de la variole du singe"),
    es = c("virus mpox", "virus de la viruela símica", "virus de la viruela del mono")
  ),
  entity("V_VARV", "Variola virus", "species",
    parent = "V_OPXV",
    ictv_species = "Orthopoxvirus variola",
    en = c("VARV", "Smallpox virus"),
    nl = c("Pokkenvirus"),
    de = c("Pockenvirus", "Variolavirus"),
    fr = c("virus de la variole"),
    es = c("virus de la viruela")
  ),
  entity("V_VACV", "Vaccinia virus", "species",
    parent = "V_OPXV",
    ictv_species = "Orthopoxvirus vaccinia",
    en = c("VACV"),
    nl = c("Vacciniavirus"),
    de = c("Vacciniavirus", "Vaccinia-Virus"),
    fr = c("virus de la vaccine"),
    es = c("virus vaccinia")
  ),
  entity("V_CPXV", "Cowpox virus", "species",
    parent = "V_OPXV",
    ictv_species = "Orthopoxvirus cowpox",
    en = c("CPXV"),
    nl = c("Koepokkenvirus"),
    de = c("Kuhpockenvirus"),
    fr = c("virus de la variole bovine"),
    es = c("virus de la viruela bovina")
  ),
  entity("V_PPXV", "Parapoxvirus", "genus",
    ictv_genus = "Parapoxvirus",
    ncbi_term = "Parapoxvirus",
    definition = "Parapoxvirus not identified to species.",
    de = c("Parapockenvirus"),
    fr = c("parapoxvirus"),
    es = c("parapoxvirus")
  ),
  entity("V_ORFV", "Orf virus", "species",
    parent = "V_PPXV",
    ictv_species = "Parapoxvirus orf",
    en = c("ORFV"),
    nl = c("Orf-virus"),
    de = c("Orf-Virus"),
    fr = c("virus de l'orf", "virus de l'ecthyma contagieux"),
    es = c("virus orf")
  ),
  # ---- Retroviruses ------------------------------------------------------
  entity("V_HIV", "Human immunodeficiency virus", "group",
    ictv_species = "Lentivirus humimdef1|Lentivirus humimdef2",
    definition = "Human immunodeficiency virus 1 or 2, where the type is not reported.",
    en = c("HIV", "HIV-1/2", "HIV 1/2"),
    nl = c("Humaan immunodeficiëntievirus", "Hiv"),
    de = c("Humanes Immundefizienz-Virus"),
    fr = c("virus de l'immunodéficience humaine", "VIH"),
    es = c("virus de la inmunodeficiencia humana", "VIH")
  ),
  entity("V_HIV1", "Human immunodeficiency virus 1", "species",
    parent = "V_HIV",
    ictv_species = "Lentivirus humimdef1",
    en = c("HIV-1", "HIV1", "HIV type 1"),
    nl = c("Hiv-1"),
    fr = c("VIH-1"),
    es = c("VIH-1")
  ),
  entity("V_HIV2", "Human immunodeficiency virus 2", "species",
    parent = "V_HIV",
    ictv_species = "Lentivirus humimdef2",
    en = c("HIV-2", "HIV2", "HIV type 2"),
    nl = c("Hiv-2"),
    fr = c("VIH-2"),
    es = c("VIH-2")
  ),
  entity("V_HTLV1", "Human T-lymphotropic virus 1", "virus",
    ictv_species = "Deltaretrovirus priTlym1",
    ictv_virus = "primate T-lymphotropic virus 1",
    ncbi_term = "Human T-cell leukemia virus type I",
    en = c("HTLV-1", "HTLV1", "Human T-cell lymphotropic virus 1", "Human T-cell leukemia virus type 1"),
    fr = c("virus T-lymphotrope humain de type 1"),
    es = c("virus linfotrópico de células T humanas tipo 1")
  ),
  entity("V_HTLV2", "Human T-lymphotropic virus 2", "virus",
    ictv_species = "Deltaretrovirus priTlym2",
    ictv_virus = "primate T-lymphotropic virus 2",
    ncbi_term = "Human T-lymphotropic virus 2",
    en = c("HTLV-2", "HTLV2", "Human T-cell lymphotropic virus 2"),
    fr = c("virus T-lymphotrope humain de type 2"),
    es = c("virus linfotrópico de células T humanas tipo 2")
  ),
  # ---- Arthropod-borne ---------------------------------------------------
  entity("V_DENV", "Dengue virus", "species",
    ictv_species = "Orthoflavivirus denguei",
    definition = "Dengue virus of any of the four serotypes.",
    en = c("DENV", "Dengue"),
    nl = c("Denguevirus"),
    de = c("Denguevirus", "Dengue-Virus"),
    fr = c("virus de la dengue"),
    es = c("virus del dengue")
  ),
  entity("V_ZIKV", "Zika virus", "species",
    ictv_species = "Orthoflavivirus zikaense",
    en = c("ZIKV", "Zika"),
    nl = c("Zikavirus"),
    de = c("Zikavirus", "Zika-Virus"),
    fr = c("virus Zika"),
    es = c("virus del Zika", "virus de Zika")
  ),
  entity("V_CHIKV", "Chikungunya virus", "species",
    ictv_species = "Alphavirus chikungunya",
    en = c("CHIKV", "Chikungunya"),
    nl = c("Chikungunyavirus"),
    de = c("Chikungunya-Virus", "Chikungunyavirus"),
    fr = c("virus du chikungunya"),
    es = c("virus chikungunya", "virus del chikungunya")
  ),
  entity("V_YFV", "Yellow fever virus", "species",
    ictv_species = "Orthoflavivirus flavi",
    en = c("YFV", "Yellow fever"),
    nl = c("Gelekoortsvirus", "Gele koorts virus", "Gele-koortsvirus"),
    de = c("Gelbfiebervirus", "Gelbfieber-Virus"),
    fr = c("virus de la fièvre jaune"),
    es = c("virus de la fiebre amarilla")
  ),
  entity("V_WNV", "West Nile virus", "species",
    ictv_species = "Orthoflavivirus nilense",
    en = c("WNV", "West Nile"),
    nl = c("Westnijlvirus", "West-Nijlvirus"),
    de = c("West-Nil-Virus"),
    fr = c("virus du Nil occidental"),
    es = c("virus del Nilo Occidental")
  ),
  entity("V_TBEV", "Tick-borne encephalitis virus", "group",
    ictv_species = "Orthoflavivirus zilberi|Orthoflavivirus neudoerflense",
    ncbi_term = "Tick-borne encephalitis virus",
    definition = "Tick-borne encephalitis virus of any subtype.",
    en = c("TBEV", "TBE virus", "Tick borne encephalitis virus"),
    nl = c("Tekenencefalitisvirus", "Teken-encefalitisvirus"),
    de = c("FSME-Virus", "Frühsommer-Meningoenzephalitis-Virus"),
    fr = c("virus de l'encéphalite à tiques"),
    es = c("virus de la encefalitis transmitida por garrapatas")
  ),
  entity("V_JEV", "Japanese encephalitis virus", "species",
    ictv_species = "Orthoflavivirus japonicum",
    en = c("JEV"),
    nl = c("Japanse encefalitisvirus", "Japanse-encefalitisvirus"),
    de = c("Japanische-Enzephalitis-Virus"),
    fr = c("virus de l'encéphalite japonaise"),
    es = c("virus de la encefalitis japonesa")
  ),
  entity("V_USUV", "Usutu virus", "species",
    ictv_species = "Orthoflavivirus usutuense",
    en = c("USUV"),
    nl = c("Usutuvirus"),
    de = c("Usutu-Virus"),
    fr = c("virus Usutu"),
    es = c("virus Usutu")
  ),
  entity("V_TOSV", "Toscana virus", "species",
    ictv_species = "Phlebovirus toscanaense",
    en = c("TOSV"),
    nl = c("Toscanavirus"),
    de = c("Toskana-Virus"),
    fr = c("virus Toscana"),
    es = c("virus Toscana")
  ),
  entity("V_OROV", "Oropouche virus", "species",
    ictv_species = "Orthobunyavirus oropoucheense",
    en = c("OROV"),
    nl = c("Oropouchevirus"),
    de = c("Oropouche-Virus"),
    fr = c("virus Oropouche"),
    es = c("virus Oropouche")
  ),
  entity("V_RVFV", "Rift Valley fever virus", "species",
    ictv_species = "Phlebovirus riftense",
    en = c("RVFV"),
    nl = c("Riftdalkoortsvirus"),
    de = c("Rifttalfieber-Virus"),
    fr = c("virus de la fièvre de la vallée du Rift"),
    es = c("virus de la fiebre del valle del Rift")
  ),
  entity("V_CCHFV", "Crimean-Congo hemorrhagic fever virus", "species",
    ictv_species = "Orthonairovirus haemorrhagiae",
    en = c("CCHFV", "Crimean-Congo haemorrhagic fever virus"),
    nl = c("Krim-Congo-hemorragischekoortsvirus"),
    de = c("Krim-Kongo-Hämorrhagisches-Fieber-Virus"),
    fr = c("virus de la fièvre hémorragique de Crimée-Congo"),
    es = c("virus de la fiebre hemorrágica de Crimea-Congo")
  ),
  # ---- Rodent-borne and other zoonotic ----------------------------------
  entity("V_HANTA", "Orthohantavirus", "genus",
    ictv_genus = "Orthohantavirus",
    ncbi_term = "Orthohantavirus",
    definition = "Hantavirus not identified to species.",
    en = c("Hantavirus"),
    nl = c("Hantavirus"),
    de = c("Hantavirus", "Hantaviren"),
    fr = c("hantavirus"),
    es = c("hantavirus")
  ),
  entity("V_PUUV", "Puumala virus", "species",
    parent = "V_HANTA",
    ictv_species = "Orthohantavirus puumalaense",
    en = c("PUUV"),
    nl = c("Puumalavirus"),
    de = c("Puumala-Virus"),
    fr = c("virus Puumala"),
    es = c("virus Puumala")
  ),
  entity("V_SEOV", "Seoul virus", "species",
    parent = "V_HANTA",
    ictv_species = "Orthohantavirus seoulense",
    en = c("SEOV"),
    nl = c("Seoulvirus"),
    de = c("Seoul-Virus"),
    fr = c("virus Séoul"),
    es = c("virus Seúl")
  ),
  entity("V_HTNV", "Hantaan virus", "species",
    parent = "V_HANTA",
    ictv_species = "Orthohantavirus hantanense",
    en = c("HTNV"),
    nl = c("Hantaanvirus"),
    de = c("Hantaan-Virus"),
    fr = c("virus Hantaan"),
    es = c("virus Hantaan")
  ),
  entity("V_DOBV", "Dobrava virus", "species",
    parent = "V_HANTA",
    ictv_species = "Orthohantavirus dobravaense",
    en = c("DOBV", "Dobrava-Belgrade virus"),
    nl = c("Dobravavirus"),
    de = c("Dobrava-Virus", "Dobrava-Belgrad-Virus"),
    fr = c("virus Dobrava"),
    es = c("virus Dobrava")
  ),
  entity("V_LCMV", "Lymphocytic choriomeningitis virus", "species",
    ictv_species = "Mammarenavirus choriomeningitidis",
    en = c("LCMV"),
    nl = c("Lymfocytaire-choriomeningitisvirus"),
    de = c("Lymphozytäre-Choriomeningitis-Virus"),
    fr = c("virus de la chorioméningite lymphocytaire"),
    es = c("virus de la coriomeningitis linfocitaria")
  ),
  entity("V_RABV", "Rabies virus", "species",
    ictv_species = "Lyssavirus rabies",
    en = c("RABV", "Rabies"),
    nl = c("Rabiesvirus", "Hondsdolheidvirus"),
    de = c("Tollwutvirus", "Rabiesvirus"),
    fr = c("virus de la rage"),
    es = c("virus de la rabia")
  ),
  entity("V_EBOV", "Ebola virus", "species",
    ictv_species = "Orthoebolavirus zairense",
    en = c("EBOV", "Zaire ebolavirus", "Ebola"),
    nl = c("Ebolavirus"),
    de = c("Ebolavirus", "Ebola-Virus"),
    fr = c("virus Ebola"),
    es = c("virus del Ébola")
  ),
  entity("V_MARV", "Marburg virus", "species",
    ictv_species = "Orthomarburgvirus marburgense",
    en = c("MARV"),
    nl = c("Marburgvirus"),
    de = c("Marburgvirus", "Marburg-Virus"),
    fr = c("virus de Marburg"),
    es = c("virus de Marburgo")
  ),
  entity("V_LASV", "Lassa virus", "species",
    ictv_species = "Mammarenavirus lassaense",
    en = c("LASV"),
    nl = c("Lassavirus"),
    de = c("Lassavirus", "Lassa-Virus"),
    fr = c("virus de Lassa"),
    es = c("virus de Lassa")
  ),
  entity("V_NIV", "Nipah virus", "species",
    ictv_species = "Henipavirus nipahense",
    en = c("NiV"),
    nl = c("Nipahvirus"),
    de = c("Nipah-Virus"),
    fr = c("virus Nipah"),
    es = c("virus Nipah")
  ),
  entity("V_HENV", "Hendra virus", "species",
    ictv_species = "Henipavirus hendraense",
    nl = c("Hendravirus"),
    de = c("Hendra-Virus"),
    fr = c("virus Hendra"),
    es = c("virus Hendra")
  ),
  # ---- Groups defined by resistance or pathotype -------------------------
  entity("G_MRSA", "Methicillin-resistant Staphylococcus aureus", "group",
    kind = "group",
    parent = "B_STPHY_AURS",
    definition = "Staphylococcus aureus carrying mecA or mecC, or resistant to cefoxitin or oxacillin.",
    source = eucast_mechanisms,
    en = c("MRSA", "Meticillin-resistant Staphylococcus aureus", "Methicillin resistant Staphylococcus aureus"),
    nl = c("Methicilline-resistente Staphylococcus aureus", "Meticilline-resistente Staphylococcus aureus"),
    de = c("Methicillin-resistenter Staphylococcus aureus"),
    fr = c("Staphylococcus aureus résistant à la méticilline", "SARM"),
    es = c("Staphylococcus aureus resistente a la meticilina")
  ),
  entity("G_VRE", "Vancomycin-resistant Enterococcus", "group",
    kind = "group",
    parent = "B_ENTRC",
    definition = "Enterococcus (in practice E. faecium or E. faecalis) carrying vanA or vanB, or resistant to vancomycin.",
    source = eucast_mechanisms,
    en = c("VRE", "Vancomycin-resistant enterococci", "Vancomycin resistant Enterococcus"),
    nl = c("Vancomycine-resistente enterococ", "Vancomycine-resistente enterococcen"),
    de = c("Vancomycin-resistente Enterokokken"),
    fr = c("entérocoque résistant à la vancomycine", "ERV"),
    es = c("enterococo resistente a la vancomicina", "ERV")
  ),
  entity("G_CPE", "Carbapenemase-producing Enterobacterales", "group",
    kind = "group",
    parent = "B_[ORD]_ENTRBCTR",
    definition = "Enterobacterales producing a carbapenemase (KPC, NDM, VIM, IMP, OXA-48-like or other).",
    source = eucast_mechanisms,
    en = c("CPE", "Carbapenemase producing Enterobacterales", "Carbapenemase-producing Enterobacteriaceae", "CP-CRE"),
    nl = c("Carbapenemase-producerende Enterobacterales", "CPE"),
    de = c("Carbapenemase-bildende Enterobacterales", "Carbapenemase-produzierende Enterobacterales"),
    fr = c("entérobactérie productrice de carbapénémase", "EPC"),
    es = c("enterobacteria productora de carbapenemasa", "EPC")
  ),
  entity("G_CPAB", "Carbapenemase-producing Acinetobacter baumannii", "group",
    kind = "group",
    parent = "B_ACNTB_BMNN",
    definition = "Acinetobacter baumannii producing a carbapenemase.",
    source = eucast_mechanisms,
    en = c("CP-Acinetobacter baumannii", "Carbapenemase producing Acinetobacter baumannii"),
    nl = c("Carbapenemase-producerende Acinetobacter baumannii"),
    de = c("Carbapenemase-bildender Acinetobacter baumannii"),
    fr = c("Acinetobacter baumannii producteur de carbapénémase"),
    es = c("Acinetobacter baumannii productor de carbapenemasa")
  ),
  entity("G_CPPA", "Carbapenemase-producing Pseudomonas aeruginosa", "group",
    kind = "group",
    parent = "B_PSDMN_AERG",
    definition = "Pseudomonas aeruginosa producing a carbapenemase.",
    source = eucast_mechanisms,
    en = c("CP-Pseudomonas aeruginosa", "Carbapenemase producing Pseudomonas aeruginosa"),
    nl = c("Carbapenemase-producerende Pseudomonas aeruginosa"),
    de = c("Carbapenemase-bildende Pseudomonas aeruginosa"),
    fr = c("Pseudomonas aeruginosa producteur de carbapénémase"),
    es = c("Pseudomonas aeruginosa productora de carbapenemasa")
  ),
  entity("G_ESBL", "ESBL-producing Enterobacterales", "group",
    kind = "group",
    parent = "B_[ORD]_ENTRBCTR",
    definition = "Enterobacterales producing an extended-spectrum beta-lactamase.",
    source = eucast_mechanisms,
    en = c("ESBL", "ESBL-E", "ESBL producing Enterobacterales", "Extended-spectrum beta-lactamase-producing Enterobacterales"),
    nl = c("ESBL-producerende Enterobacterales"),
    de = c("ESBL-bildende Enterobacterales"),
    fr = c("entérobactérie productrice de BLSE", "EBLSE", "BLSE"),
    es = c("enterobacteria productora de BLEE", "BLEE")
  ),
  entity("G_STEC", "Shiga toxin-producing Escherichia coli", "group",
    kind = "group",
    parent = "B_ESCHR_COLI",
    definition = "Escherichia coli carrying stx1 and/or stx2, enterohaemorrhagic E. coli included.",
    source = kaper_2004,
    en = c("STEC", "VTEC", "Verocytotoxin-producing Escherichia coli", "Shiga toxin producing Escherichia coli", "Shiga toxin-producing E. coli"),
    nl = c("Shigatoxine-producerende Escherichia coli"),
    de = c("Shigatoxin-bildende Escherichia coli"),
    fr = c("Escherichia coli producteur de shigatoxines"),
    es = c("Escherichia coli productora de toxina Shiga")
  ),
  entity("G_ETEC", "Enterotoxigenic Escherichia coli", "group",
    kind = "group",
    parent = "B_ESCHR_COLI",
    definition = "Escherichia coli carrying the heat-labile (elt) and/or heat-stable (est) enterotoxin genes.",
    source = kaper_2004,
    en = c("ETEC", "Enterotoxigenic E. coli"),
    nl = c("Enterotoxigene Escherichia coli"),
    de = c("Enterotoxische Escherichia coli", "Enterotoxinbildende Escherichia coli"),
    fr = c("Escherichia coli entérotoxinogène"),
    es = c("Escherichia coli enterotoxigénica")
  )
)

catalogue <- do.call(rbind, lapply(entities, `[[`, "row"))
aliases <- do.call(rbind, lapply(entities, `[[`, "aliases"))

# ---- ICTV ----------------------------------------------------------------
vmr_file <- tempfile(fileext = ".xlsx")
utils::download.file(vmr_url, vmr_file, mode = "wb", quiet = TRUE)
vmr <- as.data.frame(readxl::read_excel(vmr_file, sheet = "VMR MSL41", guess_max = 1e5))
vmr_all <- vmr
vmr <- vmr[vmr[["Exemplar or additional isolate"]] == "E", ]

split_pipe <- function(x) if (is.na(x)) character(0) else strsplit(x, "|", fixed = TRUE)[[1]]

catalogue$ictv_id <- NA_character_
catalogue$ictv_virus_name <- NA_character_
catalogue$ictv_abbreviation <- NA_character_
for (i in seq_len(nrow(catalogue))) {
  species <- split_pipe(catalogue$ictv_species[i])
  genera <- split_pipe(catalogue$ictv_genus[i])
  missing_species <- setdiff(species, vmr$Species)
  missing_genera <- setdiff(genera, vmr$Genus)
  if (length(missing_species) || length(missing_genera)) {
    stop(catalogue$id[i], ": not in ", vmr_release, ": ",
      paste(c(missing_species, missing_genera), collapse = ", "),
      call. = FALSE
    )
  }
  if (length(species) == 1) {
    row <- vmr[vmr$Species == species, ][1, ]
    catalogue$ictv_id[i] <- row$ICTV_ID
    names_here <- strsplit(row[["Virus name(s)"]], ";\\s*")[[1]]
    wanted <- catalogue$ictv_virus[i]
    if (!is.na(wanted)) {
      # A virus below the species rank need not be the species'
      # exemplar (SARS-CoV-2 is an additional isolate of its species), so
      # it is looked for among every isolate of the species.
      isolates <- vmr_all[vmr_all$Species == species, "Virus name(s)"]
      if (!any(grepl(wanted, isolates, fixed = TRUE))) {
        stop(catalogue$id[i], ": '", wanted, "' is not a virus name of ", species,
          " in ", vmr_release, ".",
          call. = FALSE
        )
      }
      catalogue$ictv_virus_name[i] <- wanted
    } else {
      catalogue$ictv_virus_name[i] <- paste(names_here, collapse = "; ")
      catalogue$ictv_abbreviation[i] <- row[["Virus name abbreviation(s)"]]
    }
  }
}

# The ranks above the species, and the genome, as ICTV gives them: those all
# of an entry's species, or its genus, share; a rank on which they differ,
# or that ICTV leaves empty, stays empty.
ictv_ranks <- c(
  ictv_realm = "Realm", ictv_kingdom = "Kingdom", ictv_phylum = "Phylum", ictv_subphylum = "Subphylum",
  ictv_class = "Class", ictv_order = "Order", ictv_suborder = "Suborder", ictv_family = "Family",
  ictv_subfamily = "Subfamily", ictv_subgenus = "Subgenus", ictv_genome = "Genome"
)
ictv_lineage <- function(catalogue, vmr) {
  for (column in names(ictv_ranks)) catalogue[[column]] <- NA_character_
  for (i in seq_len(nrow(catalogue))) {
    species <- split_pipe(catalogue$ictv_species[i])
    genera <- split_pipe(catalogue$ictv_genus[i])
    rows <- vmr[vmr$Species %in% species | vmr$Genus %in% genera, , drop = FALSE]
    if (nrow(rows) == 0) next
    for (column in names(ictv_ranks)) {
      values <- unique(rows[[ictv_ranks[[column]]]])
      if (length(values) == 1 && !is.na(values) && nzchar(values)) catalogue[[column]][i] <- values
    }
  }
  # A group without a taxon of its own (parainfluenza viruses) takes the
  # ranks its members share.
  for (i in which(is.na(catalogue$ictv_genus) & is.na(catalogue$ictv_species))) {
    members <- catalogue[catalogue$parent %in% catalogue$id[i], , drop = FALSE]
    if (nrow(members) == 0) next
    for (column in names(ictv_ranks)) {
      values <- unique(members[[column]])
      if (length(values) == 1 && !is.na(values)) catalogue[[column]][i] <- values
    }
  }
  catalogue
}
catalogue <- ictv_lineage(catalogue, vmr)

# ---- NCBI Taxonomy -------------------------------------------------------
ncbi_lookup <- function(term) {
  url <- paste0(
    "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/esearch.fcgi?db=taxonomy&retmode=json&term=",
    utils::URLencode(paste0(term, "[Scientific Name]"), reserved = TRUE)
  )
  Sys.sleep(0.4)
  ids <- jsonlite::fromJSON(url)$esearchresult$idlist
  if (length(ids) == 1) ids else NA_character_
}
catalogue$ncbi_query <- ifelse(
  !is.na(catalogue$ncbi_term),
  catalogue$ncbi_term,
  ifelse(
    catalogue$rank == "species" & !is.na(catalogue$ictv_species) &
      !grepl("|", catalogue$ictv_species, fixed = TRUE),
    catalogue$ictv_species,
    NA_character_
  )
)
catalogue$ncbi_taxid <- vapply(
  catalogue$ncbi_query,
  function(term) if (is.na(term)) NA_character_ else ncbi_lookup(term),
  character(1)
)

catalogue$taxonomy_source <- ifelse(
  is.na(catalogue$ictv_species) & is.na(catalogue$ictv_genus),
  NA_character_,
  vmr_release
)

# ---- Checks --------------------------------------------------------------
normalise <- function(x) {
  x <- tolower(enc2utf8(x))
  x <- gsub("[-_]+", " ", x)
  trimws(gsub("\\s+", " ", x))
}
keys <- data.frame(
  id = c(catalogue$id, aliases$id),
  key = normalise(c(catalogue$name, aliases$alias))
)
keys <- unique(keys)
clash <- keys$key[duplicated(keys$key)]
if (length(clash)) {
  stop("Names or aliases naming more than one entry: ", paste(unique(clash), collapse = ", "), call. = FALSE)
}
amr_clash <- intersect(keys$key, normalise(AMR::microorganisms$fullname))
if (length(amr_clash)) {
  stop("Names or aliases that are also AMR names: ", paste(amr_clash, collapse = ", "), call. = FALSE)
}
parents <- catalogue$parent[!is.na(catalogue$parent)]
bad_parent <- parents[!(parents %in% catalogue$id | parents %in% AMR::microorganisms$mo)]
if (length(bad_parent)) {
  stop("Unknown parents: ", paste(bad_parent, collapse = ", "), call. = FALSE)
}
lost <- catalogue$id[!is.na(catalogue$ncbi_query) & is.na(catalogue$ncbi_taxid)]
if (length(lost)) {
  message("No single NCBI Taxonomy match for: ", paste(lost, collapse = ", "))
}

# ---- Short names -----------------------------------------------------------
# The name the dashboard shows where space is short (the Outbreaks rail),
# as clinicians write it. Bacteria are left empty: their short name comes
# from the AMR package. An entry without one is shown by its full name.
short_names <- c(
  V_FLUAV = "Influenza A", V_FLUBV = "Influenza B",
  V_HRSV = "RSV", V_HMPV = "hMPV",
  V_HPIV = "PIV", V_HPIV1 = "PIV-1", V_HPIV2 = "PIV-2", V_HPIV3 = "PIV-3", V_HPIV4 = "PIV-4",
  V_HCOV229E = "HCoV-229E", V_HCOVNL63 = "HCoV-NL63", V_HCOVOC43 = "HCoV-OC43", V_HCOVHKU1 = "HCoV-HKU1",
  V_HPEV = "HPeV", V_HADVF = "Adenovirus F", V_HASTV = "Astrovirus",
  V_HBV = "HBV", V_HCV = "HCV", V_DENV = "Dengue",
  G_MRSA = "MRSA", G_VRE = "VRE", G_CPE = "CPE", G_CPAB = "CPAB", G_CPPA = "CPPA",
  G_ESBL = "ESBL", G_STEC = "STEC", G_ETEC = "ETEC"
)
catalogue$short_name <- unname(short_names[catalogue$id])

# ---- Write ---------------------------------------------------------------
dir.create("inst/pathogens", showWarnings = FALSE)
catalogue <- catalogue[, c(
  "id", "name", "kind", "rank", "parent", "definition",
  "ictv_realm", "ictv_kingdom", "ictv_phylum", "ictv_subphylum", "ictv_class", "ictv_order", "ictv_suborder",
  "ictv_family", "ictv_subfamily", "ictv_genus", "ictv_subgenus", "ictv_species", "ictv_genome", "ictv_id", "ictv_virus_name", "ictv_abbreviation", "taxonomy_source",
  "ncbi_taxid", "ncbi_query", "source", "short_name"
)]
aliases <- aliases[order(aliases$id, aliases$language, aliases$alias, method = "radix"), ]
utils::write.csv(catalogue, "inst/pathogens/episodic_pathogens.csv", row.names = FALSE, na = "", fileEncoding = "UTF-8")
utils::write.csv(aliases, "inst/pathogens/episodic_pathogen_aliases.csv", row.names = FALSE, na = "", fileEncoding = "UTF-8")
