# Industrial Capability Space: trade workstream (pure functions; no IO).
# Used by scripts/capability_space/fetch_trade.R. Sources: census_trade_hs, census_trade_naics, atlas_hs92.
# Conventions: HS codes are 6-character strings; NAICS codes as published by the Census trade API
# (e.g. '3361', '336111', '31-33'); partner geo ids are ISO3, 'WLD' (world total), 'EU27' (Census EU
# aggregate) or 'CENSUS-<code>' (other Census groupings / unmapped codes).

# --- 1. Technology HS6 baskets (auto, grid) --------------------------------------------------------------

# Technologies with a curated HS6 trade basket. Each basket is written to
# data/capability_space/concordances/<technology>_trade_hs6.csv by the fetcher.
cs_trade_basket_technologies <- function() c("auto", "grid")

# Curated rules for one technology: an HS prefix (heading or subheading) -> product group. The longest
# matching prefix wins. `specificity` is the concordance mapping_quality of the code to the technology:
#   exact = technology-specific code; partial = general-use goods of which the technology is one use;
#   ambiguous = classification of the technology-relevant good under this code is uncertain.
# Grid rules also carry `activity_ids` (grid activities the code serves beyond the hs6 lists of the mapping
# file, ';'-separated); the auto rules have none.
cs_trade_basket_rules <- function(technology = "auto") {
  switch(technology,
         auto = cs_trade_basket_rules_auto(),
         grid = cs_trade_basket_rules_grid(),
         stop("No trade basket rules for technology '", technology, "'"))
}

# Automotive basket (auto_trade_hs6.csv).
cs_trade_basket_rules_auto <- function() {
  r <- function(prefix, group, q, note = NA_character_) data.frame(prefix = prefix, product_group = group,
    specificity = q, rule_note = note, stringsAsFactors = FALSE)
  rbind(
    r(c("870321", "870322", "870323", "870324", "870331", "870332", "870333"), "finished_vehicles_ice", "exact",
      "Passenger vehicles with only a piston engine (HS2017+); in HS2012 (2013-2016) these codes also held hybrids"),
    r("870390", "finished_vehicles_ice", "partial",
      "Other passenger vehicles: in HS2012 (2013-2016) includes battery-electric and hybrid cars; from HS2017 mostly residual (e.g. other propulsion)"),
    r(c("870340", "870350"), "finished_vehicles_ev", "exact", "Non-plug-in hybrid passenger vehicles (HS2017+)"),
    r(c("870360", "870370"), "finished_vehicles_ev", "exact", "Plug-in hybrid passenger vehicles (HS2017+)"),
    r("870380", "finished_vehicles_ev", "exact", "Passenger vehicles with only an electric motor (BEV, also FCEV); HS2017+; no HS2012/HS92 equivalent (inside 870390)"),
    r(c("870120", "870121", "870122", "870123", "870124", "870129"), "commercial_vehicles", "exact",
      "Road tractors for semi-trailers; split by propulsion in HS2017"),
    r("8702", "commercial_vehicles", "exact", "Buses (10+ persons); propulsion split from HS2017"),
    r("8704", "commercial_vehicles", "exact", "Goods vehicles; hybrid/electric split (870441-870460) from HS2022"),
    r("870410", "commercial_vehicles", "partial", "Off-highway dumpers (mining/construction)"),
    r(c("840731", "840732", "840733", "840734", "840820"), "conventional_components", "exact", "Piston engines for vehicles of chapter 87"),
    r(c("840991", "840999"), "conventional_components", "partial", "Parts of piston engines (also non-vehicle engines)"),
    r(c("8706", "8707", "8708"), "conventional_components", "exact", "Chassis with engines, bodies, parts and accessories of motor vehicles (8708 includes EV-relevant parts)"),
    r(c("401110", "401120"), "conventional_components", "exact", "New pneumatic tyres for cars and for buses/lorries"),
    r(c("700711", "700721"), "conventional_components", "exact", "Toughened and laminated safety glass for vehicles"),
    r("940120", "conventional_components", "exact", "Seats for motor vehicles"),
    r("8512", "conventional_components", "exact", "Electrical lighting, signalling, wipers, defrosters for vehicles"),
    r("854430", "conventional_components", "exact", "Ignition and other wiring sets for vehicles, aircraft, ships (wiring harnesses)"),
    r(c("851110", "851140", "851150"), "conventional_components", "partial", "Spark plugs, starter motors, generators for internal combustion engines"),
    r("850710", "conventional_components", "partial", "Lead-acid accumulators for starting piston engines (SLI batteries)"),
    r(c("841330", "842123", "842131"), "conventional_components", "partial", "Fuel/lubricant pumps, oil/fuel filters and intake air filters for internal combustion engines"),
    r("850760", "ev_components", "partial", "Li-ion accumulators (cells, modules, packs): EV traction plus consumer electronics, stationary storage and tools; cannot be separated"),
    r("850750", "ev_components", "partial", "Nickel-metal hydride accumulators (non-plug-in hybrids, also consumer)"),
    r("850790", "ev_components", "partial", "Parts of electric accumulators (incl. separators per HS notes); all chemistries and uses"),
    r(c("850131", "850132", "850133", "850134", "850140", "850151", "850152", "850153"), "ev_components", "partial",
      "Electric motors (DC, AC); traction motors are one use among many; HS2022 added 850171-850180 for PV generators (not included)"),
    r("850300", "ev_components", "partial", "Parts of electric motors and generators"),
    r("850440", "ev_components", "partial", "Static converters (inverters, on-board chargers, DC-DC, also UPS, PV inverters, power supplies): caveat as in energy_hs6_master"),
    r("850511", "ev_components", "partial", "Metal permanent magnets (incl. NdFeB traction-motor magnets; all uses)"),
    r(c("8541", "8542"), "semiconductors", "partial", "Discrete semiconductors and integrated circuits, all end uses; HS2022 restructured 8541.4x (LEDs, PV) and added 854151"),
    r(c("8456", "8457", "8458", "8459", "8460", "8461", "8462", "8463"), "production_equipment", "partial",
      "Metal-working machine tools (removal and forming); all user industries; 8462 restructured in HS2022"),
    r("8466", "production_equipment", "partial", "Parts and accessories of machine tools (incl. woodworking/stone machines of 8464-8465)"),
    r("847950", "production_equipment", "partial", "Industrial robots n.e.s. (HS2007+); robots classified with the machine they serve are elsewhere"),
    r("8480", "production_equipment", "partial", "Moulding boxes, moulds for metal, plastics, rubber, glass"),
    r("8515", "production_equipment", "partial", "Electric/laser welding, brazing and soldering machines"),
    r("848620", "production_equipment", "partial", "Machines for manufacturing semiconductor devices or electronic integrated circuits"),
    r(c("282520", "283691"), "materials", "partial", "Lithium hydroxide/oxide and lithium carbonate (battery and non-battery uses)"),
    r("284190", "materials", "ambiguous", "Other salts of oxometallic acids: commonly used for NMC/NCA cathode active material, but mixed with unrelated salts"),
    r("284290", "materials", "ambiguous", "Other salts of inorganic acids: LFP cathode material is often declared here; mixed content"),
    r(c("250410", "250490", "380110"), "materials", "partial", "Natural graphite (powder/flakes, other) and artificial graphite (anode precursor; also refractories, electrodes)"),
    r(c("750110", "750120", "282540", "283324", "810520", "282200"), "materials", "partial", "Nickel and cobalt intermediates (mattes, oxide sinters, oxides, sulphates, cobalt mattes/intermediates, cobalt oxides)"),
    r("280530", "materials", "partial", "Rare-earth metals, scandium and yttrium (magnet feedstock)"),
    r(c("760110", "760120", "760612"), "materials", "partial", "Unwrought aluminium and aluminium-alloy plates/sheets (body sheet among many uses)"),
    r(c("7208", "7209", "7210", "7211", "7212"), "materials", "partial", "Flat-rolled iron and non-alloy steel (hot-rolled, cold-rolled, coated): autos are a major but minority use"),
    r(c("722550", "722611", "722619"), "materials", "partial", "Alloy flat-rolled steel: cold-rolled (722550) and silicon-electrical steel (722611 grain-oriented, 722619 non-oriented: motor laminations)"),
    # Battery chain extension (2026-12-21). Codes of the eight-stage battery chain (concordances/battery_chain_hs6.csv)
    # not already in the basket. They sit in separate battery_chain_* groups so that the existing groups (and their
    # sums) are unchanged; group sums of these codes are dominated by their broad codes and are not battery-chain totals.
    r("253090", "battery_chain_minerals", "ambiguous", "Mineral substances n.e.s.: residual heading in which spodumene and other lithium-mineral concentrates are declared among many other minerals"),
    r(c("260400", "260500"), "battery_chain_minerals", "partial", "Nickel ores and concentrates (stainless steel is the larger use) and cobalt ores and concentrates"),
    r("260200", "battery_chain_minerals", "partial", "Manganese ores and concentrates: steelmaking is the dominant use; batteries are a minor one"),
    r(c("283329", "282010", "282090"), "battery_chain_materials", "partial", "Sulphates n.e.s. (cobalt and manganese sulphates among others), manganese dioxide (EMD; mostly primary cells) and other manganese oxides"),
    r("280519", "battery_chain_materials", "partial", "Alkali or alkaline-earth metals other than sodium and calcium (lithium metal among them)"),
    r(c("282739", "283699"), "battery_chain_materials", "ambiguous", "Chlorides n.e.s. and carbonates n.e.s. (lithium/cobalt chlorides; cobalt, manganese and nickel carbonates): residual subheadings"),
    r(c("282690", "292090"), "battery_chain_materials", "ambiguous", "Complex fluorine salts n.e.s. (LiPF6 electrolyte salt) and esters of other inorganic acids (carbonate electrolyte solvents): residual subheadings"),
    r("390469", "battery_chain_materials", "partial", "Fluoro-polymers other than PTFE, primary forms (PVDF electrode binder among them)"),
    r(c("285390", "285300"), "battery_chain_materials", "ambiguous", "Other inorganic compounds n.e.s. (HS2017+ 285390; HS2007-2012 285300): mixed nickel-cobalt-manganese hydroxide (pCAM) is declared here by some importers; residual subheading"),
    r(c("283529", "284169"), "battery_chain_materials", "partial", "Phosphates n.e.s. (iron phosphate, LFP precursor, among others) and manganites/manganates n.e.s. (LMO cathode material among others)"),
    r("380190", "battery_chain_materials", "partial", "Graphite or carbon-based preparations and semi-manufactures (anode graphite preparations among electrodes, pastes and blocks)"),
    r(c("741011", "741012"), "battery_chain_materials", "partial", "Copper foil not backed, <= 0.15 mm (anode current collector foil among other uses)"),
    r(c("741021", "741022"), "battery_chain_materials", "ambiguous", "Copper foil backed (mainly printed-circuit laminates; battery current collectors are unbacked foil)"),
    r(c("760711", "760719"), "battery_chain_materials", "partial", "Aluminium foil not backed, <= 0.2 mm (cathode current collector foil; mostly packaging foil)"),
    r(c("854913", "854914", "854919"), "battery_chain_recycling", "partial", "Waste and scrap of batteries not containing lead, cadmium or mercury (sorted, unsorted, other): HS2022 codes, no rows before 2022"),
    r("854810", "battery_chain_recycling", "ambiguous", "Waste and scrap of primary cells, batteries and accumulators, all chemistries incl. lead-acid (HS2002-HS2017 predecessor of 8549.11-19; US rows 2013-2021)"),
    r("262099", "battery_chain_recycling", "ambiguous", "Slag, ash and residues containing metals n.e.s. (black mass is declared here by some traders): residual subheading"),
    r(c("810530", "750300"), "battery_chain_recycling", "partial", "Cobalt waste and scrap; nickel waste and scrap (mostly alloy and stainless scrap)"),
    r(c("841939", "842010"), "battery_chain_equipment", "partial", "Dryers n.e.s. (electrode and cell drying among many uses) and calendering/rolling machines other than for metal or glass (electrode calendering among others)"),
    r(c("903180", "903033"), "battery_chain_equipment", "partial", "Measuring and checking instruments n.e.s. and electrical test instruments without recording device (cell formation and test equipment among many uses)")
  )
}

# Grid equipment basket (grid_trade_hs6.csv): transformers and their parts, power electronics, MV/HV and
# LV switchgear, relays, control boards, switchgear parts, winding wire and power cable, insulators and
# insulating fittings, electrical steel, power semiconductors and (context only) AC generators.
cs_trade_basket_rules_grid <- function() {
  r <- function(prefix, group, q, note = NA_character_, act = NA_character_) data.frame(prefix = prefix,
    product_group = group, specificity = q, activity_ids = act, rule_note = note, stringsAsFactors = FALSE)
  rbind(
    r(c("850421", "850422", "850423"), "transformers_liquid", "exact",
      "Liquid-dielectric transformers: <=650 kVA (distribution), 650 kVA-10 MVA, >10 MVA (large power, GSU, HVDC converter transformers)"),
    r(c("850433", "850434"), "transformers_dry", "exact", "Dry-type transformers 16-500 kVA and >500 kVA (distribution and power)"),
    r(c("850431", "850432"), "transformers_dry", "partial",
      "Dry-type transformers <=1 kVA and 1-16 kVA: instrument transformers (CT/VT) mixed with electronics and control transformers"),
    r("850440", "power_electronics", "partial", "Static converters: HVDC/FACTS/grid PCS among UPS, PV and EV inverters, chargers and power supplies; cannot be separated"),
    r("850450", "power_electronics", "partial", "Inductors and reactors (shunt/series reactors among electronic chokes)"),
    r("850490", "transformer_parts", "partial", "Parts of transformers, static converters and inductors (cores, tanks, bushings declared as parts)"),
    r("8535", "switchgear_hv", "exact", "Switching/protecting apparatus >1000 V: fuses, circuit breakers (<72.5 kV, >=72.5 kV), disconnectors, surge arresters, other"),
    r(c("853610", "853620", "853630"), "switchgear_lv", "partial", "LV (<=1000 V) fuses, circuit breakers and protective devices: grid and building/industrial uses"),
    r(c("853641", "853649"), "relays", "ambiguous",
      "Relays <=60 V and >60 V (<=1000 V): protection relays are a small share of mostly control, automotive and electronic relays; IEDs may be declared under 8537 or 9032",
      act = "GRD-13"),
    r("853710", "control_boards", "partial", "Boards, panels and consoles for electric control or distribution <=1000 V (incl. building panelboards, PLC cabinets)"),
    r("853720", "control_boards", "exact", "Boards, panels and consoles >1000 V (MV switchboards, substation control boards)"),
    r(c("853810", "853890"), "switchgear_parts", "partial", "Parts for apparatus of 8535-8537 (unequipped boards and cabinets; other parts): all voltages"),
    r(c("854411", "854419"), "winding_wire", "partial", "Winding (magnet) wire of copper / other metal: transformers, motors and generators"),
    r("854449", "power_cable_lv", "partial", "Insulated conductors <=1000 V without connectors: LV power cable and building wire, also control and data cable"),
    r("854460", "power_cable_mv_hv", "exact", "Insulated conductors >1000 V: MV/HV/EHV and submarine power cable (also some non-utility MV cable)"),
    r("8546", "insulators", "exact", "Electrical insulators of glass, ceramics and other materials (line, station and bushing insulators)"),
    r("8547", "insulators", "partial", "Insulating fittings (ceramic, plastic, other) and electrical conduit tubing: grid and general electrical uses"),
    r(c("722511", "722611"), "electrical_steel", "exact", "Grain-oriented silicon-electrical steel (GOES), >=600 mm and <600 mm: transformer cores"),
    r(c("722519", "722619"), "electrical_steel", "partial", "Non-oriented silicon-electrical steel (NOES): motor and generator laminations, small transformers"),
    r(c("854110", "854129", "854130"), "power_semiconductors", "partial",
      "Diodes, transistors >=1 W (IGBT, MOSFET, SiC) and thyristors: grid converters are one use among industrial drives, EVs, PV and consumer power"),
    r(c("850161", "850162", "850163", "850164"), "ac_generators", "partial",
      "AC generators (alternators), all sizes: generation equipment, outside the grid activity scope; kept for context")
  )
}

# Activity x HS6 pairs from the `activities` list of a parsed mapping file (one row per hs6 named).
cs_trade_mapping_hs6 <- function(activities) {
  rows <- lapply(activities, function(a) {
    h <- unlist(a$hs6)
    if (!length(h)) return(NULL)
    data.frame(activity_id = a$id, hs6 = as.character(h), stringsAsFactors = FALSE)
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (!length(rows)) return(data.frame(activity_id = character(), hs6 = character(), stringsAsFactors = FALSE))
  unique(do.call(rbind, rows))
}

# Classification code of a basket product group: 'basket:<group>' for auto (unchanged since v1),
# 'basket:<technology>:<group>' for every other technology.
cs_trade_basket_code <- function(product_group, technology = "auto") {
  if (identical(technology, "auto")) paste0("basket:", product_group) else paste0("basket:", technology, ":", product_group)
}

# Technology of a basket classification code (inverse of cs_trade_basket_code); NA for non-basket codes.
cs_trade_basket_tech <- function(code) {
  out <- rep(NA_character_, length(code))
  b <- !is.na(code) & startsWith(code, "basket:")
  rest <- sub("^basket:", "", code[b])
  out[b] <- ifelse(grepl(":", rest, fixed = TRUE), sub(":.*$", "", rest), "auto")
  out
}

# Eight battery supply-chain stages (stage ids used across the module's battery work).
cs_trade_battery_stages <- function() {
  data.frame(
    stage_id = paste0("BSC-S", 1:8),
    stage = c("mining_extraction", "refining_conversion", "components_materials", "cell_manufacturing",
              "modules_packs_bms", "end_uses", "recycling_recovery", "production_equipment"),
    stringsAsFactors = FALSE)
}

# Checks of data/capability_space/concordances/battery_chain_hs6.csv against the stage list and the trade basket.
# Returns a data.frame(check, hs6, detail); empty when consistent.
cs_trade_check_battery_chain <- function(bc, basket) {
  out <- list()
  add <- function(check, hs6, detail) if (length(hs6)) out[[length(out) + 1]] <<- data.frame(check = check, hs6 = hs6, detail = detail, stringsAsFactors = FALSE)
  st <- cs_trade_battery_stages()
  add("duplicate_hs6", bc$hs6[duplicated(bc$hs6)], "one row per HS6 code")
  add("bad_hs6", bc$hs6[!grepl("^[0-9]{6}$", bc$hs6)], "six digits")
  bad <- !(bc$stage_id %in% st$stage_id) | st$stage[match(bc$stage_id, st$stage_id)] != bc$stage
  add("bad_stage", bc$hs6[is.na(bad) | bad], "stage_id and stage must match cs_trade_battery_stages()")
  add("bad_specificity", bc$hs6[!bc$specificity %in% c("battery-specific", "mixed heading", "broad")], "battery-specific / mixed heading / broad")
  add("bad_hs92_meaningful", bc$hs6[!bc$hs92_meaningful %in% c("yes", "weak", "no")], "yes / weak / no")
  add("not_in_trade_basket", bc$hs6[!bc$hs6 %in% basket$hs6], "every battery-chain code is pulled through concordances/auto_trade_hs6.csv")
  hs22 <- bc$hs6[startsWith(bc$hs6, "8549")]
  add("hs2022_code_not_flagged", hs22[bc$hs_version_first[match(hs22, bc$hs6)] != "HS2022"], "8549.xx codes exist only from HS2022")
  m <- match(bc$hs6, basket$hs6)
  dif <- !is.na(m) & !is.na(basket$hs92_code[m]) & bc$hs92_meaningful != "no" & bc$hs92_equivalent != basket$hs92_code[m]
  add("hs92_differs_from_basket", bc$hs6[dif], "hs92_equivalent should equal the basket's hs92_code unless hs92_meaningful = no")
  if (!length(out)) return(data.frame(check = character(), hs6 = character(), detail = character()))
  do.call(rbind, out)
}

# Index of the longest matching rule prefix for each code (NA when none matches).
cs_trade_match_rules <- function(codes, prefixes) {
  vapply(codes, function(cd) {
    hit <- which(startsWith(cd, prefixes))
    if (!length(hit)) NA_integer_ else hit[which.max(nchar(prefixes[hit]))]
  }, integer(1), USE.NAMES = FALSE)
}

# Chapters to enumerate (the rules never reach outside them).
cs_trade_basket_chapters <- function(rules = cs_trade_basket_rules()) sort(unique(substr(rules$prefix, 1, 2)))

# HS headings (4-digit) to query: the Census API times out on chapter wildcards but answers heading
# wildcards for all partners and all years in one call.
cs_trade_basket_headings <- function(rules = cs_trade_basket_rules()) sort(unique(substr(rules$prefix, 1, 4)))

# Codes enumerated from Census rows (parsed, with *_COMMODITY, *_COMMODITY_SDESC and time): one row per
# HS6 code with the latest description and the HS versions in force in the years the code was reported.
cs_trade_codes_from_census <- function(df, code_col, desc_col) {
  if (!nrow(df)) return(data.frame(hs6 = character(), description = character(), hs_versions = character()))
  yr <- as.integer(substr(df$time, 1, 4))
  x <- data.frame(hs6 = df[[code_col]], description = df[[desc_col]], yr = yr, stringsAsFactors = FALSE)
  x <- x[nchar(x$hs6) == 6, ]
  x <- x[order(x$hs6, -x$yr), ]
  out <- x[!duplicated(x$hs6), c("hs6", "description")]
  vers <- tapply(x$yr, x$hs6, function(y) { v <- cs_trade_hs_version(sort(unique(y))); paste(unique(v), collapse = ";") })
  out$hs_versions <- unname(vers[out$hs6])
  rownames(out) <- NULL
  out
}

# HS92 equivalents for codes that are not HS92 codes themselves and not in the electro-industrial
# dictionary. relationship: 'n:1' = new code is part of the HS92 code (HS92 is broader).
cs_trade_hs92_manual <- function() {
  m <- function(hs6, hs92, rel = "n:1") data.frame(hs6 = hs6, hs92_manual = hs92, rel_manual = rel, stringsAsFactors = FALSE)
  rbind(
    m(c("870340", "870350", "870360", "870370", "870380"), "870390", "n:1 (no HS92 equivalent; HS92 870390 'other' also holds non-electric vehicles; HS2017 hybrids may also have been reported under 8703.21-33 before 2017)"),
    m(c("870121", "870122", "870123", "870124", "870129"), "870120"),
    m(c("870220", "870230", "870240"), "870290"),
    m(c("870441", "870442", "870443"), "870421", "n:n (hybrid diesel trucks were under 870421-23 before HS2022)"),
    m(c("870451", "870452"), "870431", "n:n (hybrid SI trucks were under 870431-32 before HS2022)"),
    m("870460", "870490"),
    m(c("850760", "850750"), "850780"),
    m(c("850131", "850132", "850133", "850134"), "850131", "n:n (HS2022 added 850180 and 850171-72 carve-outs)"),
    m(c("854141", "854142", "854143", "854149"), "854140"),
    m("854151", "854150"),
    m(c("854231", "854232", "854233", "854239"), "854210", "n:n (HS96 split monolithic ICs 854210-854290 into 854221-854270 and later 854231-39)"),
    m(c("845611", "845612"), "845610"),
    m(c("845641", "845649", "845650"), "845699", "n:n (HS2017 split)"),
    m("847950", NA_character_, "no HS92 code: industrial robots were in 847989 (other machines) until HS2007")
  )
}

# Codes whose dictionary HS92 join is not used for the Atlas pull: the HS92 code is a residual heading in which the
# basket good cannot be found, so Atlas rows under it would describe something else. hs92_code is left empty.
cs_trade_hs92_not_used <- function() {
  data.frame(
    hs6 = c("854913", "854914", "854919", "285390"),
    note = c(rep("no usable HS92 equivalent: the electro-industrial dictionary joins 8549.13-19 to 382390 (n:n; residual chemical products), in which battery waste cannot be identified; Atlas not used", 3),
             "no usable HS92 equivalent: the electro-industrial dictionary joins 285390 to 285100 (n:n; other inorganic compounds, residual), in which pCAM cannot be identified; Atlas not used"),
    stringsAsFactors = FALSE)
}

# Build the basket table. `codes` = data.frame(hs6, description, hs_versions) enumerated from the source;
# `osi_master` = data/reference/energy_hs6_master.csv; `eid` = electro-industrial dictionary;
# `hs92_codes` = character vector of HS92 6-digit codes present in the Atlas. `activities` (optional) =
# data.frame(activity_id, hs6) from cs_trade_mapping_hs6: when given, an `activity_ids` column lists the
# activities naming each code plus the rule's own activity_ids (the auto basket is built without it).
cs_trade_build_basket <- function(codes, rules, osi_master, eid, hs92_codes, activities = NULL) {
  idx <- cs_trade_match_rules(codes$hs6, rules$prefix)
  b <- codes[!is.na(idx), , drop = FALSE]
  ri <- rules[idx[!is.na(idx)], ]
  b$product_group <- ri$product_group
  b$mapping_quality <- if ("specificity" %in% names(ri)) ri$specificity else ri$auto_specificity
  if (!is.null(activities)) {
    ra <- if ("activity_ids" %in% names(ri)) ri$activity_ids else rep(NA_character_, nrow(ri))
    b$activity_ids <- vapply(seq_len(nrow(b)), function(k) {
      a <- c(activities$activity_id[activities$hs6 == b$hs6[k]], if (!is.na(ra[k])) strsplit(ra[k], ";", fixed = TRUE)[[1]])
      a <- sort(unique(a[nzchar(a)]))
      if (length(a)) paste(a, collapse = ";") else NA_character_
    }, character(1))
  }
  b$rule_prefix <- ri$prefix
  b$rule_note <- ri$rule_note
  om <- osi_master[!as.logical(osi_master$excluded), , drop = FALSE]
  om$hs6 <- sprintf("%06s", as.character(om$hs6)); om$hs6 <- gsub(" ", "0", om$hs6)
  agg <- function(df, key, col) tapply(df[[col]], df[[key]], function(x) {
    x <- unique(x[!is.na(x) & nzchar(x)]); if (length(x)) paste(sort(x), collapse = ";") else NA_character_ })
  t1 <- agg(om, "hs6", "tech"); t2 <- agg(om, "hs6", "sub_sector")
  b$osi_in_basket <- b$hs6 %in% om$hs6
  b$osi_tech <- unname(t1[b$hs6]); b$osi_sub_sector <- unname(t2[b$hs6])
  eid$hs6 <- gsub(" ", "0", sprintf("%06s", as.character(eid$hs6)))
  e1 <- agg(eid, "hs6", "sector"); e2 <- agg(eid, "hs6", "segment")
  ej <- agg(eid, "hs6", "hs1992_join"); er <- agg(eid, "hs6", "hs1992_relationship")
  b$eid_sector <- unname(e1[b$hs6]); b$eid_segment <- unname(e2[b$hs6])
  man <- cs_trade_hs92_manual()
  b$hs92_code <- unname(ej[b$hs6]); b$hs92_relationship <- ifelse(is.na(b$hs92_code), NA, paste0(unname(er[b$hs6]), " (electro-industrial dictionary)"))
  same <- is.na(b$hs92_code) & b$hs6 %in% hs92_codes
  b$hs92_code[same] <- b$hs6[same]; b$hs92_relationship[same] <- "same code (assumed 1:1; content may have changed across revisions)"
  mi <- match(b$hs6, man$hs6); use <- !is.na(mi) & is.na(b$hs92_code)
  b$hs92_code[use] <- man$hs92_manual[mi[use]]; b$hs92_relationship[use] <- man$rel_manual[mi[use]]
  b$hs92_relationship[is.na(b$hs92_code) & is.na(b$hs92_relationship)] <- "no HS92 equivalent identified"
  nu <- cs_trade_hs92_not_used(); k <- match(b$hs6, nu$hs6)
  b$hs92_code[!is.na(k)] <- NA_character_; b$hs92_relationship[!is.na(k)] <- nu$note[k[!is.na(k)]]
  b <- b[order(b$hs6), c("hs6", "hs_versions", "description", "product_group", "mapping_quality",
                         if (!is.null(activities)) "activity_ids", "osi_in_basket",
                         "osi_tech", "osi_sub_sector", "eid_sector", "eid_segment", "hs92_code", "hs92_relationship",
                         "rule_prefix", "rule_note")]
  rownames(b) <- NULL
  b
}

# --- 2. Census international trade API ------------------------------------------------------------------

# Census API JSON (a character matrix whose first row is the header) -> data.frame. Repeated predicate
# columns (e.g. I_COMMODITY returned twice) are dropped.
cs_trade_parse_census <- function(mat) {
  if (is.null(mat) || length(mat) == 0) return(data.frame())
  if (is.null(dim(mat))) mat <- matrix(mat, nrow = 1)
  hdr <- mat[1, ]
  keep <- !duplicated(hdr)
  df <- as.data.frame(mat[-1, keep, drop = FALSE], stringsAsFactors = FALSE)
  names(df) <- hdr[keep]
  df
}

# Census CTY_CODE -> counterpart geo id using the curated concordance (census_code, iso3, geo_level).
cs_trade_map_partner <- function(cty_code, cty_map) {
  i <- match(cty_code, cty_map$census_code)
  geo <- cty_map$iso3[i]
  lvl <- cty_map$geo_level[i]
  unm <- is.na(geo)
  geo[unm] <- paste0("CENSUS-", cty_code[unm])
  lvl[unm] <- ifelse(grepl("^0", cty_code[unm]) | grepl("X", cty_code[unm]), "country_group", "country")
  data.frame(counterpart_geo_id = geo, partner_level = lvl, partner_mapped = !unm, stringsAsFactors = FALSE)
}

# Long table from parsed Census rows: one row per code x partner x year x variable.
# `code_col` is I_COMMODITY / E_COMMODITY / NAICS; `vars` the value variables to keep.
cs_trade_census_long <- function(df, code_col, vars, flow, cty_map) {
  if (!nrow(df)) return(data.frame())
  p <- cs_trade_map_partner(df$CTY_CODE, cty_map)
  out <- lapply(vars, function(v) data.frame(
    flow = flow, variable = v, code = df[[code_col]], comm_lvl = if ("COMM_LVL" %in% names(df)) df$COMM_LVL else NA_character_,
    cty_code = df$CTY_CODE, cty_name = df$CTY_NAME, p, year = substr(df$time, 1, 4), month = substr(df$time, 6, 7),
    value = suppressWarnings(as.numeric(df[[v]])), stringsAsFactors = FALSE))
  out <- do.call(rbind, out)
  out <- out[!is.na(out$code) & !is.na(out$year), ]
  # Several Census codes can map to one ISO3 (e.g. Gaza Strip and West Bank -> PSE): sum them.
  k <- paste(out$variable, out$code, out$counterpart_geo_id, out$year, sep = "\r")
  if (anyDuplicated(k)) {
    d <- k %in% k[duplicated(k)]
    s <- out[d, ]; ks <- k[d]
    agg <- s[!duplicated(ks), ]
    agg$value <- as.numeric(tapply(s$value, ks, function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE))[ks[!duplicated(ks)]])
    agg$cty_code <- as.character(tapply(s$cty_code, ks, paste, collapse = "+")[ks[!duplicated(ks)]])
    out <- rbind(out[!d, ], agg)
  }
  out
}

# Indicator id for a Census variable.
cs_trade_indicator_for <- function(prefix, variable) {
  m <- c(GEN_VAL_YR = "imports_general", CON_VAL_YR = "imports_consumption", ALL_VAL_YR = "exports_total")
  paste0(prefix, ".", unname(m[variable]))
}

# Observations from a Census long table.
cs_trade_census_obs <- function(long, prefix, source_id, system_version, endpoint, defaults) {
  if (!nrow(long)) return(cs_make_observations(data.frame(indicator_id = character(), geo_id = character(),
    period = character(), value = numeric(), unit = character()), defaults))
  d <- data.frame(
    indicator_id = cs_trade_indicator_for(prefix, long$variable), geo_id = "USA", geo_level = "country",
    classification_system = if (prefix == "trade_naics") "NAICS" else "HS",
    classification_version = system_version, classification_code = long$code,
    counterpart_geo_id = long$counterpart_geo_id, period = long$year, period_type = "annual",
    value = long$value, unit = "USD", price_basis = "nominal", source_id = source_id,
    source_series_id = paste0(endpoint, ":", long$variable, ":CTY_CODE=", long$cty_code, ":time=", long$year, "-", long$month),
    evidence_type = "observed",
    quality_flag = ifelse(long$month != "12" | !long$partner_mapped, "caution", "good"),
    quality_note = ifelse(long$month != "12", paste0("year-to-date through month ", long$month, " (partial year)"),
                  ifelse(!long$partner_mapped, paste0("Census partner code not mapped to ISO3: ", long$cty_name), NA_character_)),
    stringsAsFactors = FALSE)
  cs_make_observations(d, defaults)
}

# HS version in force for a US trade year (Harmonized Tariff Schedule / Schedule B).
cs_trade_hs_version <- function(year) {
  y <- as.integer(year)
  ifelse(y >= 2022, "HS2022", ifelse(y >= 2017, "HS2017", ifelse(y >= 2012, "HS2012", ifelse(y >= 2007, "HS2007", "HS2002"))))
}

# Retrieval vintages. A fetch may read raw files cached under an earlier vintage folder next to files downloaded
# today (fetch_trade.R --reuse-vintage); each observation then keeps the vintage of the raw file it comes from.
# Latest of a set of vintages (YYYY-MM-DD strings compare in date order); NA when none.
cs_trade_latest_vintage <- function(v) {
  v <- v[!is.na(v) & nzchar(v)]
  if (length(v)) max(v) else NA_character_
}

# Vintage of Census HS rows from the heading file their code came from. `flow` is 'imports', 'exports' or 'both'
# (derived rows using both files); `hv` = data.frame(flow, heading, vintage), one row per raw heading file read;
# basket-group codes take the latest vintage over the headings of the group's codes. `basket` is the auto basket
# (codes 'basket:<group>') or a list of baskets named by technology ('basket:<technology>:<group>' codes are looked
# up in that technology's basket).
cs_trade_hs_row_vintage <- function(code, flow, hv, basket) {
  baskets <- if (is.data.frame(basket)) list(auto = basket) else basket
  lut <- stats::setNames(hv$vintage, paste(hv$flow, hv$heading))
  heads_of <- function(cd) {
    if (!startsWith(cd, "basket:")) return(substr(cd, 1, 4))
    b <- baskets[[cs_trade_basket_tech(cd)]]
    unique(substr(b$hs6[b$product_group == sub("^.*:", "", cd)], 1, 4))
  }
  k <- paste(code, flow, sep = "\r")
  u <- !duplicated(k)
  v <- vapply(which(u), function(i) {
    fl <- if (flow[i] == "both") c("imports", "exports") else flow[i]
    hd <- heads_of(code[i])
    cs_trade_latest_vintage(unname(lut[paste(rep(fl, each = length(hd)), rep(hd, times = length(fl)))]))
  }, character(1))
  unname(v[match(k, k[u])])
}

# Append basket rows for codes not yet in the basket (existing rows are kept as they are); sorted by hs6.
cs_trade_extend_basket <- function(basket, rows) {
  add <- rows[!rows$hs6 %in% basket$hs6, names(basket), drop = FALSE]
  out <- rbind(basket, add)
  out <- out[order(out$hs6), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# --- 3. Derived indicators (Census HS and NAICS) -------------------------------------------------------

# Aggregate HS6 rows to basket product groups (sum within year; codes inside one year share one HS version).
# Codes are 'basket:<group>' (auto) or 'basket:<technology>:<group>' (cs_trade_basket_code).
cs_trade_group_sum <- function(long, basket, technology = "auto") {
  x <- long[long$code %in% basket$hs6 & !is.na(long$value), ]
  x$product_group <- basket$product_group[match(x$code, basket$hs6)]
  a <- stats::aggregate(value ~ flow + variable + product_group + counterpart_geo_id + partner_level + year, data = x, FUN = sum)
  a$code <- cs_trade_basket_code(a$product_group, technology)
  a
}

# Partner shares of the world total for the same flow/variable/code/year. `wide` = long table with
# counterpart_geo_id incl. 'WLD'. Returns code, year, partner, share (0-1).
cs_trade_partner_shares <- function(long, partners = c("CHN", "JPN", "KOR", "MEX", "CAN", "DEU", "EU27")) {
  k <- c("flow", "variable", "code", "year")
  w <- long[long$counterpart_geo_id == "WLD" & !is.na(long$value), c(k, "value")]
  names(w)[names(w) == "value"] <- "world"
  p <- long[long$counterpart_geo_id %in% partners & !is.na(long$value), c(k, "counterpart_geo_id", "value")]
  m <- merge(p, w, by = k)
  m <- m[m$world > 0, ]
  m$share <- m$value / m$world
  m[, c(k, "counterpart_geo_id", "share")]
}

# Herfindahl-Hirschman index of source-country concentration (0-1), country-level partners only.
cs_trade_hhi <- function(long) {
  x <- long[long$partner_level == "country" & !is.na(long$value) & long$value > 0, ]
  if (!nrow(x)) return(data.frame(flow = character(), variable = character(), code = character(), year = character(), hhi = numeric(), n_partners = integer()))
  key <- paste(x$flow, x$variable, x$code, x$year, sep = "\r")
  tot <- tapply(x$value, key, sum)
  s2 <- tapply(x$value, key, function(v) sum((v / sum(v))^2))
  n <- tapply(x$value, key, length)
  parts <- do.call(rbind, strsplit(names(s2), "\r", fixed = TRUE))
  data.frame(flow = parts[, 1], variable = parts[, 2], code = parts[, 3], year = parts[, 4],
             hhi = as.numeric(s2), n_partners = as.integer(n[names(s2)]), stringsAsFactors = FALSE)
}

# Year-on-year growth (fraction) of the world-total value per flow/variable/code. Requires consecutive years.
cs_trade_growth <- function(long) {
  w <- long[long$counterpart_geo_id == "WLD" & !is.na(long$value), c("flow", "variable", "code", "year", "value")]
  w$y <- as.integer(w$year)
  prev <- w; prev$y <- prev$y + 1L; names(prev)[names(prev) == "value"] <- "prev"
  m <- merge(w, prev[, c("flow", "variable", "code", "y", "prev")], by = c("flow", "variable", "code", "y"))
  m <- m[m$prev > 0, ]
  m$growth <- m$value / m$prev - 1
  m[, c("flow", "variable", "code", "year", "growth")]
}

# Trade balance = exports (ALL_VAL_YR) - general imports (GEN_VAL_YR), per code x partner x year. Missing
# side treated as absent (no row) rather than zero unless the other side exists in the same year for the
# same code and partner set, in which case the absent side is 0 (the Census API omits zero cells).
cs_trade_balance <- function(imports, exports, partners = c("WLD", "CHN", "JPN", "KOR", "MEX", "CAN", "DEU", "EU27")) {
  k <- c("code", "counterpart_geo_id", "year")
  i <- imports[imports$variable == "GEN_VAL_YR" & imports$counterpart_geo_id %in% partners, c(k, "value")]
  e <- exports[exports$variable == "ALL_VAL_YR" & exports$counterpart_geo_id %in% partners, c(k, "value")]
  names(i)[4] <- "imp"; names(e)[4] <- "exp"
  i$has_i <- TRUE; e$has_e <- TRUE
  m <- merge(i, e, by = k, all = TRUE)
  # Only an absent row is a zero (the API omits zero cells); a row present with NA value stays NA.
  m$imp[is.na(m$has_i)] <- 0; m$exp[is.na(m$has_e)] <- 0
  m$has_i <- NULL; m$has_e <- NULL
  m$balance <- m$exp - m$imp
  m
}

# Unit values from HS10 rows: value / quantity, summed to HS6 over lines with the given quantity unit.
cs_trade_unit_values <- function(df, code_col, val_col, qty_col, unit = "NO") {
  x <- df[df$UNIT_QY1 == unit, ]
  if (!nrow(x)) return(data.frame())
  x$hs6 <- substr(x[[code_col]], 1, 6)
  x$v <- suppressWarnings(as.numeric(x[[val_col]])); x$q <- suppressWarnings(as.numeric(x[[qty_col]]))
  a <- stats::aggregate(cbind(v, q) ~ hs6 + CTY_CODE + time, data = x, FUN = sum)
  a <- a[a$q > 0, ]
  a$unit_value <- a$v / a$q
  a
}

# --- 4. Atlas HS92 (Growth Lab) ----------------------------------------------------------------------

# One chunk of the Atlas country-product-year file -> list(totals = country x year export/import sums over
# all products, basket = rows for basket HS92 codes).
cs_trade_atlas_chunk <- function(chunk, hs92_codes) {
  chunk <- as.data.frame(chunk)
  tot <- stats::aggregate(cbind(export_value, import_value) ~ country_iso3_code + year, data = chunk,
                         FUN = function(v) sum(v, na.rm = TRUE), na.action = stats::na.pass)
  b <- chunk[chunk$product_hs92_code %in% hs92_codes, c("country_iso3_code", "product_hs92_code", "year", "export_value", "import_value", "global_market_share")]
  list(totals = tot, basket = b)
}

# World market share and Balassa RCA for country x product x year.
#   share = x_cpy / sum_c x_cpy;  RCA = (x_cpy / X_cy) / (W_py / W_y), X and W over all products.
cs_trade_atlas_rca <- function(basket, totals, product_col = "product_hs92_code") {
  b <- basket
  wp <- stats::aggregate(b$export_value, by = list(p = b[[product_col]], year = b$year), FUN = sum, na.rm = TRUE)
  names(wp)[3] <- "world_product"
  ct <- stats::aggregate(totals$export_value, by = list(country_iso3_code = totals$country_iso3_code, year = totals$year), FUN = sum, na.rm = TRUE)
  names(ct)[3] <- "country_total"
  wt <- stats::aggregate(ct$country_total, by = list(year = ct$year), FUN = sum); names(wt)[2] <- "world_total"
  b$p <- b[[product_col]]
  b <- merge(b, wp, by = c("p", "year"))
  b <- merge(b, ct, by = c("country_iso3_code", "year"))
  b <- merge(b, wt, by = "year")
  b$world_share <- ifelse(b$world_product > 0, b$export_value / b$world_product, NA_real_)
  b$rca <- ifelse(b$country_total > 0 & b$world_product > 0, (b$export_value / b$country_total) / (b$world_product / b$world_total), NA_real_)
  b$p <- NULL
  b
}

# Aggregate Atlas basket rows to product groups. Each HS92 code is counted once per group
# (`hs92_group` = data.frame(hs92_code, product_group), unique hs92_code).
cs_trade_atlas_groups <- function(basket, hs92_group) {
  b <- basket
  b$product_group <- hs92_group$product_group[match(b$product_hs92_code, hs92_group$hs92_code)]
  b <- b[!is.na(b$product_group), ]
  stats::aggregate(cbind(export_value, import_value) ~ country_iso3_code + product_group + year, data = b, FUN = sum)
}

# One product group per HS92 code: the group of the basket row with the same code, else the first by hs6.
cs_trade_hs92_groups <- function(basket) {
  b <- basket[!is.na(basket$hs92_code), ]
  b$same <- b$hs6 == b$hs92_code
  b <- b[order(b$hs92_code, !b$same, b$hs6), ]
  b <- b[!duplicated(b$hs92_code), ]
  data.frame(hs92_code = b$hs92_code, product_group = b$product_group, stringsAsFactors = FALSE)
}

# Re-aggregate unit values to mapped partners (several Census codes can share one ISO3, e.g. PSE):
# value and quantity are summed before dividing. `uv` from cs_trade_unit_values (+ flow), `partner` the
# matching counterpart_geo_id vector.
cs_trade_unit_values_partner <- function(uv, partner) {
  x <- data.frame(flow = uv$flow, hs6 = uv$hs6, counterpart_geo_id = partner, year = substr(uv$time, 1, 4),
                  v = as.numeric(uv$v), q = as.numeric(uv$q), stringsAsFactors = FALSE)
  a <- stats::aggregate(cbind(v, q) ~ flow + hs6 + counterpart_geo_id + year, data = x, FUN = sum)
  a <- a[a$q > 0, ]
  a$unit_value <- a$v / a$q
  a
}

# NAICS version of the Census trade NAICS-based codes in a year (observed in the API: NAICS 2022 codes
# such as 336110 and 335910 appear from 2023; 2017-based codes run 2017-2022).
cs_trade_naics_version <- function(year) {
  y <- as.integer(year)
  ifelse(y >= 2023, "NAICS2022", ifelse(y >= 2017, "NAICS2017", "NAICS2012"))
}

# Successor codes for module industries whose NAICS code changed in the Census trade data, plus the
# 5-digit parents that run unchanged across the break (use these for continuous series).
cs_trade_naics_successors <- function() {
  data.frame(
    naics_module = c("336111", "336112", "335911", "333249"),
    successor = c("336110", "336110", "335910", "333248"),
    continuous_parent = c("33611", "33611", "33591", "33324"),
    note = c("NAICS 2022 merged automobile (336111) and light truck/utility vehicle (336112) manufacturing into 336110",
             "NAICS 2022 merged automobile (336111) and light truck/utility vehicle (336112) manufacturing into 336110",
             "NAICS 2022 merged storage battery (335911) and primary battery (335912) manufacturing into 335910",
             "NAICS 2022 merged other industrial machinery (333249) with printing machinery (333244) into 333248"),
    stringsAsFactors = FALSE)
}
