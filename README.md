# XML-Native-Species-Occupancy-Structure-Repair-Validation
# XML Native Species Occupancy — Structure Repair & Validation

Repairs malformed `NativeSpecies_Occupancy.xml` files and validates species counts against a known-good reference.

---

## Repo structure

```
├── data/
│   ├── NativeSpecies_Occupancy.xml          # Reference file — must be well-formed
│   └── wrong_mod_NativeSpecies_Occupancy.xml  # File to repair
├── output/
│   └── fixed_NativeSpecies_Occupancy.xml    # Created by the script (git-ignored)
├── 2026.02.16_XML_native_species_validation.R
├── .gitignore
└── README.md
```

---

## What it does

**`repair_xml()`** — fixes structural XML errors caused by manual editing:
- Missing opening tag (e.g. `<Regions>` deleted but `</Regions>` remains)
- Missing closing tag (e.g. `</Regions>` deleted but `<Regions>` remains)
- Unclosed tags at end of file

The expected structure per species is:
```xml
<Species name="Alder" code="AR">
    <Regions>
        <Region code="1"/>
        ...
    </Regions>
</Species>
```

The script **only repairs tag structure** — it does not add back species that were fully deleted. Original indentation and formatting are preserved.

**`compare_species()`** — counts and diffs Trees and Shrubs between two files, reporting any species present in one but not the other. Works on malformed XML too.

---

## Requirements

R with the `xml2` package:
```r
install.packages("xml2")
```

---

## Usage

Update the three file paths at the bottom of `xml_repair_and_compare.R` to match your files, then run:

```r
source("xml_repair_and_compare.R")
```

Example output:

```
=== XML Repair ===

Applying fixes...
  [FIX] Line 19: inserted <Regions> (missing opener)

SUCCESS — written to: output/fixed_NativeSpecies_Occupancy.xml

==================================================================
                      NativeSpecies_Occupancy.xml   wrong_mod_...
==================================================================
Trees                                          47             40
Shrubs                                         14             13
------------------------------------------------------------------
TOTAL                                          61             53
==================================================================

── TREES
  Missing from wrong_mod_... (7):
    - Alder                          [AR]
    - Box                            [BOX]
    ...
```

If the file is already well-formed:
```
File already well-formed — nothing to do.
```

---


```
output/
.Rhistory
.RData
```
