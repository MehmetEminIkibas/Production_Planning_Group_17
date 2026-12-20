# Production Planning Group 17

## Assignment 4 – Facility Layout and Facility Location

The Shiny application now includes two additional menu modules:

### Facility Layout
- **From-to chart:** enter trips and distance matrices; the app calculates the element-wise cost matrix, row/column totals, total cost, and highlights the largest cost cell(s).
- **Assignment model:** assigns machines to locations using the Hungarian algorithm. Enter `M` for a forbidden machine-location pair. Dummy machines are added automatically when there are more locations than machines.
- **Pairwise exchange (CRAFT idea):** evaluates every two-department centroid swap in each iteration, applies the best improving swap, and stops when no exchange reduces total flow-distance cost.

### Facility Location
- **Weighted factor rating:** calculates normalized weighted scores and ranks candidate sites.
- **Break-even analysis:** plots each site's fixed-plus-variable total cost line, reports pairwise crossover volumes, and identifies the cheapest site at the selected production volume.
- **Load-distance and centre of gravity:** compares candidate sites using rectilinear or Euclidean distance and calculates the load-weighted centre of gravity.
- **Single new facility:** solves the rectilinear minisum problem with weighted medians (including sorted coordinates and cumulative weights), and the Euclidean minisum problem with Weiszfeld iterations initialized at the centre of gravity.

## Running the application

1. Open the project folder in RStudio.
2. Install the required packages if they are not already installed:
   `install.packages(c("shiny", "readxl"))`
3. Run `app.R` (or execute `shiny::runApp()` from the project directory).

The new facility modules use base R calculations and do not require additional packages.

## Input format

- Matrices: one row per line; separate values with commas, semicolons, tabs, or spaces.
- Names: comma-separated.
- Assignment costs: use numeric values for allowed pairs and `M` for forbidden pairs.
- Point records: one record per line, comma-separated, following the field order shown beside each input.

## Group members

- Mehmet Emin İkibaş
- Fatih Baha Boz
- Koray Örnek
- Yusuf Yıldırım
