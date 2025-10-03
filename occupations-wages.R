library(here)
library(data.table)
library(magrittr)
library(reldist)


# Inflation adjustment for examples
dt_pce <- fread(here('data-in','PCECTPI_NBD20230101.csv')) %>%
  .[,
    .(YEAR = year(observation_date),
      adj = 100 / PCECTPI_NBD20230101)] %>%
  .[!is.na(adj)]


# csv file with selected occupation titles and education categories
dt_occ <- fread(here('data-in','occupation_info.csv'))

# Get IPUMS-USA extract for 1980, 2000 and 2023 with the listed variables
dt_acs <- fread(here('data-in','usa_00307.csv.gz')) %>%
  .[,
    .(YEAR,
      PERWT,
      EMPSTAT,
      WKSWORK2,
      UHRSWORK,
      HRSWORK2,
      INCWAGE,
      OCC1950,
      OCC1990,
      OCC2010)]


# selected occupations are hardcoded below, attempting to use whatever harmonized
# IPUMS schema reflects the most stable definition.
dt_acs[, occ := '']

# =============================================================================
# OCC1950 Classifications (ordered by code)
# =============================================================================
dt_acs[OCC1950 == 0, occ := 'Accountant']
dt_acs[OCC1950 == 2, occ := 'Airplane Pilot']
dt_acs[OCC1950 == 3, occ := 'Architect']
dt_acs[OCC1950 == 6, occ := 'Author']
dt_acs[OCC1950 == 7, occ := 'Chemist']
dt_acs[OCC1950 == 32, occ := 'Dentist']
dt_acs[OCC1950 == 42, occ := 'Chemical Engineer']
dt_acs[OCC1950 == 44, occ := 'Electrical Engineer']
dt_acs[OCC1950 == 46, occ := 'Mechanical Engineer']
dt_acs[OCC1950 == 55, occ := 'Lawyer']
dt_acs[OCC1950 == 56, occ := 'Librarian']
dt_acs[OCC1950 == 57, occ := 'Musician']
dt_acs[OCC1950 == 58, occ := 'Registered Nurse']
dt_acs[OCC1950 == 73, occ := 'Pharmacist']
dt_acs[OCC1950 == 79, occ := 'Social Worker']
dt_acs[OCC1950 == 81, occ := 'Economist']
dt_acs[OCC1950 == 82, occ := 'Psychologist']
dt_acs[OCC1950 == 98, occ := 'Veterinarian']
dt_acs[OCC1950 == 200, occ := 'Buyer']
dt_acs[OCC1950 == 400, occ := 'Advertising Agent']
dt_acs[OCC1950 == 450, occ := 'Insurance Agent']
dt_acs[OCC1950 == 470, occ := 'Real Estate Agent']
dt_acs[OCC1950 == 510, occ := 'Carpenter']
dt_acs[OCC1950 == 515, occ := 'Electrician']
dt_acs[OCC1950 == 523, occ := 'Tool and Die Maker']
dt_acs[OCC1950 %in% c(513,522), occ := 'Operating Engineer']
dt_acs[OCC1950 == 544, occ := 'Machinist']
dt_acs[OCC1950 == 564, occ := 'Painter']
dt_acs[OCC1950 == 574, occ := 'Plumber']
dt_acs[OCC1950 == 581, occ := 'Roofer']
dt_acs[OCC1950 == 625, occ := 'Bus Driver']
dt_acs[OCC1950 == 682, occ := 'Taxi Driver']
dt_acs[OCC1950 == 683, occ := 'Truck Driver']
dt_acs[OCC1950 == 685, occ := 'Welder']
dt_acs[OCC1950 == 750, occ := 'Bartender']
dt_acs[OCC1950 == 754, occ := 'Cook']
dt_acs[OCC1950 == 770, occ := 'Janitor']
dt_acs[OCC1950 == 773, occ := 'Police Officer']
dt_acs[OCC1950 == 784, occ := 'Server']
dt_acs[OCC1950 == 888, occ := 'Packer']

# =============================================================================
# OCC1990 Classifications (ordered by code)
# =============================================================================
dt_acs[OCC1990 == 13, occ := 'Marketing Manager']
dt_acs[OCC1990 == 98, occ := 'Respiratory Therapist']
dt_acs[OCC1990 == 99, occ := 'Occupational Therapist']
dt_acs[OCC1990 == 103, occ := 'Physical Therapist']
dt_acs[OCC1990 == 156, occ := 'Primary School Teacher']
dt_acs[OCC1990 == 157, occ := 'High School Teacher']
dt_acs[OCC1990 == 158, occ := 'Special Education Teacher']
dt_acs[OCC1990 == 203, occ := 'Clinical Lab Technician']
dt_acs[OCC1990 == 204, occ := 'Dental Hygienist']
dt_acs[OCC1990 == 206, occ := 'Radiologic Technologist']
dt_acs[OCC1990 == 207, occ := 'Licensed Practical Nurse']
dt_acs[OCC1990 == 229, occ := 'Software Developer']
dt_acs[OCC1990 == 275, occ := 'Retail Sales Clerk']
dt_acs[OCC1990 == 379, occ := 'Office Clerk']
dt_acs[OCC1990 == 417, occ := 'Firefighter']
dt_acs[OCC1990 == 434, occ := 'HVAC Mechanic']
dt_acs[OCC1990 == 444, occ := 'Food Prep Worker']
dt_acs[OCC1990 == 458, occ := 'Hairdresser']
dt_acs[OCC1990 == 468, occ := 'Child Care Worker']
dt_acs[OCC1990 == 505, occ := 'Auto Mechanic']
dt_acs[OCC1990 == 507, occ := 'Bus and Truck Mechanic']
dt_acs[OCC1990 == 508, occ := 'Aircraft Mechanic']
dt_acs[OCC1990 == 516, occ := 'Heavy Equipment Mechanic']
dt_acs[OCC1990 == 518, occ := 'Industrial Machinery Repairer']
dt_acs[OCC1990 == 527, occ := 'Cable Technician']
dt_acs[OCC1990 == 577, occ := 'Electrical Lineworker']

# =============================================================================
# OCC2010 Classifications (ordered by code)
# =============================================================================
dt_acs[OCC2010 == 205, occ := 'Farmer']
dt_acs[OCC2010 == 230, occ := 'School Principal']
dt_acs[OCC2010 == 630, occ := 'Human Resources Specialist']
dt_acs[OCC2010 == 710, occ := 'Management Analyst']
dt_acs[OCC2010 == 710, occ := 'Market Research Analyst']
dt_acs[OCC2010 == 1030, occ := 'Web Developer']
dt_acs[OCC2010 == 1050, occ := 'Computer Support Specialist']
dt_acs[OCC2010 == 1060, occ := 'Database Administrator']
dt_acs[OCC2010 == 1105, occ := 'Computer Network Administrator']
dt_acs[OCC2010 == 1229, occ := 'Operations Research Analyst']
dt_acs[OCC2010 == 1650, occ := 'Medical Scientist']
dt_acs[OCC2010 == 2200, occ := 'College Professor']
dt_acs[OCC2010 == 2825, occ := 'Public Relations Specialist']
dt_acs[OCC2010 == 2900, occ := 'Sound Engineering Technician']
dt_acs[OCC2010 == 2910, occ := 'Photographer']
dt_acs[OCC2010 == 3040, occ := 'Optometrist']
dt_acs[OCC2010 == 3060, occ := 'Physician']
dt_acs[OCC2010 == 3230, occ := 'Speech Therapist']
dt_acs[OCC2010 == 3400, occ := 'Emergency Medical Technician']
dt_acs[OCC2010 == 3630, occ := 'Massage Therapist']
dt_acs[OCC2010 == 3640, occ := 'Dental Assistant']
dt_acs[OCC2010 == 3645, occ := 'Medical Assistant']
dt_acs[OCC2010 == 3800, occ := 'Correctional Officer']
dt_acs[OCC2010 == 3930, occ := 'Security Guard']
dt_acs[OCC2010 == 4000, occ := 'Chef']
dt_acs[OCC2010 == 4610, occ := 'Personal Care Aide']
dt_acs[OCC2010 == 5550, occ := 'Mail Carrier']
dt_acs[OCC2010 == 5700, occ := 'Administrative Assistant']
dt_acs[OCC2010 == 6220, occ := 'Mason']
dt_acs[OCC2010 == 6260, occ := 'Construction Laborer']
dt_acs[OCC2010 == 6520, occ := 'Sheet Metal Worker']
dt_acs[OCC2010 == 7340, occ := 'Building Maintenance Technician']
dt_acs[OCC2010 == 7750, occ := 'Assembler']
dt_acs[OCC2010 == 7810, occ := 'Meat Cutter']
dt_acs[OCC2010 == 7900, occ := 'CNC Programmer']
dt_acs[OCC2010 == 8500, occ := 'Cabinetmaker']
dt_acs[OCC2010 == 8740, occ := 'Quality Technician']
dt_acs[OCC2010 == 9600, occ := 'Forklift Operator']
dt_acs[OCC2010 == 9620, occ := 'Warehouse Worker']

# Limit to full-time year-round workers
dt_acs <- dt_acs %>%
  .[EMPSTAT == 1
    & WKSWORK2 == 6
    & (UHRSWORK %in% 40:99 | (is.na(UHRSWORK) & HRSWORK2 %in% 5:8))
    & !is.na(INCWAGE) & INCWAGE > 0 & INCWAGE < 999998]

# Overall median wage
dt_acs.1 <- dt_acs %>%
  .[occ != '',
    .(medwag = wtd.quantile(INCWAGE, q = 0.5, na.rm = TRUE, weight = PERWT)),
    .(YEAR,
      occ)]

# Median wage by occupation
dt_acs.sum <- dt_acs %>%
  .[,
    .(occ = 'All',
      medwag = wtd.quantile(INCWAGE, q = 0.5, na.rm = TRUE, weight = PERWT)),
    .(YEAR)] %>%
  rbind(dt_acs.1) %>%
  dt_occ[., on = 'occ'] %>%
  dt_pce[., on = 'YEAR'] %>%
  .[, medwag := medwag * adj]

# Reshape for chart
dt_occ.chg <- dt_acs.sum %>%
  dcast(YEAR ~ occ, value.var = 'medwag') %>%
  melt(id.var = c('YEAR', 'All'), variable.name = 'occ', value.name = 'medwag') %>%
  .[, diff := round(medwag / All, 3)] %>%
  dt_occ[., on = 'occ'] %>%
  .[!is.na(diff)] %>%
  dcast(occ + education_level + sort ~ YEAR, value.var = 'diff')

fwrite(dt_occ.chg, here('data-out','occ_change.csv'))

