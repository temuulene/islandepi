# Test fixtures

## `bc-lha-population.csv`

Rows copied unchanged from the BC Stats local health area population resource
that `islh_bc_population("lha")` downloads (catalogue record
`86839277-986a-4a29-9f70-fa9b1166f6cb`, resource
`d4bbb2a0-aff7-403f-b52a-a634d05ee70f`, last modified 20 May 2026), retrieved
4 October 2026.

It keeps every column and the rows for Island Health's 14 local health areas,
one local health area elsewhere in BC (111) and the BC total (0), for 2025
(estimates) and 2026 (projections), and for female, male and total sex. The
tests use it to check the adapter against the catalogue's current schema
without a network request.

The data are published under the Open Government Licence - British Columbia.

To refresh it, download the resource again and keep the same rows. The live
check in `.github/workflows/bc-catalogue.yaml` reports when the schema
changes.

## `bc-deaths-2007-2009.csv`

British Columbia deaths and person-years by sex and age, summed over 2007 to
2009. The life expectancy tests compare results with Statistics Canada's
published figures for the same years.

- `age_from` is the first age of each band: under 1, 1 to 4, five-year bands,
  and 90 and over.
- `deaths` are from Statistics Canada, *Deaths*, catalogue 84F0211X, tables
  4-2 and 4-3, for 2007, 2008 and 2009. Deaths with an unknown age (4 in
  2008) are left out.
- `population` is from Statistics Canada, *Annual Demographic Estimates:
  Canada, Provinces and Territories*, 2010, catalogue 91-215-X, table 2.1-11,
  population on 1 July. That table groups ages 0 to 4, so the under-1
  population is the number of live births (43,649, 44,276 and 44,993; *Births*,
  catalogue 84F0210X), split by sex as in 2008, and ages 1 to 4 are the rest.
- The published life expectancies are from *Deaths* 2009, table 8, for
  2007/2009.

The data are published under the Statistics Canada Open Licence.
