#!/usr/bin/env bash
# Download the public St. Croix fishery and survey documents/data used by the data-raw builders.
# Run from the repository root. Raw files are not committed (size); parsed CSVs are.
set -e
UA="Mozilla/5.0"
P=Projects/StCroix_Trap/data-raw
mkdir -p $P/sedar/pdf $P/ncrmp/raw $P/ncrmp/raw_benthic
dl(){ curl -sL -A "$UA" --max-time 600 -o "$1" "$2"; echo "$1"; }
# SEDAR / SEFSC / NOAA documents
dl $P/sedar/pdf/s80_wp10_landings.pdf "https://sedarweb.org/documents/sedar-80-wp-10-commercial-fishery-landings-of-queen-triggerfish-balistes-vetula-in-the-united-states-caribbean-1983-2019-draft/"
dl $P/sedar/pdf/s80_rd17_expansion.pdf "https://sedarweb.org/documents/sedar-80-rd17-preliminary-estimation-of-reported-landings-expansion-factors-and-expanded-landings-for-the-commercial-fisheries-of-the-united-states-virgin-islands/"
dl $P/sedar/pdf/s80_wp08_rvc.pdf "https://sedarweb.org/documents/sedar-80-wp-08-fishery-independent-reef-fish-visual-survey-population-density-and-length-composition-for-queen-triggerfish-in-the-u-s-caribbean/"
dl $P/sedar/pdf/s80_wp06_tip_stx.pdf "https://sedarweb.org/documents/sedar-80-wp-06-queen-triggerfish-balistes-vetula-commercial-trip-interview-program-length-compositions-st-croix/"
dl $P/sedar/pdf/s80_wp11_closures.pdf "https://sedarweb.org/documents/sedar-80-wp-11-summary-of-closure-management-actions-for-the-reef-fish-fishery-of-puerto-rico-and-the-u-s-virgin-islands-as-documented-within-the-management-history-database/"
dl $P/sedar/pdf/stx_qtf_sar_2024.pdf "https://www.caribbeanfmc.com/images/General%20Archive/SSC/2024-apr/STX-QTF-2019_SAR-20240403.pdf"
dl $P/sedar/pdf/s91_rd20_s57_update_stx.pdf "https://sedarweb.org/documents/sedar-91-rd20-sedar-57-stock-assessment-update-st-croix-caribbean-spiny-lobster/"
dl $P/sedar/pdf/s91_dw09_lobster_landings_stx.pdf "https://sedarweb.org/documents/sedar-91-dw-09-commercial-landings-of-caribbean-spiny-lobster-in-stx/"
dl $P/sedar/pdf/acl_stx_fmp.html "https://www.fisheries.noaa.gov/southeast/commercial-fishing/annual-catch-limit-monitoring-under-st-croix-fishery-management-plan"
dl $P/sedar/pdf/acl_hist_reef.html "https://www.fisheries.noaa.gov/southeast/commercial-fishing/historical-annual-catch-limit-monitoring-under-reef-fish-fishery"
dl $P/sedar/pdf/acl_hist_conch.html "https://www.fisheries.noaa.gov/southeast/sustainable-fisheries/historical-annual-catch-limit-monitoring-under-queen-conch-fishery"
for f in s80_wp10_landings s80_rd17_expansion stx_qtf_sar_2024 s91_rd20_s57_update_stx s91_dw09_lobster_landings_stx; do pdftotext -layout $P/sedar/pdf/$f.pdf $P/sedar/pdf/$f.txt; done
mv $P/sedar/pdf/s91_dw09_lobster_landings_stx.txt $P/sedar/pdf/s91_dw09.txt
# NCRMP St. Croix fish (NCEI 0224406, 0176080, 0216069, 0270582) and benthic (0176081, 0215460, 0270849)
B=https://www.ncei.noaa.gov/data/oceans/archive
# fish file URLs as listed by the NCEI archive crawl (data-raw/ncrmp/file_list.txt)
for u in $(grep -E "AnalysisReady|NTOT" $P/ncrmp/file_list.txt | grep -v "USVI2013"); do dl $P/ncrmp/raw/$(basename $u) $u; done
for u in \
 arc0125/0176081/2.2/data/0-data/NCRMP_USVI2017_Benthic_ArchiveDataPackage/NCRMP_USVI2017_Benthic_ArchiveDataPackage/Data/Benthics/NCRMP_USVI2017_Benthic_Data01_BenthicCover.csv \
 arc0125/0176081/2.2/data/0-data/NCRMP_USVI2017_Benthic_ArchiveDataPackage/NCRMP_USVI2017_Benthic_ArchiveDataPackage/Data/Benthics/NCRMP_USVI2017_Benthic_Data04_NTOT.csv \
 arc0158/0215460/3.3/data/0-data/NCRMP_USVI_2019_Benthics/NCRMP_USVI_2019_Benthics/Data/NCRMP_USVI2019_Benthic_Data01_BenthicCover.csv \
 arc0158/0215460/3.3/data/0-data/NCRMP_USVI_2019_Benthics/NCRMP_USVI_2019_Benthics/Data/NCRMP_USVI2019_Benthic_Data04_NTOT.csv \
 arc0209/0270849/1.1/data/0-data/NCRMP_USVI_2021_Benthics/Data_Sets/NCRMP_USVI2021_Benthic_Data01_BenthicCover.csv \
 arc0209/0270849/1.1/data/0-data/NCRMP_USVI_2021_Benthics/Data_Sets/NCRMP_USVI2021_Benthic_Data04_NTOT.csv; do
  dl $P/ncrmp/raw_benthic/$(basename $u) $B/$u; done
