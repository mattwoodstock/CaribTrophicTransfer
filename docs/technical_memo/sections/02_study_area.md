# Study area and fishery

## The St. Thomas/St. John shelf

St. Thomas (18.34° N, 64.93° W) and St. John lie at the eastern end of the Puerto Rico–Virgin Islands platform, a broad shallow shelf shared with Puerto Rico and the British Virgin Islands. Unlike St. Croix, the two islands are not isolated: the shelf continues west to Puerto Rico and east into BVI waters. Landings, the SEDAR assessments, the NCRMP surveys and the Fishery Management Plan all report **St. Thomas and St. John together** as one district, so the case study models the St. Thomas/St. John (STT/STJ) district. "St. Thomas trap fishery" in this memorandum means the trap fishery of that district.

The model domain is bounded by 65.10–64.62° W and 18.15–18.45° N. It takes in:
* the north and south shelves of St. Thomas and St. John;
* the Hind Bank Marine Conservation District (MCD) and Grammanik Bank on the shelf edge south of St. Thomas;
* the Virgin Islands Coral Reef National Monument and the Virgin Islands National Park (St. John);
* the St. Thomas East End Reserves (STEER).

East of about 64.70° W the box includes some British Virgin Islands waters, which the depth-band areas below include.

**Benthic habitats** come from the NOAA NCCOS 2002 benthic habitat map of the U.S. Virgin Islands, acquired through its ArcGIS REST service and aggregated into model habitats (Section 8):
* coral reef (≈29 km²);
* colonized pavement and other colonized hard bottom (≈35 km²);
* seagrass (≈24 km²);
* macroalgae (≈64 km²);
* sand and mud (≈12 km²);
* mangrove (≈0.8 km²).

The NCCOS map covers the nearshore shelf only. The **deeper shelf** is derived from ETOPO 2022 bathymetry as the 30–100 m band (≈788 km², median depth 42 m), with light-limited production computed from satellite water clarity and surface irradiance (Section 4). The 0–30 m band covers ≈456 km², much more than the 165 km² the NCCOS map classifies, so mapped shallow habitat is a lower bound.

**The pelagic domain** is set to 1,500 km² (shelf plus buffer). This value is a placeholder carried over from the earlier configuration and should be replaced with a GIS measure of the fished pelagic zone.

## Ecosystem change since 1983

The St. Thomas/St. John reef ecosystem changed profoundly over the modelled period:
* **Coral cover** declined after white-band disease, the 2005 bleaching event, hurricanes and, since 2019, stony coral tissue loss disease (SCTLD, first detected in the USVI off St. Thomas in January 2019). NCRMP stratified cover fell from 7.0% (2017) to 6.2% (2019) and 4.8% (2021).
* **Hurricanes**: Irma and Maria (2017) were the strongest storms of the record, followed by Hugo (1989) and Marilyn (1995), whose eye crossed St. Thomas.
* **Sea-surface temperature** has risen by about 1–1.5 °C. Degree heating weeks reached record values in 2023–2024.
* **Lionfish** (*Pterois volitans/miles*) were first recorded in the U.S. Virgin Islands in 2008–2009 (Schofield 2010). NCRMP counts on St. Thomas/St. John peaked in 2017.
* **Pelagic *Sargassum*** inundations began in 2011 with the formation of the Great Atlantic *Sargassum* Belt (Gower et al. 2013; Wang et al. 2019).

These changes alter primary production, habitat quality and the survival of reef-associated fishes. They are represented as model forcing (Section 6).

## The trap fishery

The St. Thomas/St. John commercial fishery is small-scale and dominated by traps. In 2000–2019 fish and lobster traps took most of the reported landings (SEDAR80-WP-10). Diving and hook-and-line (bottom handline, rod and reel, and troll for pelagics) make up the rest. Spiny lobster is now the largest single landing (about 118,000 lb a year in 2022–2024), followed by the grouper complex, queen triggerfish, yellowtail snapper and jacks.

Traps are non-selective and catch, among others:
* spiny lobster;
* queen triggerfish;
* parrotfishes;
* surgeonfishes;
* grunts;
* snappers;
* groupers;
* angelfishes;
* hogfish;
* porgies;
* squirrelfishes and boxfishes (landed but outside the FMP).

Hurricanes repeatedly destroyed large numbers of traps. Even in ordinary years about 650 of roughly 6,500 St. Thomas/St. John traps (10%) are lost (Clark et al. 2012). Derelict traps continue to catch fish (Renchen et al. 2010; Arthur et al. 2014).

Management measures relevant to the trap fishery:
* complex-level ACLs under the St. Thomas and St. John FMP;
* prohibited stocks in federal waters: queen conch, Nassau grouper, goliath grouper and the large parrotfishes (Parrotfish 1: midnight, blue and rainbow parrotfish);
* minimum sizes (e.g., spiny lobster carapace length);
* the Hind Bank MCD (41 km², no take since 1999) and the seasonal Grammanik Bank closure;
* no-take areas within the VI Coral Reef National Monument and parts of STEER.

## Assessed stocks used as anchors

* **Caribbean spiny lobster** (*Panulirus argus*), St. Thomas/St. John: MSY proxy at SPR30% of 58.93 t (129,918 lb whole weight), SEDAR 91 STT/STJ SAR (2025) Table 8.4; current ACL 133,207 lb. This is the only equilibrium yield anchor in the calibration.
* **Queen triggerfish** (*Balistes vetula*), St. Thomas/St. John: OFL 283,918 lb (2024) and 193,378 lb (2025) from the STT/STJ QT SAR (SEFSC 2024) Table 10; ABC 97,809 lb; ACL 92,919 lb. The projected OFLs decline to 148,223 lb by 2027, so they are not an equilibrium yield and are used for comparison only. The SAR's standardized NCRMP index (2002–2019) enters the calibration as a trend.

NCRMP reef-fish surveys (2013–2021) anchor the biomass of 12 trap groups. Published ACLs for the other complexes are used only for comparison, because ACLs include management buffers.

## Time frame

* **History:** 1983–2024. 1983 is the start of the commercial landings series used in SEDAR 80. Biomass is driven by reported landings expanded for under-reporting.
* **Reference years:** 2022–2024, for current reference points.
* **Projections:** 2025–2045, driven by effort under scenarios.
