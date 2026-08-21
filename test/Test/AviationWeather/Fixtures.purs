-- | Response bodies used across the AviationWeather specs.
-- |
-- | All of these are real responses, captured from the live API. The payloads
-- | diverge from the vendored OpenAPI document in several places, so fixtures
-- | written from the document alone would not exercise what the codecs meet.
module Test.AviationWeather.Fixtures
  ( errorBody
  , forecast
  , lowVisibility
  , militaryForecast
  , noContent
  , observed
  , richest
  , sparse
  , variableWind
  ) where

-- | A real observation for Raleigh-Durham, the station the application reports on.
observed :: String
observed = """[{"icaoId":"KRDU","receiptTime":"2026-08-21T22:16:04.720Z","obsTime":1787350320,"reportTime":"2026-08-21T22:12:00.000Z","temp":25,"dewp":22.2,"wdir":120,"wspd":8,"visib":"10+","altim":1016.7,"qcField":4,"metarType":"SPECI","rawOb":"SPECI KRDU 212212Z 12008KT 10SM SCT016 BKN030 BKN110 OVC250 25/22 A3002 RMK AO2 CB DSNT SW-NW T02500222","lat":35.8923,"lon":-78.782,"elev":121,"name":"Raleigh-Durham Intl, NC, US","cover":"OVC","clouds":[{"cover":"SCT","base":1600},{"cover":"BKN","base":3000},{"cover":"BKN","base":11000},{"cover":"OVC","base":25000}],"fltCat":"MVFR"}]"""

-- | Wilmington in a thunderstorm: vertical visibility, sea-level pressure,
-- | pressure tendency, three precipitation windows, a gust, and an obscured sky.
richest :: String
richest = """[{"icaoId":"KILM","receiptTime":"2026-08-21T20:56:32.275Z","obsTime":1787345580,"reportTime":"2026-08-21T21:00:00.000Z","temp":22.8,"dewp":21.7,"wdir":340,"wspd":10,"wgst":20,"visib":0.5,"altim":1017.7,"slp":1017.6,"qcField":4,"wxString":"+TSRA FG","presTend":2.2,"precip":3.22,"pcp3hr":3.57,"vertVis":17,"metarType":"METAR","rawOb":"METAR KILM 212053Z 34010G20KT 310V020 1/2SM R35/1800VP6000FT +TSRA FG VV017 23/22 A3005 RMK AO2 PK WND 02045/2037 WSHFT 2037 LTG DSNT ALQDS TSB1956 SLP176 P0322 60357 T02280217 53022","lat":34.2668,"lon":-77.8999,"elev":9,"name":"Wilmington Intl, NC, US","cover":"OVX","clouds":[{"cover":"OVX","base":1700}],"fltCat":"LIFR"}]"""

-- | A variable wind, visibility reported as `10+`, and a clear sky — which
-- | arrives as an empty array rather than as a CLR layer.
variableWind :: String
variableWind = """[{"icaoId":"KGLX","receiptTime":"2026-08-21T22:20:15.590Z","obsTime":1787350500,"reportTime":"2026-08-21T22:15:00.000Z","temp":32,"dewp":24,"wdir":"VRB","wspd":3,"visib":"10+","altim":1016,"qcField":6,"metarType":"METAR","rawOb":"METAR KGLX 212215Z AUTO VRB03KT 10SM CLR 32/24 A3000 RMK A01","lat":28.2347,"lon":-88.9843,"elev":32,"name":"Mississippi Canyon 724, LA, US","cover":"CLR","clouds":[],"fltCat":"VFR"}]"""

-- | Half a statute mile. The raw report writes it `1/2SM`; the JSON carries the
-- | decimal the API derived from it.
lowVisibility :: String
lowVisibility = """[{"icaoId":"KESF","receiptTime":"2026-08-21T22:12:08.022Z","obsTime":1787350140,"reportTime":"2026-08-21T22:09:00.000Z","temp":25.6,"dewp":23.3,"wdir":100,"wspd":15,"wgst":33,"visib":0.5,"altim":1014.3,"qcField":6,"wxString":"+TSRA FG","precip":0.63,"metarType":"SPECI","rawOb":"SPECI KESF 212209Z AUTO 10015G33KT 1/2SM +TSRA FG SCT024 BKN080 BKN110 26/23 A2995 RMK AO2 PK WND 10033/2207 LTG DSNT NE-SE P0063 T02560233","lat":31.3963,"lon":-92.2828,"elev":27,"name":"Alexandria/Esler Rgnl, LA, US","cover":"BKN","clouds":[{"cover":"SCT","base":2400},{"cover":"BKN","base":8000},{"cover":"BKN","base":11000}],"fltCat":"LIFR"}]"""

-- | A report with almost nothing in it: no temperature, wind, visibility or
-- | cloud group at all. Every absent field is *omitted* rather than sent as null.
sparse :: String
sparse = """[{"icaoId":"KTMB","receiptTime":"2026-08-21T21:56:30.774Z","obsTime":1787349180,"reportTime":"2026-08-21T22:00:00.000Z","qcField":12,"wxString":"TS","metarType":"METAR","rawOb":"METAR KTMB 212153Z TS RMK AO2 LTG DSNT ALQDS TSE07B10 SLPNO $","lat":25.6423,"lon":-80.4347,"elev":2,"name":"Miami Exec Arpt, FL, US"}]"""

-- | A real forecast for Raleigh-Durham.
forecast :: String
forecast = """[{"icaoId":"KRDU","dbPopTime":"2026-08-21T22:23:02.422Z","bulletinTime":"2026-08-21T22:22:00.000Z","issueTime":"2026-08-21T22:22:00.000Z","validTimeFrom":1787349600,"validTimeTo":1787421600,"rawTAF":"TAF KRDU 212222Z 2122/2218 12008KT P6SM -SHRA VCTS SCT015 BKN030CB BKN100 TEMPO 2122/2201 VRB20G35KT 1SM TSRA BR SCT007 BKN015 OVC030CB FM220200 11004KT P6SM VCSH OVC007 FM220800 00000KT 1 1/2SM BR OVC003 FM221500 19003KT P6SM VCSH BKN015","mostRecent":1,"remarks":" AMD","lat":35.89228,"lon":-78.78196,"elev":121,"prior":3,"name":"Raleigh-Durham Intl","fcsts":[{"timeFrom":1787349600,"timeTo":1787364000,"timeBec":null,"fcstChange":null,"probability":null,"wdir":120,"wspd":8,"wgst":null,"wshearHgt":null,"wshearDir":null,"wshearSpd":null,"visib":"6+","altim":null,"vertVis":null,"wxString":"-SHRA VCTS","notDecoded":null,"clouds":[{"cover":"SCT","base":1500,"type":null},{"cover":"BKN","base":3000,"type":"CB"},{"cover":"BKN","base":10000,"type":null}],"icgTurb":[],"temp":[]},{"timeFrom":1787349600,"timeTo":1787360400,"timeBec":null,"fcstChange":"TEMPO","probability":null,"wdir":"VRB","wspd":20,"wgst":35,"wshearHgt":null,"wshearDir":null,"wshearSpd":null,"visib":1,"altim":null,"vertVis":null,"wxString":"TSRA BR","notDecoded":null,"clouds":[{"cover":"SCT","base":700,"type":null},{"cover":"BKN","base":1500,"type":null},{"cover":"OVC","base":3000,"type":"CB"}],"icgTurb":[],"temp":[]},{"timeFrom":1787364000,"timeTo":1787385600,"timeBec":null,"fcstChange":"FM","probability":null,"wdir":110,"wspd":4,"wgst":null,"wshearHgt":null,"wshearDir":null,"wshearSpd":null,"visib":"6+","altim":null,"vertVis":null,"wxString":"VCSH","notDecoded":null,"clouds":[{"cover":"OVC","base":700,"type":null}],"icgTurb":[],"temp":[]},{"timeFrom":1787385600,"timeTo":1787410800,"timeBec":null,"fcstChange":"FM","probability":null,"wdir":0,"wspd":0,"wgst":null,"wshearHgt":null,"wshearDir":null,"wshearSpd":null,"visib":1.5,"altim":null,"vertVis":null,"wxString":"BR","notDecoded":null,"clouds":[{"cover":"OVC","base":300,"type":null}],"icgTurb":[],"temp":[]},{"timeFrom":1787410800,"timeTo":1787421600,"timeBec":null,"fcstChange":"FM","probability":null,"wdir":190,"wspd":3,"wgst":null,"wshearHgt":null,"wshearDir":null,"wshearSpd":null,"visib":"6+","altim":null,"vertVis":null,"wxString":"VCSH","notDecoded":null,"clouds":[{"cover":"BKN","base":1500,"type":null}],"icgTurb":[],"temp":[]}]}]"""

-- | Yuma: SKC layers with a null base, turbulence groups under `impactVar` — the
-- | OpenAPI document calls the field `var` — and one of those groups with null
-- | altitudes despite both being documented as required.
militaryForecast :: String
militaryForecast = """[{"icaoId":"KNYL","dbPopTime":"2026-08-21T16:54:39.961Z","bulletinTime":"2026-08-21T16:53:00.000Z","issueTime":"2026-08-21T16:00:00.000Z","validTimeFrom":1787328000,"validTimeTo":1787436000,"rawTAF":"TAF KNYL 211600Z 2116/2222 VRB04KT 9999 FEW200 QNH2990INS FM212100 21010KT 9999 SKC QNH2984INS BECMG 2203/2205 24013KT 9999 SKC 510605 QNH2978INS BECMG 2207/2209 VRB04KT 9999 SKC 510000 QNH2982INS FM221700 22005KT 9999 SKC QNH2988INS TX43/2123Z TN29/2213Z","mostRecent":1,"remarks":"","lat":32.66001,"lon":-114.60777,"elev":58,"prior":3,"name":"Yuma ","fcsts":[{"timeFrom":1787328000,"timeTo":1787346000,"timeBec":null,"fcstChange":null,"probability":null,"wdir":"VRB","wspd":4,"wgst":null,"wshearHgt":null,"wshearDir":null,"wshearSpd":null,"visib":"6+","altim":1013,"vertVis":null,"wxString":null,"notDecoded":null,"clouds":[{"cover":"FEW","base":20000,"type":null}],"icgTurb":[],"temp":[]},{"timeFrom":1787346000,"timeTo":1787367600,"timeBec":null,"fcstChange":"FM","probability":null,"wdir":210,"wspd":10,"wgst":null,"wshearHgt":null,"wshearDir":null,"wshearSpd":null,"visib":"6+","altim":1011,"vertVis":null,"wxString":null,"notDecoded":null,"clouds":[{"cover":"SKC","base":null,"type":null}],"icgTurb":[],"temp":[]},{"timeFrom":1787367600,"timeTo":1787382000,"timeBec":1787374800,"fcstChange":"BECMG","probability":null,"wdir":240,"wspd":13,"wgst":null,"wshearHgt":null,"wshearDir":null,"wshearSpd":null,"visib":"6+","altim":1009,"vertVis":null,"wxString":null,"notDecoded":null,"clouds":[{"cover":"SKC","base":null,"type":null}],"icgTurb":[{"impactVar":"TURB","intensity":1,"minAlt":6000,"maxAlt":11000}],"temp":[]},{"timeFrom":1787382000,"timeTo":1787418000,"timeBec":1787389200,"fcstChange":"BECMG","probability":null,"wdir":"VRB","wspd":4,"wgst":null,"wshearHgt":null,"wshearDir":null,"wshearSpd":null,"visib":"6+","altim":1010,"vertVis":null,"wxString":null,"notDecoded":null,"clouds":[{"cover":"SKC","base":null,"type":null}],"icgTurb":[{"impactVar":"TURB","intensity":1,"minAlt":null,"maxAlt":null}],"temp":[]},{"timeFrom":1787418000,"timeTo":1787436000,"timeBec":null,"fcstChange":"FM","probability":null,"wdir":220,"wspd":5,"wgst":null,"wshearHgt":null,"wshearDir":null,"wshearSpd":null,"visib":"6+","altim":1012,"vertVis":null,"wxString":null,"notDecoded":null,"clouds":[{"cover":"SKC","base":null,"type":null}],"icgTurb":[],"temp":[]}]}]"""

-- | The API rejects a request naming no station and no box, with a 400.
errorBody :: String
errorBody = """{"status":"error","error":"Must specify station IDs or bounding box, zoom, and density"}"""

-- | An unknown station is answered with `204 No Content` and a body of exactly
-- | this: nothing at all.
noContent :: String
noContent = ""
