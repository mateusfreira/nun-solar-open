module Pages.OffGrid.Catalog exposing (warrantyRank, rankKey, rankYears, smallValue, BatteryModel, InverterModel, PanelModel, PowerStation, batteries, batteryById, inverterById, inverters, mlLink, panelById, panels, powerStations, pricesDate, smallKit, stationById, StationPack, stationPacks, packsFor, packById, Offer, offers, offersFor)

{-| Real equipment to pick from, with prices looked up on `pricesDate`.

Panels: Minha Casa Solar (minhacasasolar.com.br), PIX price.
Batteries and most inverters: Mercado Livre (The Freira's "Solar" favorites
list and the cheapest live listing that day; prices change every week). Their
links are The Freira's affiliate links (meli.la).

Areas are typical for the cell count (the store pages do not list dimensions);
battery power is 0.5 C unless the maker states more. Everything stays editable.

Warranty (`warrantyYears`, and `perfWarrantyYears` for the panels' linear power
warranty) is in years, as the store listing states it ("Garantia de fábrica"
or "do vendedor"), else the maker's datasheet; 0 means not stated. Under a year
is a fraction (90 days = 0.25). The planner ranks equipment by cost per year of
warranty (`warrantyRank`).

-}


pricesDate : String
pricesDate =
    "2026-12-02"


type alias PanelModel =
    { id : String
    , name : String
    , watts : Float
    , price : Float -- PIX
    , priceCard : Float
    , areaM2 : Float
    , preSale : Bool
    , warrantyYears : Float -- product warranty; 0 = not stated
    , perfWarrantyYears : Float -- linear power warranty; 0 = not stated
    , url : String
    , store : String
    }


type alias BatteryModel =
    { id : String
    , name : String
    , kwh : Float
    , volts : Float
    , usablePct : Float
    , maxKw : Float
    , price : Float
    , priceRange : String
    , warrantyYears : Float -- 0 = not stated
    , seriesOk : Bool -- the maker's manual allows series to reach a higher bank voltage (never guessed)
    , url : String
    , store : String
    }


panels : List PanelModel
panels =
    [ { id = "tsun-600", name = "Tsun RIO-120BIF 600 W bifacial", watts = 600, price = 687.27, priceCard = 739, areaM2 = 2.58, preSale = False, warrantyYears = 12, perfWarrantyYears = 30, url = "https://www.minhacasasolar.com.br/painel-solar-monocristalino-600w-bifacial-tsun-rio-120bif-2278-84159", store = "Minha Casa Solar" }
    , { id = "astronergy-575", name = "Astronergy CHSM72N 575 W bifacial", watts = 575, price = 659.37, priceCard = 709, areaM2 = 2.58, preSale = True, warrantyYears = 0, perfWarrantyYears = 30, url = "https://www.minhacasasolar.com.br/painel-solar-monocristalino-575w-half-cell-bifacial-astronergy-chsm72n-dg-f-bh-84644", store = "Minha Casa Solar" }
    , { id = "ja-615", name = "JA Solar JAM66D45 615 W", watts = 615, price = 743.07, priceCard = 799, areaM2 = 2.7, preSale = True, warrantyYears = 12, perfWarrantyYears = 30, url = "https://www.minhacasasolar.com.br/painel-solar-monocristalino-615w-ja-solar-jam66d45-615-lb-84533", store = "Minha Casa Solar" }
    , { id = "osda-620", name = "Osda ODA620 620 W bifacial", watts = 620, price = 705.87, priceCard = 759, areaM2 = 2.7, preSale = True, warrantyYears = 12, perfWarrantyYears = 30, url = "https://www.minhacasasolar.com.br/painel-solar-monocristalino-620w-bifacial-osda-oda620-33v-mhdrz-84624", store = "Minha Casa Solar" }
    , { id = "ronma-620", name = "Ronma RM-620 620 W bifacial", watts = 620, price = 809.1, priceCard = 870, areaM2 = 2.7, preSale = True, warrantyYears = 15, perfWarrantyYears = 30, url = "https://www.minhacasasolar.com.br/painel-solar-monocristalino-620w-bifacial-ronma-rm-620-182r-132tb-84501", store = "Minha Casa Solar" }
    , { id = "tsun-630", name = "Tsun RIO630W 630 W bifacial", watts = 630, price = 929.07, priceCard = 999, areaM2 = 2.7, preSale = True, warrantyYears = 12, perfWarrantyYears = 30, url = "https://www.minhacasasolar.com.br/painel-solar-monocristalino-630w-bifacial-tsun-rio630w-132bif-84622", store = "Minha Casa Solar" }
    , { id = "ml-ronma-585", name = "Ronma 585 W bifacial N-type", watts = 585, price = 809.9, priceCard = 809.9, areaM2 = 2.58, preSale = False, warrantyYears = 15, perfWarrantyYears = 30, url = "https://meli.la/2VbmSMQ", store = "Mercado Livre" }
    , { id = "ml-resun-585", name = "Resun 585 W", watts = 585, price = 974.97, priceCard = 974.97, areaM2 = 2.58, preSale = False, warrantyYears = 0, perfWarrantyYears = 30, url = "https://meli.la/2HyZhXn", store = "Mercado Livre" }
    , { id = "ml-osda-620", name = "Osda ODA620 620 W bifacial", watts = 620, price = 1320, priceCard = 1320, areaM2 = 2.7, preSale = False, warrantyYears = 10, perfWarrantyYears = 30, url = "https://meli.la/1rjBZ9m", store = "Mercado Livre" }
    , { id = "ml-leapton-620", name = "Leapton LP182210 620 W bifacial", watts = 620, price = 1349, priceCard = 1349, areaM2 = 2.7, preSale = False, warrantyYears = 5, perfWarrantyYears = 30, url = "https://meli.la/11LpJov", store = "Mercado Livre" }
    , { id = "ml-sunova-610", name = "Sunova 610 W", watts = 610, price = 1450, priceCard = 1450, areaM2 = 2.7, preSale = False, warrantyYears = 12, perfWarrantyYears = 30, url = "https://meli.la/2r2CSSb", store = "Mercado Livre" }
    , { id = "ml-resun-200", name = "Resun 200 W 12 V (power stations)", watts = 200, price = 479, priceCard = 479, areaM2 = 0.99, preSale = False, warrantyYears = 0.25, perfWarrantyYears = 0, url = "https://meli.la/2w6yMnu", store = "Mercado Livre" }
    , { id = "inohouse-620", name = "Inohouse 620 W bifacial N-type", watts = 620, price = 698.24, priceCard = 734.99, areaM2 = 2.7, preSale = True, warrantyYears = 0, perfWarrantyYears = 0, url = "https://lojainohouse.com.br/produto/placa-solar-620w-monocristalino-bifacial-nota-a-inmetro-inohouse/", store = "Inohouse" }
    , { id = "inohouse-160", name = "Inohouse PL160W 160 W (power stations)", watts = 160, price = 332.49, priceCard = 349.99, areaM2 = 0.75, preSale = False, warrantyYears = 0, perfWarrantyYears = 0, url = "https://lojainohouse.com.br/produto/placa-solar-160w-monocristalino-inmetro-inohouse-nacional/", store = "Inohouse" }
    , { id = "inohouse-100", name = "Inohouse PL100W 100 W (power stations)", watts = 100, price = 256.49, priceCard = 269.99, areaM2 = 0.48, preSale = False, warrantyYears = 0, perfWarrantyYears = 0, url = "https://lojainohouse.com.br/produto/placa-solar-100w-monocristalino-inmetro-inohouse-nacional/", store = "Inohouse" }
    , { id = "inohouse-100-foldable", name = "Inohouse 100 W dobrável portátil (power stations)", watts = 100, price = 636.49, priceCard = 669.99, areaM2 = 0.59, preSale = False, warrantyYears = 0, perfWarrantyYears = 0, url = "https://lojainohouse.com.br/produto/placa-solar-portatil-e-dobravel-100w-monocristalino-inohouse-2/", store = "Inohouse" }
    ]


batteries : List BatteryModel
batteries =
    [ { id = "unipower-48-100", name = "Unipower UPLFP48-100 · 48 V 100 Ah", kwh = 4.8, volts = 48, usablePct = 90, maxKw = 2.4, price = 5947, priceRange = "R$ 5.658 – 7.865", warrantyYears = 5, seriesOk = False, url = "https://meli.la/2Vvhwx7", store = "Mercado Livre" }
    , { id = "unipower-24-100", name = "Unipower UPLFP24-100 · 24 V 100 Ah", kwh = 2.4, volts = 24, usablePct = 90, maxKw = 1.2, price = 6300, priceRange = "~ R$ 6.300", warrantyYears = 5, seriesOk = False, url = "https://meli.la/1GxK1iR", store = "Mercado Livre" }
    , { id = "felicity-48-100", name = "Felicity FLA48100 · 51,2 V 100 Ah", kwh = 5.12, volts = 48, usablePct = 90, maxKw = 2.56, price = 9200, priceRange = "R$ 7.800 – 9.200", warrantyYears = 5, seriesOk = False, url = "https://meli.la/2hceUDH", store = "Mercado Livre" }
    , { id = "felicity-48-280", name = "Felicity 48 V 280 Ah · 14 kWh", kwh = 14.3, volts = 48, usablePct = 90, maxKw = 7.2, price = 19990, priceRange = "~ R$ 19.990", warrantyYears = 10, seriesOk = False, url = "https://meli.la/1xeBW5y", store = "Mercado Livre" }
    , { id = "felicity-12-160", name = "Felicity FLA12160 · 12,8 V 160 Ah", kwh = 2.04, volts = 12, usablePct = 90, maxKw = 1.0, price = 2389, priceRange = "R$ 2.349 – 2.588", warrantyYears = 5, seriesOk = False, url = "https://meli.la/2etDyFk", store = "Mercado Livre" }
    , { id = "deye-se-f5", name = "Deye SE-F5 · 51,2 V 100 Ah", kwh = 5.12, volts = 48, usablePct = 90, maxKw = 2.56, price = 7999, priceRange = "R$ 7.600 – 8.280", warrantyYears = 0.5, seriesOk = False, url = "https://meli.la/1Xrkf5W", store = "Mercado Livre" }
    , { id = "moura-48-100", name = "Moura 48MSL100 · 48 V 100 Ah", kwh = 4.8, volts = 48, usablePct = 90, maxKw = 2.4, price = 7929, priceRange = "~ R$ 7.929", warrantyYears = 5, seriesOk = False, url = "https://meli.la/2coqTXu", store = "Mercado Livre" }
    , { id = "moura-24-100", name = "Moura 24MSL100 · 24 V 100 Ah", kwh = 2.4, volts = 24, usablePct = 90, maxKw = 1.2, price = 4739.03, priceRange = "~ R$ 4.739", warrantyYears = 5, seriesOk = False, url = "https://meli.la/1abRawS", store = "Mercado Livre" }
    , { id = "jfa-48-100", name = "JFA E-Lítio Pro · 48 V 100 Ah", kwh = 4.8, volts = 48, usablePct = 90, maxKw = 2.4, price = 7990, priceRange = "R$ 7.990 – 9.587", warrantyYears = 1, seriesOk = False, url = "https://meli.la/31rMDFR", store = "Mercado Livre" }
    , { id = "epever-24-100", name = "Epever · 25,6 V 100 Ah", kwh = 2.56, volts = 24, usablePct = 90, maxKw = 1.28, price = 5650, priceRange = "~ R$ 5.650", warrantyYears = 5, seriesOk = False, url = "https://meli.la/1yRNQn9", store = "Mercado Livre" }
    , { id = "unipower-48-200", name = "Unipower In Wall · 48 V 200 Ah", kwh = 9.6, volts = 48, usablePct = 90, maxKw = 4.8, price = 14990, priceRange = "R$ 14.990 – 15.800 (ML) · ~R$ 9.700 em outras lojas", warrantyYears = 5, seriesOk = False, url = "https://meli.la/2L4FXt1", store = "Mercado Livre" }
    , { id = "alfx-24-100", name = "Alfx (Enershare) LFP · 25,6 V 100 Ah", kwh = 2.56, volts = 24, usablePct = 90, maxKw = 2.56, price = 3750, priceRange = "~ R$ 3.750", warrantyYears = 0, seriesOk = False, url = "https://meli.la/21gjoQz", store = "Mercado Livre" }
    , { id = "raivolt-24-150", name = "Raivolt · 25,6 V 150 Ah", kwh = 3.84, volts = 24, usablePct = 90, maxKw = 3.84, price = 4499, priceRange = "~ R$ 4.499", warrantyYears = 0, seriesOk = False, url = "https://meli.la/1gNTENk", store = "Mercado Livre" }
    , { id = "must-24-300", name = "Must LFP-24300 · 25,6 V 300 Ah", kwh = 7.68, volts = 24, usablePct = 90, maxKw = 2.5, price = 7900, priceRange = "R$ 7.900 – 8.500", warrantyYears = 0, seriesOk = False, url = "https://meli.la/32WKkK3", store = "Mercado Livre" }
    , { id = "raivolt-24-314", name = "Raivolt · 25,6 V 314 Ah · 8 kWh", kwh = 8.04, volts = 24, usablePct = 90, maxKw = 4.0, price = 9299, priceRange = "~ R$ 9.299", warrantyYears = 0, seriesOk = False, url = "https://meli.la/15dMkQz", store = "Mercado Livre" }
    , { id = "inohouse-12-314", name = "Inohouse Thunder · 12,8 V 314 Ah", kwh = 4.02, volts = 12, usablePct = 90, maxKw = 2.56, price = 4084.99, priceRange = "R$ 4.085 PIX – 4.300", warrantyYears = 3, seriesOk = False, url = "https://lojainohouse.com.br/produto/bateria-solar-tecnologia-lifepo4-12v-314ah-401kwh-bms-jk-bluetooth-inohouse/", store = "Inohouse" }
    , { id = "inohouse-12-628", name = "Inohouse Thunder · 12,8 V 628 Ah · 8 kWh", kwh = 8.04, volts = 12, usablePct = 90, maxKw = 2.56, price = 7884.99, priceRange = "R$ 7.885 PIX – 8.300", warrantyYears = 3, seriesOk = False, url = "https://lojainohouse.com.br/produto/bateria-solar-tecnologia-lifepo4-12v-628ah-803kwh-bms-jk-bluetooth-inohouse/", store = "Inohouse" }
    , { id = "inohouse-24-200", name = "Inohouse Thunder · 25,6 V 200 Ah", kwh = 5.12, volts = 24, usablePct = 90, maxKw = 2.56, price = 5699.99, priceRange = "R$ 5.700 PIX – 6.000", warrantyYears = 0, seriesOk = False, url = "https://lojainohouse.com.br/produto/bateria-solar-tecnologia-lifepo4-24v-200ah-512kwh-bms-jk-bluetooth-inohouse/", store = "Inohouse" }
    , { id = "inohouse-24-314", name = "Inohouse Thunder · 25,6 V 314 Ah · 8 kWh", kwh = 8.04, volts = 24, usablePct = 90, maxKw = 5.12, price = 7979.99, priceRange = "R$ 7.980 PIX – 8.400", warrantyYears = 3, seriesOk = False, url = "https://lojainohouse.com.br/produto/bateria-solar-tecnologia-lifepo4-24v-314ah-803kwh-bms-jk-bluetooth-inohouse/", store = "Inohouse" }
    , { id = "inohouse-48-140", name = "Inohouse Wall · 51,2 V 140 Ah", kwh = 7.17, volts = 48, usablePct = 90, maxKw = 7.68, price = 6554.99, priceRange = "R$ 6.555 PIX – 6.900", warrantyYears = 0, seriesOk = False, url = "https://lojainohouse.com.br/produto/bateria-solar-tecnologia-lifepo4-512v-140ah-716kwh-linha-wall-inohouse/", store = "Inohouse" }
    , { id = "inohouse-48-314", name = "Inohouse Thunder Pro · 51,2 V 314 Ah · 16 kWh", kwh = 16.08, volts = 48, usablePct = 90, maxKw = 5.12, price = 14534.99, priceRange = "R$ 14.535 PIX – 15.300 (pré-venda)", warrantyYears = 0, seriesOk = False, url = "https://lojainohouse.com.br/produto/bateria-lifepo4-51-2v-314ah-1608kwh-thunder-pro-bms-jk-inmetro-inohouse/", store = "Inohouse" }
    , { id = "inohouse-luxpower-48-100", name = "Luxpower Li-5 · 51,2 V 100 Ah", kwh = 5.12, volts = 48, usablePct = 90, maxKw = 5.12, price = 5984.99, priceRange = "R$ 5.985 PIX – 6.300", warrantyYears = 10, seriesOk = False, url = "https://lojainohouse.com.br/produto/bateria-lifepo4-51-2v-100ah-5-12kwh-10-anos-garantia-luxpower/", store = "Inohouse" }
    ]


type alias InverterModel =
    { id : String
    , name : String
    , kw : Float -- continuous
    , surgeKw : Float -- a few seconds
    , price : Float
    , priceRange : String
    , parallelMax : Int
    , batteryVolts : Float
    , ac : String
    , splitMin : Int -- 127 V models two (or more) of which make 127/220 V in split phase: the fewest units; 0 = cannot
    , kind : String -- "offgrid" | "hybrid"
    , warrantyYears : Float -- 0 = not stated
    , url : String
    , store : String
    }


{-| Off-grid inverters (they never feed the grid back) and hybrids (Deye: can
also inject and do net metering, at a much higher price).
-}
inverters : List InverterModel
inverters =
    [ { id = "felicity-5048", name = "Felicity IVEM5048-LV 5 kW", kw = 5, surgeKw = 10, price = 3366.89, priceRange = "R$ 3.000 – 3.700", parallelMax = 6, batteryVolts = 48, ac = "127 V", splitMin = 2, kind = "offgrid", warrantyYears = 0, url = "https://meli.la/1gU6yCX", store = "Mercado Livre" }
    , { id = "felicity-8048", name = "Felicity IVEM8048 8 kW", kw = 8, surgeKw = 16, price = 5049.99, priceRange = "R$ 5.050 – 6.750", parallelMax = 6, batteryVolts = 48, ac = "220 V", splitMin = 0, kind = "offgrid", warrantyYears = 2, url = "https://meli.la/1mVPhdE", store = "Mercado Livre" }
    , { id = "sumry-10200", name = "Sumry 10.2 kW (2 MPPT)", kw = 10.2, surgeKw = 20.4, price = 5584, priceRange = "~ R$ 5.584", parallelMax = 1, batteryVolts = 48, ac = "220 V", splitMin = 0, kind = "offgrid", warrantyYears = 0, url = "https://meli.la/1mVHqQ2", store = "Mercado Livre" }
    , { id = "felicity-4024", name = "Felicity 4 kW 24 V (IVEM4024)", kw = 4, surgeKw = 8, price = 3399, priceRange = "~ R$ 3.399", parallelMax = 1, batteryVolts = 24, ac = "220 V", splitMin = 0, kind = "offgrid", warrantyYears = 1, url = "https://meli.la/12TxK7t", store = "Mercado Livre" }
    , { id = "srne-2430", name = "SRNE HF2430S80-H 3,3 kW 24 V", kw = 3.3, surgeKw = 6.6, price = 2499, priceRange = "~ R$ 2.499", parallelMax = 1, batteryVolts = 24, ac = "220 V", splitMin = 0, kind = "offgrid", warrantyYears = 0.25, url = "https://meli.la/1EVLhjR", store = "Mercado Livre" }
    , { id = "growatt-3000", name = "Growatt SPF 3000 off-grid 3 kW", kw = 3, surgeKw = 6, price = 6172, priceRange = "~ R$ 6.172", parallelMax = 6, batteryVolts = 24, ac = "220 V", splitMin = 0, kind = "offgrid", warrantyYears = 5, url = "https://meli.la/16nqD7i", store = "Mercado Livre" }
    , { id = "luxpower-geta-3600", name = "Luxpower GETA 3.6K 24 V", kw = 3.6, surgeKw = 7.2, price = 2754.99, priceRange = "R$ 2.755 PIX – 2.899", parallelMax = 1, batteryVolts = 24, ac = "220 V", splitMin = 0, kind = "offgrid", warrantyYears = 0, url = "https://lojainohouse.com.br/produto/inversor-hibrido-off-grid-3-6kw-220v-geta-3-6k-inmetro-luxpower/", store = "Inohouse" }
    , { id = "must-pv29-3024", name = "Must PV29-3024 HP 3 kW 24 V", kw = 3, surgeKw = 9, price = 3549, priceRange = "R$ 3.549 – 4.499", parallelMax = 1, batteryVolts = 24, ac = "220 V", splitMin = 0, kind = "offgrid", warrantyYears = 2, url = "https://meli.la/1zfEhLP", store = "Mercado Livre" }
    , { id = "must-pv19-4024", name = "Must PV19-4024 EXP 4 kW 24 V", kw = 4, surgeKw = 8, price = 4099, priceRange = "~ R$ 4.099", parallelMax = 1, batteryVolts = 24, ac = "220 V", splitMin = 0, kind = "offgrid", warrantyYears = 1, url = "https://meli.la/1hrJuYe", store = "Mercado Livre" }
    , { id = "powmr-hvm3200-24", name = "PowMr POW-HVM3.2H-24V 3 kW", kw = 3, surgeKw = 6, price = 2945, priceRange = "R$ 2.945 – 3.100", parallelMax = 1, batteryVolts = 24, ac = "220 V", splitMin = 0, kind = "offgrid", warrantyYears = 0.08, url = "https://meli.la/1rUZsVf", store = "Mercado Livre" }
    , { id = "powmr-ps3k-127", name = "PowMr PS-3K 3 kW 24 V (127 V)", kw = 3, surgeKw = 4.8, price = 2499, priceRange = "~ R$ 2.499", parallelMax = 1, batteryVolts = 24, ac = "127 V", splitMin = 0, kind = "offgrid", warrantyYears = 0.25, url = "https://meli.la/1KepP9M", store = "Mercado Livre" }
    , { id = "growatt-6000", name = "Growatt SPF 6000 ES Plus 6 kW", kw = 6, surgeKw = 12, price = 5486.07, priceRange = "R$ 5.486 PIX – 5.899", parallelMax = 6, batteryVolts = 48, ac = "220 V", splitMin = 0, kind = "offgrid", warrantyYears = 0, url = "https://www.minhacasasolar.com.br/inversor-carregador-solar-6kw-48v-220v-100a-com-wifi-growatt-spf-6000-es-plus-83441", store = "Minha Casa Solar" }
    , { id = "deye-5k", name = "Deye SUN-5K-SG06LP1 5 kW híbrido", kw = 5, surgeKw = 10, price = 5990, priceRange = "R$ 5.990 – 7.646", parallelMax = 16, batteryVolts = 48, ac = "220 V", splitMin = 0, kind = "hybrid", warrantyYears = 5, url = "https://meli.la/2cp7jse", store = "Mercado Livre" }
    , { id = "deye-8k", name = "Deye SUN-8K-SG03LP1 8 kW híbrido", kw = 8, surgeKw = 16, price = 13500, priceRange = "R$ 13.500 – 22.999", parallelMax = 16, batteryVolts = 48, ac = "220 V", splitMin = 0, kind = "hybrid", warrantyYears = 5, url = "https://meli.la/2PsDmBz", store = "Mercado Livre" }
    , { id = "luxpower-12k", name = "Luxpower 12 kW híbrido bifásico", kw = 12, surgeKw = 24, price = 12159.99, priceRange = "R$ 12.160 PIX – 16.999", parallelMax = 10, batteryVolts = 48, ac = "127/220 V", splitMin = 0, kind = "hybrid", warrantyYears = 3, url = "https://lojainohouse.com.br/produto/inversor-hibrido-12kw-127v-220v-sna-br-12k-bifasico-luxpower/", store = "Inohouse" }
    , { id = "luxpower-sna-br-6k", name = "Luxpower SNA BR 6K 6 kW bifásico", kw = 6, surgeKw = 12, price = 7124.99, priceRange = "R$ 7.125 PIX – 7.999", parallelMax = 16, batteryVolts = 48, ac = "127/220 V", splitMin = 0, kind = "offgrid", warrantyYears = 3, url = "https://lojainohouse.com.br/produto/inversor-hibrido-6kw-127v-220v-bifasico-luxpower/", store = "Inohouse" }
    , { id = "growatt-spe-7300-us", name = "Growatt SPE 7300-US 7,3 kW híbrido bifásico", kw = 7.3, surgeKw = 8.8, price = 9520, priceRange = "R$ 9.520 – 17.459", parallelMax = 9, batteryVolts = 48, ac = "127/220 V", splitMin = 0, kind = "hybrid", warrantyYears = 5, url = "https://meli.la/2QLxAtZ", store = "Mercado Livre" }
    , { id = "growatt-spe-10500-us", name = "Growatt SPE 10500-US 10,5 kW híbrido bifásico", kw = 10.5, surgeKw = 12.6, price = 10266, priceRange = "R$ 10.266 – 17.556", parallelMax = 9, batteryVolts = 48, ac = "127/220 V", splitMin = 0, kind = "hybrid", warrantyYears = 5, url = "https://meli.la/34nYnx4", store = "Mercado Livre" }
    , { id = "felicity-ivgm8k-split", name = "Felicity IVGM8KLP2G1 8 kW híbrido bifásico", kw = 8, surgeKw = 16, price = 11168, priceRange = "R$ 11.168 – 16.990", parallelMax = 1, batteryVolts = 48, ac = "127/220 V", splitMin = 0, kind = "hybrid", warrantyYears = 5, url = "https://meli.la/2RpVhUo", store = "Mercado Livre" }
    , { id = "deye-6k-sg05lp2-us", name = "Deye SUN-6K-SG05LP2-US 6 kW híbrido bifásico", kw = 6, surgeKw = 12, price = 13230, priceRange = "~ R$ 13.230", parallelMax = 16, batteryVolts = 48, ac = "127/220 V", splitMin = 0, kind = "hybrid", warrantyYears = 5, url = "https://meli.la/15QkpkV", store = "Mercado Livre" }
    , { id = "felicity-ivcm1612-lv", name = "Felicity IVCM1612-LV 1,6 kW 12 V (127 V)", kw = 1.6, surgeKw = 3.2, price = 1789, priceRange = "~ R$ 1.789", parallelMax = 1, batteryVolts = 12, ac = "127 V", splitMin = 0, kind = "offgrid", warrantyYears = 2, url = "https://meli.la/1FY45q9", store = "Mercado Livre" }
    , { id = "anenji-3k-24-lv", name = "Anenji ANJ-3KW-24V-LV 3 kW 24 V (127 V)", kw = 3, surgeKw = 6, price = 2349, priceRange = "~ R$ 2.349", parallelMax = 1, batteryVolts = 24, ac = "127 V", splitMin = 0, kind = "offgrid", warrantyYears = 0, url = "https://meli.la/2pc319u", store = "Mercado Livre" }
    , { id = "srne-hf4850u80", name = "SRNE HF4850U80-H 5 kW 48 V (127 V)", kw = 5, surgeKw = 10, price = 3399, priceRange = "~ R$ 3.399", parallelMax = 1, batteryVolts = 48, ac = "127 V", splitMin = 0, kind = "offgrid", warrantyYears = 0, url = "https://meli.la/2LHSSJx", store = "Mercado Livre" }
    , { id = "lvyuan-5000-48-lv", name = "Lvyuan 5 kW 48 V (127 V)", kw = 5, surgeKw = 10, price = 3989, priceRange = "~ R$ 3.989", parallelMax = 1, batteryVolts = 48, ac = "127 V", splitMin = 0, kind = "offgrid", warrantyYears = 0, url = "https://meli.la/2zECgCN", store = "Mercado Livre" }
    , { id = "growatt-spf3000tl-lvm-es", name = "Growatt SPF 3000TL LVM-ES 3 kW 48 V (127 V)", kw = 3, surgeKw = 6, price = 4894, priceRange = "R$ 4.894 (ML) · R$ 4.277 PIX na Minha Casa Solar", parallelMax = 6, batteryVolts = 48, ac = "127 V", splitMin = 2, kind = "offgrid", warrantyYears = 5, url = "https://meli.la/22MMJtb", store = "Mercado Livre" }
    , { id = "unipower-upinv3000", name = "Unipower UPINV3000 3 kW 48 V (127 V)", kw = 3, surgeKw = 6, price = 5309, priceRange = "R$ 5.309 PIX – 5.709", parallelMax = 1, batteryVolts = 48, ac = "127 V", splitMin = 0, kind = "offgrid", warrantyYears = 1, url = "https://www.minhacasasolar.com.br/inversor-carregador-solar-3kw-48-127v-80a-monofasico-1-mppt-unipower-upinv3000-83264", store = "Minha Casa Solar" }
    , { id = "growatt-spf5000es", name = "Growatt SPF 5000 ES 5 kW 48 V", kw = 5, surgeKw = 10, price = 4799, priceRange = "~ R$ 4.799", parallelMax = 6, batteryVolts = 48, ac = "220 V", splitMin = 0, kind = "offgrid", warrantyYears = 2, url = "https://meli.la/2faZLNg", store = "Mercado Livre" }
    , { id = "deye-6k-og02", name = "Deye SUN-6K-OG02LP1 6 kW off-grid", kw = 6, surgeKw = 12, price = 4899, priceRange = "R$ 4.899 – 5.281", parallelMax = 1, batteryVolts = 48, ac = "220 V", splitMin = 0, kind = "offgrid", warrantyYears = 5, url = "https://meli.la/2zhKNqK", store = "Mercado Livre" }
    , { id = "felicity-12048", name = "Felicity IVEM12048-II 12 kW 48 V", kw = 12, surgeKw = 24, price = 6687, priceRange = "R$ 6.687 – 9.000", parallelMax = 6, batteryVolts = 48, ac = "220 V", splitMin = 0, kind = "offgrid", warrantyYears = 2, url = "https://meli.la/1RnkGye", store = "Mercado Livre" }
    , { id = "inohouse-luxpower-geta-1500", name = "Luxpower GETA-LB-EU 1,5 kW 12 V", kw = 1.5, surgeKw = 3, price = 1329.99, priceRange = "R$ 1.330 PIX – 1.400", parallelMax = 1, batteryVolts = 12, ac = "220 V", splitMin = 0, kind = "offgrid", warrantyYears = 0, url = "https://lojainohouse.com.br/produto/inversor-solar-off-grid-luxpower-1500w-12v-220v-mppt-wi-fi/", store = "Inohouse" }
    , { id = "inohouse-luxpower-sna-pro-6k", name = "Luxpower SNA PRO-EU 6 kW 48 V", kw = 6, surgeKw = 12, price = 4559.99, priceRange = "R$ 4.560 PIX – 4.800", parallelMax = 16, batteryVolts = 48, ac = "220 V", splitMin = 0, kind = "offgrid", warrantyYears = 5, url = "https://lojainohouse.com.br/produto/inversor-solar-hibrido-luxpower-6kw-220v-48v-2-mppt-wi-fi-inmetro/", store = "Inohouse" }
    , { id = "inohouse-luxpower-gen-lb-br-10k", name = "Luxpower GEN-LB-BR 10,5K 10 kW híbrido bifásico", kw = 10, surgeKw = 20, price = 14249.99, priceRange = "R$ 14.250 PIX – 15.000", parallelMax = 10, batteryVolts = 48, ac = "127/220 V", splitMin = 0, kind = "hybrid", warrantyYears = 0, url = "https://lojainohouse.com.br/produto/inversor-hibrido-split-phase-10kw-48v-ip66-luxpower/", store = "Inohouse" }
    ]


{-| Power stations: battery, inverter and solar controller in one box, plug &
play (no installer). Prices are the Mercado Livre listings seen on `pricesDate`
(affiliate links). The specs (kWh, AC output, surge, solar input) were written
from memory of the makers' pages and are APPROXIMATE; surge is an estimate
(about 1.5–2× the AC output) where the maker's figure was not at hand.
-}
type alias PowerStation =
    { id : String
    , brand : String
    , name : String
    , kwh : Float
    , acW : Float -- continuous AC output
    , surgeW : Float
    , solarW : Float -- max solar input
    , ac : String
    , price : Float
    , warrantyYears : Float -- 0 = not stated
    , url : String
    , store : String
    , note : String
    }


powerStations : List PowerStation
powerStations =
    [ { id = "ecoflow-delta3", brand = "EcoFlow", name = "EcoFlow Delta 3 (127 V)", kwh = 1.024, acW = 1800, surgeW = 2700, solarW = 500, ac = "127 V", price = 8099, warrantyYears = 5, url = "https://meli.la/2p6hkKx", store = "Mercado Livre", note = "" }
    , { id = "ecoflow-delta3plus", brand = "EcoFlow", name = "EcoFlow Delta 3 Plus (220 V)", kwh = 1.024, acW = 1800, surgeW = 2700, solarW = 500, ac = "220 V", price = 8828.99, warrantyYears = 0, url = "https://meli.la/1ZVyyL8", store = "Mercado Livre", note = "" }
    , { id = "ecoflow-deltapro", brand = "EcoFlow", name = "EcoFlow Delta Pro (127 V)", kwh = 3.6, acW = 3600, surgeW = 7200, solarW = 1600, ac = "127 V", price = 19373, warrantyYears = 0, url = "https://meli.la/1nuSych", store = "Mercado Livre", note = "expandable" }
    , { id = "ecoflow-deltapro3", brand = "EcoFlow", name = "EcoFlow Delta Pro 3", kwh = 4.096, acW = 4000, surgeW = 8000, solarW = 2600, ac = "127/220 V", price = 34999, warrantyYears = 5, url = "https://meli.la/2ndEmZa", store = "Mercado Livre", note = "expandable" }
    , { id = "bluetti-ac180p", brand = "Bluetti", name = "Bluetti AC180P", kwh = 1.44, acW = 1800, surgeW = 2700, solarW = 500, ac = "127 V", price = 5871.7, warrantyYears = 0, url = "https://meli.la/32L6CPM", store = "Mercado Livre", note = "" }
    , { id = "bluetti-ac200pl", brand = "Bluetti", name = "Bluetti AC200PL", kwh = 2.304, acW = 2400, surgeW = 4800, solarW = 1200, ac = "127 V", price = 11009, warrantyYears = 5, url = "https://meli.la/28fhMxV", store = "Mercado Livre", note = "" }
    , { id = "bluetti-elite200v2", brand = "Bluetti", name = "Bluetti Elite 200 V2", kwh = 2.074, acW = 2600, surgeW = 3900, solarW = 1000, ac = "127 V", price = 12427.97, warrantyYears = 0, url = "https://meli.la/1ppFBj7", store = "Mercado Livre", note = "" }
    , { id = "inohouse-powerbox-350-127", brand = "Inohouse", name = "Inohouse Powerbox 350 (127 V)", kwh = 0.288, acW = 350, surgeW = 600, solarW = 240, ac = "127 V", price = 1991, warrantyYears = 3, url = "https://meli.la/2eehXG5", store = "Mercado Livre", note = "" }
    , { id = "inohouse-powerbox-350-220", brand = "Inohouse", name = "Inohouse Powerbox 350 (220 V)", kwh = 0.288, acW = 350, surgeW = 600, solarW = 240, ac = "220 V", price = 2089.99, warrantyYears = 0, url = "https://lojainohouse.com.br/estacoes-portateis-inohouse/?modelo=350", store = "Inohouse", note = "" }
    , { id = "inohouse-powerbox-700-127", brand = "Inohouse", name = "Inohouse Powerbox 700 (127 V)", kwh = 0.576, acW = 700, surgeW = 1200, solarW = 240, ac = "127 V", price = 3039.99, warrantyYears = 0, url = "https://lojainohouse.com.br/estacoes-portateis-inohouse/?modelo=700", store = "Inohouse", note = "" }
    , { id = "inohouse-powerbox-700-220", brand = "Inohouse", name = "Inohouse Powerbox 700 (220 V)", kwh = 0.576, acW = 700, surgeW = 1200, solarW = 240, ac = "220 V", price = 3039.99, warrantyYears = 0, url = "https://lojainohouse.com.br/estacoes-portateis-inohouse/?modelo=700", store = "Inohouse", note = "" }
    , { id = "inohouse-powerbox-2000-127", brand = "Inohouse", name = "Inohouse Powerbox 2000 (127 V)", kwh = 1.024, acW = 2000, surgeW = 4500, solarW = 800, ac = "127 V", price = 3989.99, warrantyYears = 0, url = "https://lojainohouse.com.br/estacoes-portateis-inohouse/?modelo=2000", store = "Inohouse", note = "" }
    , { id = "inohouse-powerbox-2000-220", brand = "Inohouse", name = "Inohouse Powerbox 2000 (220 V)", kwh = 1.024, acW = 2000, surgeW = 4500, solarW = 800, ac = "220 V", price = 3989.99, warrantyYears = 0, url = "https://lojainohouse.com.br/estacoes-portateis-inohouse/?modelo=2000", store = "Inohouse", note = "" }
    ]


stationById : String -> Maybe PowerStation
stationById id =
    List.filter (\s -> s.id == id) powerStations |> List.head


{-| The years of warranty that count when ranking: a warranty that is not
stated (0) or shorter than a year counts as 1 year.
-}
rankYears : Float -> Float
rankYears years =
    max 1 years


{-| How equipment is ranked: the cost for each year of warranty (a price, or a
price per W / kW / kWh, divided by the warranty years). Lower is better, so a
longer warranty wins at a similar price.
-}
warrantyRank : Float -> Float -> Float
warrantyRank cost years =
    cost / rankYears years


{-| The sort key everywhere equipment is ranked: items whose listing states no
warranty (0) go after every item that states one; then the cost per year of warranty.
-}
rankKey : Float -> Float -> ( Int, Float )
rankKey cost years =
    ( if years <= 0 then 1 else 0, warrantyRank cost years )


{-| For the "Start small" kit, which must stay a cheap way in: among the items
that cost at most 1.5 × the cheapest one, the lowest price per year of warranty.
-}
smallValue : List { a | price : Float, warrantyYears : Float } -> Maybe { a | price : Float, warrantyYears : Float }
smallValue items =
    case List.minimum (List.map .price items) of
        Just cheapest ->
            items
                |> List.filter (\x -> x.price <= cheapest * 1.5)
                |> List.sortWith (\x y -> compare (rankKey x.price x.warrantyYears) (rankKey y.price y.warrantyYears))
                |> List.head

        Nothing ->
            Nothing


{-| The cheap way into a battery system: a 24 V inverter and a 24 V battery
(`smallValue`: within 1.5 × the cheapest, the best price per year of warranty).
-}
smallKit : Maybe ( InverterModel, BatteryModel )
smallKit =
    Maybe.map2 Tuple.pair
        (List.filter (\i -> i.batteryVolts == 24) inverters |> smallValue)
        (List.filter (\b -> b.volts == 24) batteries |> smallValue)


inverterById : String -> Maybe InverterModel
inverterById id =
    List.filter (\i -> i.id == id) inverters |> List.head


panelById : String -> Maybe PanelModel
panelById id =
    List.filter (\p -> p.id == id) panels |> List.head


batteryById : String -> Maybe BatteryModel
batteryById id =
    List.filter (\b -> b.id == id) batteries |> List.head


{-| Mercado Livre links are The Freira's affiliate short links (meli.la,
tag sama9771670), made one per product in the affiliate bar. Other stores
are linked as they are.
-}
mlLink : String -> String
mlLink url =
    url


{-| An extra battery for a power station: only its own maker's packs fit,
and only a few per station (`maxPacks`). `fits` lists the station ids.
-}
type alias StationPack =
    { id : String
    , name : String
    , kwh : Float
    , price : Float
    , priceRange : String
    , fits : List String
    , maxPacks : Int
    , warrantyYears : Float -- 0 = not stated
    , url : String
    , store : String
    }


stationPacks : List StationPack
stationPacks =
    [ { id = "ecoflow-delta3-eb", name = "EcoFlow Delta 3 / Delta 3 Plus Smart Extra Battery 1024 Wh", kwh = 1.024, price = 4983, priceRange = "R$ 4.983 – 6.899", fits = [ "ecoflow-delta3", "ecoflow-delta3plus" ], maxPacks = 1, warrantyYears = 0, url = "https://meli.la/2KHhvvT", store = "Mercado Livre" }
    , { id = "ecoflow-deltapro-eb", name = "EcoFlow Delta Pro Extra Battery 3600 Wh", kwh = 3.6, price = 15999, priceRange = "R$ 15.000 – 18.370", fits = [ "ecoflow-deltapro" ], maxPacks = 2, warrantyYears = 2, url = "https://meli.la/2trfXqd", store = "Mercado Livre" }
    , { id = "bluetti-b300k", name = "Bluetti B300K 2765 Wh", kwh = 2.765, price = 11344, priceRange = "R$ 11.344 – 16.873", fits = [ "bluetti-ac200pl" ], maxPacks = 2, warrantyYears = 0, url = "https://meli.la/1atJ2rQ", store = "Mercado Livre" }
    , { id = "bluetti-b500k", name = "Bluetti B500K 5120 Wh", kwh = 5.12, price = 15627, priceRange = "R$ 15.627 – 18.599", fits = [ "bluetti-ac200pl" ], maxPacks = 2, warrantyYears = 5, url = "https://meli.la/2PhHpf4", store = "Mercado Livre" }
    ]


packsFor : String -> List StationPack
packsFor stationId =
    List.filter (\p -> List.member stationId p.fits) stationPacks


packById : String -> Maybe StationPack
packById id =
    List.filter (\p -> p.id == id) stationPacks |> List.head


{-| The same item in another store. The catalog entry keeps the cheapest store
(its price is what the plan uses); the others are listed on its card under
"also at", so people can compare. Saving money comes first: never put a
dearer store as the main one because of an affiliate link.
-}
type alias Offer =
    { item : String
    , store : String
    , price : Float
    , url : String
    }


offers : List Offer
offers =
    [ { item = "luxpower-geta-3600", store = "Mercado Livre", price = 2899, url = "https://meli.la/2Sw4Eks" }
    , { item = "luxpower-12k", store = "Mercado Livre", price = 13499.99, url = "https://meli.la/2KmEaQF" }
    , { item = "luxpower-sna-br-6k", store = "Mercado Livre", price = 7999, url = "https://meli.la/2RPqKQx" }
    ]


offersFor : String -> List Offer
offersFor id =
    List.filter (\o -> o.item == id) offers |> List.sortBy .price
