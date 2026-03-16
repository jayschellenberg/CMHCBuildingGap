// =============================================================
// The Building Gap — Canada: Frontend Application
// =============================================================

// --- Global State ---
let startsData = null;
let geoList = null;
let map = null;
let geoLayer = null;
let contextLayer = null;
let selectedYear = 2024;
let selectedGeoId = null;
let highlightedLayer = null;
let timeSeriesChart = null;
let breakdownChart = null;
let playInterval = null;
let infoControl = null;
let currentMapLayer = 'provinces'; // 'provinces', 'cmas', or 'csds'

let provincesGeo = null;

// --- Drill-down state ---
let drilldownMode = false;
let drilldownCmaCode = null;
let drilldownMetCode = null;
let drilldownSublevel = 'zones'; // 'zones' or 'nbhd'
let drilldownGeoCache = {}; // met_code -> { zones: geojson, nbhd: geojson }
let zonesIndex = null; // loaded on demand

// --- DOM Elements ---
const searchInput = document.getElementById('geo-search');
const autocompleteList = document.getElementById('autocomplete-list');
const searchBtn = document.getElementById('search-btn');
const resultsEl = document.getElementById('results');
const errorEl = document.getElementById('error');
const loadingEl = document.getElementById('loading');
const mapSection = document.getElementById('map-section');
const yearSlider = document.getElementById('year-slider');
const yearDisplay = document.getElementById('year-display');
const playBtn = document.getElementById('play-btn');
const backBtn = document.getElementById('back-to-map');
const layerProvBtn = document.getElementById('layer-provinces');
const layerCmaBtn = document.getElementById('layer-cmas');
const layerCsdBtn = document.getElementById('layer-csds');
const drilldownBar = document.getElementById('drilldown-bar');
const drilldownBackBtn = document.getElementById('drilldown-back');
const drilldownTitle = document.getElementById('drilldown-title');
const sublevelZonesBtn = document.getElementById('sublevel-zones');
const sublevelNbhdBtn = document.getElementById('sublevel-nbhd');

const PROVINCES_TOPO_URL = 'https://raw.githubusercontent.com/codeforamerica/click_that_hood/master/public/data/canada.geojson';

// =============================================================
// Initialization
// =============================================================

async function init() {
    try {
        // Load local data first (required)
        const [startsResp, geoListResp] = await Promise.all([
            fetch('data/starts_data.json').then(r => {
                if (!r.ok) throw new Error('starts_data.json: ' + r.status);
                return r.json();
            }),
            fetch('data/geo_list.json').then(r => {
                if (!r.ok) throw new Error('geo_list.json: ' + r.status);
                return r.json();
            })
        ]);

        startsData = startsResp;
        geoList = geoListResp;

        // Province boundaries (optional — map works without them)
        try {
            provincesGeo = await fetch(PROVINCES_TOPO_URL).then(r => r.json());
        } catch (e) {
            console.warn('Could not load province boundaries:', e);
        }

        const years = startsData.meta.years;
        if (years && years.length > 0) {
            yearSlider.min = years[0];
            yearSlider.max = years[years.length - 1];
            yearSlider.value = years[years.length - 1];
            selectedYear = years[years.length - 1];
            yearDisplay.textContent = selectedYear;
        }

        loadingEl.classList.add('hidden');
        mapSection.classList.remove('hidden');

        initMap();
        setupEventListeners();
        checkHash();
    } catch (err) {
        console.error('Init error:', err);
        loadingEl.classList.add('hidden');
        showError('Failed to load data. Please refresh the page. (If opening directly, use a local server instead.)');
    }
}

// =============================================================
// Map
// =============================================================

function initMap() {
    map = L.map('map', {
        center: [58, -96],
        zoom: 3,
        minZoom: 3,
        maxZoom: 10,
        scrollWheelZoom: true,
        attributionControl: false
    });

    L.tileLayer('https://{s}.basemaps.cartocdn.com/light_nolabels/{z}/{x}/{y}{r}.png', {
        maxZoom: 19
    }).addTo(map);

    infoControl = L.control({ position: 'topright' });
    infoControl.onAdd = function() {
        this._div = L.DomUtil.create('div', 'info-box');
        this.update();
        return this._div;
    };
    infoControl.update = function(props) {
        if (!props) {
            this._div.innerHTML = '<em>Hover over an area</em>';
            return;
        }
        if (props.isZone) {
            // Zone/neighbourhood info (no per_1k, just counts)
            let html = `<h4>${props.name}</h4>`;
            html += `<span class="info-value">${props.total.toLocaleString()}</span> total starts`;
            if (props.single > 0 || props.apartment > 0) {
                html += `<br><span style="font-size:0.8rem;color:#666">`;
                html += `S:${props.single} Se:${props.semi} R:${props.row} A:${props.apartment}`;
                html += `</span>`;
            }
            this._div.innerHTML = html;
        } else {
            this._div.innerHTML = `<h4>${props.name}</h4>` +
                `<span class="info-value">${props.per1k}</span> starts per 1K` +
                `<br><span class="info-class">${props.classification}</span>`;
        }
    };
    infoControl.addTo(map);

    renderMap();
}

function renderMap() {
    if (geoLayer) { map.removeLayer(geoLayer); geoLayer = null; }
    if (contextLayer) { map.removeLayer(contextLayer); contextLayer = null; }

    if (drilldownMode) {
        renderDrilldownMap();
        return;
    }

    if (currentMapLayer === 'provinces') {
        renderProvinceMap();
    } else if (currentMapLayer === 'cmas') {
        renderCircleMap('CMA_');
    } else {
        renderCircleMap('CSD_');
    }
}

function renderProvinceMap() {
    if (!provincesGeo) return;

    geoLayer = L.geoJSON(provincesGeo, {
        style: styleProvinceFeature,
        onEachFeature: onEachProvinceFeature
    }).addTo(map);

    map.setView([56, -96], 3);
}

function renderCircleMap(prefix) {
    // Show province outlines as context
    if (provincesGeo) {
        contextLayer = L.geoJSON(provincesGeo, {
            style: { fillColor: '#f5f5f5', fillOpacity: 0.3, color: '#ccc', weight: 1 },
            interactive: false
        }).addTo(map);
    }

    const geos = Object.entries(startsData.geographies)
        .filter(([id]) => id.startsWith(prefix));

    const markers = [];
    for (const [id, geo] of geos) {
        const coords = getGeoCoords(id, geo);
        if (!coords) continue;

        const ts = geo.time_series[String(selectedYear)];
        if (!ts) continue;

        // Dynamic color based on selected year's ratio to national avg
        const natAvg = startsData.meta.national_avg[String(selectedYear)] || 1;
        const ratio = natAvg > 0 ? (ts.per_1k / natAvg) : 1;
        const color = getColor(ratio);

        // CSDs get smaller circles than CMAs
        const isCsd = prefix === 'CSD_';
        const baseRadius = isCsd
            ? Math.max(5, Math.min(15, Math.sqrt(ts.total) / 4))
            : Math.max(8, Math.min(25, Math.sqrt(ts.total) / 3));

        const circle = L.circleMarker(coords, {
            radius: baseRadius,
            fillColor: color,
            fillOpacity: 0.8,
            color: '#fff',
            weight: isCsd ? 1.5 : 2
        });

        circle.geoId = id;
        circle.on('mouseover', function() {
            infoControl.update({
                name: geo.name,
                per1k: ts.per_1k,
                classification: geo.classification
            });
            this.setStyle({ weight: 3, color: '#333' });
        });
        circle.on('mouseout', function() {
            infoControl.update();
            this.setStyle({ weight: isCsd ? 1.5 : 2, color: '#fff' });
        });
        circle.on('click', function(e) {
            // For CMAs, try drill-down; for CSDs, show detail
            if (prefix === 'CMA_') {
                enterDrilldown(id.replace('CMA_', ''), geo.name);
            } else {
                selectGeo(id);
            }
        });

        markers.push(circle);
    }

    geoLayer = L.layerGroup(markers).addTo(map);
    map.setView([56, -96], 3);
}

// =============================================================
// Drill-down into CMA zones/neighbourhoods
// =============================================================

async function loadZonesIndex() {
    if (zonesIndex) return zonesIndex;
    try {
        zonesIndex = await fetch('data/zones/index.json').then(r => r.json());
    } catch (e) {
        console.warn('Zones index not available:', e);
        zonesIndex = { cma_to_met: {}, zones: {} };
    }
    return zonesIndex;
}

async function loadDrilldownGeo(metCode, sublevel) {
    const cacheKey = `${metCode}_${sublevel}`;
    if (drilldownGeoCache[cacheKey]) return drilldownGeoCache[cacheKey];

    const suffix = sublevel === 'zones' ? '_zones' : '_nbhd';
    try {
        const geo = await fetch(`data/zones/${metCode}${suffix}.geojson`).then(r => r.json());
        drilldownGeoCache[cacheKey] = geo;
        return geo;
    } catch (e) {
        console.warn(`Could not load ${cacheKey}:`, e);
        return null;
    }
}

async function enterDrilldown(cmaCode, cmaName) {
    const idx = await loadZonesIndex();
    const metCode = idx.cma_to_met[cmaCode];
    if (!metCode || !idx.zones[metCode] || !idx.zones[metCode].has_zones) {
        // No zone data; fall back to showing detail
        selectGeo('CMA_' + cmaCode);
        return;
    }

    drilldownMode = true;
    drilldownCmaCode = cmaCode;
    drilldownMetCode = metCode;
    drilldownSublevel = 'zones';

    // Show drill-down bar, hide layer toggle
    drilldownBar.classList.remove('hidden');
    drilldownTitle.textContent = cmaName;
    document.querySelector('.layer-toggle').classList.add('hidden');
    sublevelZonesBtn.classList.add('active');
    sublevelNbhdBtn.classList.remove('active');

    // Check if nbhd is available
    if (idx.zones[metCode].has_nbhd) {
        sublevelNbhdBtn.style.display = '';
    } else {
        sublevelNbhdBtn.style.display = 'none';
    }

    renderMap();
}

function exitDrilldown() {
    drilldownMode = false;
    drilldownCmaCode = null;
    drilldownMetCode = null;

    drilldownBar.classList.add('hidden');
    document.querySelector('.layer-toggle').classList.remove('hidden');

    // Return to CMA view
    currentMapLayer = 'cmas';
    document.querySelectorAll('.layer-btn').forEach(b => b.classList.remove('active'));
    layerCmaBtn.classList.add('active');

    renderMap();
}

async function renderDrilldownMap() {
    const geoData = await loadDrilldownGeo(drilldownMetCode, drilldownSublevel);
    if (!geoData || !geoData.features) {
        exitDrilldown();
        return;
    }

    // Province outlines as context
    if (provincesGeo) {
        contextLayer = L.geoJSON(provincesGeo, {
            style: { fillColor: '#f5f5f5', fillOpacity: 0.3, color: '#ccc', weight: 1 },
            interactive: false
        }).addTo(map);
    }

    const yearStr = String(selectedYear);

    // Find max total for this CMA in this year to set color scale
    let maxTotal = 1;
    for (const feature of geoData.features) {
        const total = feature.properties[`y${yearStr}_total`] || 0;
        if (total > maxTotal) maxTotal = total;
    }

    geoLayer = L.geoJSON(geoData, {
        style: function(feature) {
            const total = feature.properties[`y${yearStr}_total`] || 0;
            // Color by relative magnitude within CMA
            const ratio = total / maxTotal;
            return {
                fillColor: getZoneColor(ratio),
                fillOpacity: 0.75,
                color: '#fff',
                weight: 2
            };
        },
        onEachFeature: function(feature, layer) {
            const p = feature.properties;
            const total = p[`y${yearStr}_total`] || 0;
            const single = p[`y${yearStr}_single`] || 0;
            const semi = p[`y${yearStr}_semi`] || 0;
            const row = p[`y${yearStr}_row`] || 0;
            const apartment = p[`y${yearStr}_apartment`] || 0;

            layer.on('mouseover', function(e) {
                e.target.setStyle({ weight: 3, color: '#333', fillOpacity: 0.9 });
                infoControl.update({
                    isZone: true,
                    name: p.name,
                    total, single, semi, row, apartment
                });
            });
            layer.on('mouseout', function(e) {
                geoLayer.resetStyle(e.target);
                infoControl.update();
            });
            layer.on('click', function() {
                // Show the parent CMA detail
                selectGeo('CMA_' + drilldownCmaCode);
            });
        }
    }).addTo(map);

    // Fit map to zone bounds (slight delay to ensure rendering)
    if (geoLayer.getBounds().isValid()) {
        map.invalidateSize();
        setTimeout(() => {
            map.fitBounds(geoLayer.getBounds(), { padding: [30, 30], maxZoom: 12 });
        }, 100);
    }
}

// Color scale for zone magnitude (0 = low, 1 = highest in CMA)
function getZoneColor(ratio) {
    if (ratio < 0.05) return '#fef2f2';
    if (ratio < 0.15) return '#fca5a5';
    if (ratio < 0.3) return '#f97316';
    if (ratio < 0.5) return '#eab308';
    if (ratio < 0.7) return '#86efac';
    if (ratio < 0.85) return '#5eead4';
    return '#0d9488';
}

// Get coordinates for any geography
function getGeoCoords(id, geo) {
    // CSDs may have lat/lng embedded in data
    if (geo.lat && geo.lng) {
        return [geo.lat, geo.lng];
    }
    // CMAs use the hardcoded lookup
    if (id.startsWith('CMA_')) {
        return getCmaCoords(geo.name, geo.province_code);
    }
    return null;
}

// Map province names from GeoJSON to our geo_codes
function getProvinceGeoId(featureName) {
    const nameMap = {
        'Alberta': 'PR_48', 'British Columbia': 'PR_59',
        'Manitoba': 'PR_46', 'New Brunswick': 'PR_13',
        'Newfoundland and Labrador': 'PR_10', 'Nova Scotia': 'PR_12',
        'Northwest Territories': 'PR_61', 'Nunavut': 'PR_62',
        'Ontario': 'PR_35', 'Prince Edward Island': 'PR_11',
        'Quebec': 'PR_24', 'Québec': 'PR_24',
        'Saskatchewan': 'PR_47', 'Yukon': 'PR_60', 'Yukon Territory': 'PR_60'
    };
    return nameMap[featureName] || null;
}

function styleProvinceFeature(feature) {
    const name = feature.properties.name || feature.properties.NAME || feature.properties.PRENAME || '';
    const geoId = getProvinceGeoId(name);

    if (!geoId || !startsData.geographies[geoId]) {
        return { fillColor: '#f5f5f5', fillOpacity: 0.5, color: '#ccc', weight: 1 };
    }

    const geo = startsData.geographies[geoId];
    const ts = geo.time_series[String(selectedYear)];
    if (!ts) {
        return { fillColor: '#f5f5f5', fillOpacity: 0.5, color: '#ccc', weight: 1 };
    }

    // Use dynamic ratio-based color for the selected year
    const natAvg = startsData.meta.national_avg[String(selectedYear)] || 1;
    const ratio = natAvg > 0 ? (ts.per_1k / natAvg) : 1;

    return {
        fillColor: getColor(ratio),
        fillOpacity: 0.75,
        color: '#fff',
        weight: 2
    };
}

function onEachProvinceFeature(feature, layer) {
    const name = feature.properties.name || feature.properties.NAME || feature.properties.PRENAME || '';
    const geoId = getProvinceGeoId(name);

    layer.on('mouseover', function(e) {
        e.target.setStyle({ weight: 3, color: '#333', fillOpacity: 0.9 });
        if (geoId && startsData.geographies[geoId]) {
            const geo = startsData.geographies[geoId];
            const ts = geo.time_series[String(selectedYear)];
            infoControl.update({
                name: geo.name,
                per1k: ts ? ts.per_1k : 'N/A',
                classification: geo.classification
            });
        }
    });

    layer.on('mouseout', function(e) {
        geoLayer.resetStyle(e.target);
        infoControl.update();
    });

    layer.on('click', function() {
        if (geoId) selectGeo(geoId);
    });
}

// =============================================================
// Color Scale
// =============================================================

function getColor(ratio) {
    // Thresholds aligned with classification bands
    if (ratio < 0.5) return '#b91c1c';      // Underbuilding (deep red)
    if (ratio < 0.65) return '#ef4444';      // Below Average - low (red)
    if (ratio < 0.8) return '#fca5a5';       // Below Average - high (light red)
    if (ratio < 0.9) return '#e8d5d5';       // On Pace - slightly below (warm grey)
    if (ratio <= 1.1) return '#d4d4d4';      // On Pace - centre (neutral grey)
    if (ratio <= 1.2) return '#c4ddd9';      // On Pace - slightly above (cool grey)
    if (ratio <= 1.6) return '#5eead4';      // Building Boom - low (light teal)
    if (ratio <= 2.0) return '#14b8a6';      // Building Boom - high (teal)
    return '#0d9488';                         // Surge (deep teal)
}

// Color based on classification (consistent with badge)
function getClassColor(classification) {
    const map = {
        'Underbuilding': '#b91c1c',
        'Below Average': '#ef4444',
        'On Pace': '#d4d4d4',
        'Building Boom': '#5eead4',
        'Surge': '#0d9488'
    };
    return map[classification] || '#f5f5f5';
}

// =============================================================
// CMA Coordinates (approximate city centres)
// =============================================================

function getCmaCoords(name, provCode) {
    const coords = {
        "St. John's": [47.56, -52.71],
        "Halifax": [44.65, -63.57],
        "Moncton": [46.09, -64.77],
        "Saint John": [45.27, -66.06],
        "Saguenay": [48.43, -71.07],
        "Québec": [46.81, -71.21],
        "Quebec": [46.81, -71.21],
        "Sherbrooke": [45.40, -71.89],
        "Trois-Rivières": [46.34, -72.54],
        "Montréal": [45.50, -73.57],
        "Montreal": [45.50, -73.57],
        "Ottawa - Gatineau": [45.42, -75.69],
        "Ottawa-Gatineau": [45.42, -75.69],
        "Ottawa - Gatineau (Ont.)": [45.42, -75.69],
        "Ottawa - Gatineau (Que.)": [45.42, -75.69],
        "Kingston": [44.23, -76.49],
        "Belleville - Quinte West": [44.16, -77.38],
        "Peterborough": [44.30, -78.32],
        "Oshawa": [43.90, -78.85],
        "Toronto": [43.65, -79.38],
        "Hamilton": [43.26, -79.87],
        "St. Catharines - Niagara": [43.16, -79.24],
        "St. Catharines-Niagara": [43.16, -79.24],
        "Kitchener - Cambridge - Waterloo": [43.45, -80.48],
        "Kitchener-Cambridge-Waterloo": [43.45, -80.48],
        "Brantford": [43.14, -80.26],
        "Guelph": [43.55, -80.25],
        "London": [42.98, -81.25],
        "Windsor": [42.30, -83.04],
        "Barrie": [44.39, -79.69],
        "Greater Sudbury": [46.49, -81.00],
        "Thunder Bay": [48.38, -89.25],
        "Winnipeg": [49.90, -97.14],
        "Regina": [50.45, -104.62],
        "Saskatoon": [52.13, -106.67],
        "Lethbridge": [49.69, -112.83],
        "Calgary": [51.05, -114.07],
        "Edmonton": [53.55, -113.49],
        "Kelowna": [49.88, -119.49],
        "Abbotsford - Mission": [49.05, -122.30],
        "Abbotsford-Mission": [49.05, -122.30],
        "Vancouver": [49.28, -123.12],
        "Victoria": [48.43, -123.37],
        "Nanaimo": [49.17, -123.94],
        "Kamloops": [50.67, -120.33],
        "Chilliwack": [49.17, -121.95],
        "Fredericton": [45.96, -66.64],
        "Charlottetown": [46.24, -63.13],
        "Drummondville": [45.88, -72.48],
        "Granby": [45.40, -72.73],
        "Saint-Hyacinthe": [45.63, -72.96],
        "Joliette": [46.02, -73.45],
        "Rimouski": [48.45, -68.52],
        "Rivière-du-Loup": [47.83, -69.53],
        "Rouyn-Noranda": [48.24, -79.02],
        "Val-d'Or": [48.10, -77.78],
        "Alma": [48.55, -71.65],
        "Shawinigan": [46.57, -72.75],
        "Thetford Mines": [46.10, -71.32],
        "Red Deer": [52.27, -113.81],
        "Medicine Hat": [50.04, -110.68],
        "Wood Buffalo": [56.73, -111.38],
        "Grande Prairie": [55.17, -118.80],
        "Prince George": [53.92, -122.75],
        "Prince Albert": [53.20, -105.75],
        "Moose Jaw": [50.40, -105.53],
        "Brandon": [49.84, -99.95],
        "Bathurst": [47.62, -65.65],
        "Miramichi": [47.03, -65.47],
        "Campbellton": [48.01, -66.67],
        "Edmundston": [47.37, -68.33],
        "Cape Breton": [46.14, -60.19],
        "New Glasgow": [45.59, -62.65],
        "Truro": [45.36, -63.28],
        "Kentville": [45.08, -64.50],
        "Corner Brook": [48.95, -57.95],
        "Bay Roberts": [47.60, -53.26],
        "Grand Falls-Windsor": [48.93, -55.67],
        "Yellowknife": [62.45, -114.37],
        "Whitehorse": [60.72, -135.05]
    };

    if (coords[name]) return coords[name];
    for (const [key, val] of Object.entries(coords)) {
        if (name.includes(key) || key.includes(name)) return val;
    }
    return null;
}

// =============================================================
// Geography Selection & Detail Panel
// =============================================================

function selectGeo(geoId) {
    if (!startsData.geographies[geoId]) {
        showError('No data available for this area.');
        return;
    }

    selectedGeoId = geoId;
    hideError();
    displayResults(geoId);
    updateHash(geoId);
}

function getTypeLabel(type) {
    switch (type) {
        case 'province': return 'Province';
        case 'cma': return 'Metro Area (CMA)';
        case 'csd': return 'Municipality (CSD)';
        default: return type.toUpperCase();
    }
}

function displayResults(geoId) {
    const geo = startsData.geographies[geoId];
    const years = Object.keys(geo.time_series).sort();
    const latestYear = years[years.length - 1];
    const latest = geo.time_series[latestYear];

    // Title
    document.getElementById('geo-title').textContent = `${geo.name} (${getTypeLabel(geo.type)})`;

    // Hero value
    document.getElementById('hero-value').textContent = latest.per_1k.toFixed(1);

    // Classification badge
    const badge = document.getElementById('classification-badge');
    badge.textContent = geo.classification;
    badge.className = 'classification-badge ' + getBadgeClass(geo.classification);

    // Percentile
    const pctFill = document.getElementById('percentile-fill');
    pctFill.style.width = geo.percentile + '%';
    document.getElementById('percentile-text').textContent =
        `${geo.percentile}th percentile among all areas`;

    // Stats cards
    document.getElementById('stat-total').textContent = latest.total.toLocaleString();
    document.getElementById('stat-total-sub').textContent = `in ${latestYear}`;

    document.getElementById('stat-peak').textContent = geo.peak_per_1k.toFixed(1);
    document.getElementById('stat-peak-sub').textContent = `per 1K in ${geo.peak_year}`;

    document.getElementById('stat-streak').textContent =
        geo.consecutive_under > 0 ? `${geo.consecutive_under} yr` : '0 yr';
    document.getElementById('stat-streak-sub').textContent =
        geo.consecutive_under > 0 ? 'below national avg' : 'at or above avg';

    // Needs-based stats
    if (geo.target_per_1k) {
        document.getElementById('stat-target').textContent = geo.target_per_1k.toFixed(1);
        document.getElementById('stat-target-sub').textContent = 'starts per 1K needed';

        const gapEl = document.getElementById('stat-gap');
        const gap = geo.annual_gap || 0;
        if (gap > 0) {
            gapEl.textContent = `−${Math.abs(gap).toLocaleString()}`;
            gapEl.className = 'stat-value gap-deficit';
            document.getElementById('stat-gap-sub').textContent = 'units short per year';
        } else if (gap < 0) {
            gapEl.textContent = `+${Math.abs(gap).toLocaleString()}`;
            gapEl.className = 'stat-value gap-surplus';
            document.getElementById('stat-gap-sub').textContent = 'surplus units per year';
        } else {
            gapEl.textContent = '0';
            gapEl.className = 'stat-value';
            document.getElementById('stat-gap-sub').textContent = 'balanced';
        }

        document.getElementById('stat-popgrowth').textContent =
            `${geo.pop_growth_rate >= 0 ? '+' : ''}${geo.pop_growth_rate}%`;
        document.getElementById('stat-popgrowth-sub').textContent = 'annual pop. growth (5yr)';

        document.querySelector('.needs-row').classList.remove('hidden');
    } else {
        document.querySelector('.needs-row').classList.add('hidden');
    }

    // Charts
    renderTimeSeriesChart(geo);
    renderBreakdownChart(geo);

    // Insight
    renderInsight(geo, latestYear);

    // Small population notice
    const notice = document.getElementById('small-pop-notice');
    if (geo.small_pop) {
        notice.classList.remove('hidden');
    } else {
        notice.classList.add('hidden');
    }

    resultsEl.classList.remove('hidden');
    resultsEl.scrollIntoView({ behavior: 'smooth', block: 'start' });
}

function getBadgeClass(classification) {
    const map = {
        'Surge': 'badge-surge',
        'Building Boom': 'badge-boom',
        'On Pace': 'badge-pace',
        'Below Average': 'badge-below',
        'Underbuilding': 'badge-under'
    };
    return map[classification] || 'badge-pace';
}

// =============================================================
// Charts
// =============================================================

function renderTimeSeriesChart(geo) {
    const years = Object.keys(geo.time_series).sort();
    const geoValues = years.map(y => geo.time_series[y].per_1k);
    const natValues = years.map(y => startsData.meta.national_avg[y] || null);

    const ctx = document.getElementById('time-series-chart').getContext('2d');
    if (timeSeriesChart) timeSeriesChart.destroy();

    // Add needs target line if available
    const datasets = [
        {
            label: geo.name,
            data: geoValues,
            borderColor: '#0d9488',
            backgroundColor: 'rgba(13, 148, 136, 0.1)',
            fill: false,
            tension: 0.3,
            pointRadius: 3,
            pointHoverRadius: 6,
            borderWidth: 2.5
        },
        {
            label: 'National Avg',
            data: natValues,
            borderColor: '#9ca3af',
            borderDash: [6, 4],
            fill: false,
            tension: 0.3,
            pointRadius: 0,
            borderWidth: 2
        }
    ];

    if (geo.target_per_1k) {
        datasets.push({
            label: 'Needs Target',
            data: years.map(() => geo.target_per_1k),
            borderColor: '#ef4444',
            borderDash: [3, 3],
            fill: false,
            tension: 0,
            pointRadius: 0,
            borderWidth: 1.5
        });
    }

    timeSeriesChart = new Chart(ctx, {
        type: 'line',
        data: {
            labels: years,
            datasets: datasets
        },
        options: {
            responsive: true,
            maintainAspectRatio: false,
            interaction: { mode: 'index', intersect: false },
            plugins: {
                legend: { display: true, position: 'top', labels: { usePointStyle: true, boxWidth: 8 } },
                tooltip: {
                    callbacks: {
                        label: ctx => `${ctx.dataset.label}: ${ctx.parsed.y.toFixed(1)} per 1K`
                    }
                }
            },
            scales: {
                x: { grid: { display: false } },
                y: {
                    beginAtZero: true,
                    title: { display: true, text: 'Starts per 1,000' }
                }
            }
        }
    });
}

function renderBreakdownChart(geo) {
    const years = Object.keys(geo.time_series).sort();
    const singles = years.map(y => geo.time_series[y].single || 0);
    const semis = years.map(y => geo.time_series[y].semi || 0);
    const rows = years.map(y => geo.time_series[y].row || 0);
    const apartments = years.map(y => geo.time_series[y].apartment || 0);

    // Check if we have granular data (semi/row/apt) or just single/multiple
    const hasGranular = semis.some(v => v > 0) || rows.some(v => v > 0) || apartments.some(v => v > 0);

    const ctx = document.getElementById('breakdown-chart').getContext('2d');
    if (breakdownChart) breakdownChart.destroy();

    let datasets;
    if (hasGranular) {
        datasets = [
            {
                label: 'Single-Detached',
                data: singles,
                backgroundColor: '#99f6e4',
                borderRadius: 2
            },
            {
                label: 'Semi-Detached',
                data: semis,
                backgroundColor: '#5eead4',
                borderRadius: 2
            },
            {
                label: 'Row',
                data: rows,
                backgroundColor: '#2dd4bf',
                borderRadius: 2
            },
            {
                label: 'Apartment',
                data: apartments,
                backgroundColor: '#0d9488',
                borderRadius: 2
            }
        ];
    } else {
        // Fallback: compute multiples from total - single
        const multiples = years.map(y => {
            const ts = geo.time_series[y];
            return (ts.total || 0) - (ts.single || 0);
        });
        datasets = [
            {
                label: 'Single-Detached',
                data: singles,
                backgroundColor: '#5eead4',
                borderRadius: 2
            },
            {
                label: 'Multiple Units',
                data: multiples,
                backgroundColor: '#0d9488',
                borderRadius: 2
            }
        ];
    }

    breakdownChart = new Chart(ctx, {
        type: 'bar',
        data: { labels: years, datasets },
        options: {
            responsive: true,
            maintainAspectRatio: false,
            plugins: {
                legend: {
                    display: true,
                    position: 'bottom',
                    labels: { usePointStyle: true, boxWidth: 10, padding: 15, font: { size: 11 } }
                },
                tooltip: {
                    callbacks: {
                        label: ctx => `${ctx.dataset.label}: ${ctx.parsed.y.toLocaleString()} units`
                    }
                }
            },
            scales: {
                x: { stacked: true, grid: { display: false } },
                y: {
                    stacked: true,
                    beginAtZero: true,
                    title: { display: true, text: 'Total Starts' },
                    ticks: {
                        callback: v => v >= 1000 ? (v / 1000).toFixed(0) + 'K' : v
                    }
                }
            }
        }
    });
}

// =============================================================
// Insight Text
// =============================================================

function renderInsight(geo, latestYear) {
    const callout = document.getElementById('insight-callout');
    const latest = geo.time_series[latestYear];
    const natAvg = startsData.meta.national_avg[latestYear] || 0;
    const ratio = natAvg > 0 ? (latest.per_1k / natAvg) : 1;
    const pctOfAvg = Math.round(ratio * 100);

    // Use needs-based data if available
    const hasNeeds = !!geo.target_per_1k;
    const gapUnits = geo.annual_gap || 0;
    const growthPct = geo.pop_growth_rate || 0;

    let text = '';
    let cssClass = 'insight-pace';

    if (geo.classification === 'Surge') {
        text = `${geo.name} is in a housing surge, building at ${pctOfAvg}% of the national average rate. ` +
            `With ${latest.per_1k.toFixed(1)} starts per 1,000 residents, construction is well above the national pace.`;
        if (hasNeeds && gapUnits < 0) {
            text += ` The area is producing roughly ${Math.abs(gapUnits).toLocaleString()} more units per year than its growth-based need.`;
        }
        cssClass = 'insight-surge';
    } else if (geo.classification === 'Building Boom') {
        text = `${geo.name} is experiencing a building boom at ${pctOfAvg}% of the national average. ` +
            `Housing starts are outpacing most of the country.`;
        if (hasNeeds && gapUnits < 0) {
            text += ` Building approximately ${Math.abs(gapUnits).toLocaleString()} surplus units per year above its needs target.`;
        }
        cssClass = 'insight-boom';
    } else if (geo.classification === 'On Pace') {
        text = `${geo.name} is roughly on pace with the national average at ${pctOfAvg}%. `;
        if (hasNeeds) {
            if (gapUnits > 0) {
                text += `However, based on ${growthPct > 0 ? growthPct + '% annual population growth' : 'replacement needs'}, the area still needs about ${gapUnits.toLocaleString()} more units per year.`;
            } else {
                text += `Housing starts are meeting both the national benchmark and local growth needs.`;
            }
        } else {
            text += `Housing starts are keeping up with population trends.`;
        }
        cssClass = 'insight-pace';
    } else if (geo.classification === 'Below Average') {
        text = `${geo.name} is building below the national average at ${pctOfAvg}%. `;
        if (hasNeeds && gapUnits > 0) {
            text += `Based on its ${growthPct > 0 ? growthPct + '% annual population growth' : 'demographics'}, the area needs approximately ${gapUnits.toLocaleString()} more housing starts per year to meet demand.`;
        } else {
            text += `Housing starts are lagging behind the national pace.`;
        }
        cssClass = 'insight-below';
    } else if (geo.classification === 'Underbuilding') {
        text = `${geo.name} is significantly underbuilding at just ${pctOfAvg}% of the national average. `;
        if (hasNeeds && gapUnits > 0) {
            text += `The area needs roughly ${gapUnits.toLocaleString()} additional housing starts per year — a gap driven by ${growthPct > 0 ? growthPct + '% annual population growth' : 'replacement needs'} and insufficient construction.`;
        } else {
            text += `New housing construction is falling well short of population needs.`;
        }
        cssClass = 'insight-under';
    }

    if (geo.consecutive_under >= 5) {
        text += ` This area has been below the national average for ${geo.consecutive_under} consecutive years.`;
    }

    callout.className = 'insight-callout ' + cssClass;
    callout.innerHTML = `<p class="insight-text">${text}</p>`;
}

// =============================================================
// Search & Autocomplete
// =============================================================

function setupSearch() {
    searchInput.addEventListener('input', handleSearchInput);
    searchInput.addEventListener('keydown', handleAutocompleteKeydown);
    searchBtn.addEventListener('click', handleSearchClick);

    document.addEventListener('click', (e) => {
        if (!e.target.closest('.input-group')) {
            autocompleteList.classList.remove('active');
        }
    });
}

function handleSearchInput(e) {
    const query = e.target.value.trim().toLowerCase();
    if (query.length < 2) {
        autocompleteList.classList.remove('active');
        return;
    }
    showAutocomplete(query);
}

function showAutocomplete(query) {
    const matches = geoList
        .filter(g => g.name.toLowerCase().includes(query))
        .slice(0, 12);

    if (matches.length === 0) {
        autocompleteList.classList.remove('active');
        return;
    }

    autocompleteList.innerHTML = matches.map((g, i) => {
        const typeLabel = getTypeLabel(g.type);
        const provLabel = g.type !== 'province' && g.province ? `, ${g.province}` : '';
        return `<div class="autocomplete-item" data-index="${i}" data-geo="${g.id}">
            <span class="geo-name">${g.name}${provLabel}</span>
            <span class="geo-type">${typeLabel}</span>
        </div>`;
    }).join('');

    autocompleteList.classList.add('active');

    autocompleteList.querySelectorAll('.autocomplete-item').forEach(item => {
        item.addEventListener('click', () => {
            const geoId = item.dataset.geo;
            searchInput.value = item.querySelector('.geo-name').textContent;
            autocompleteList.classList.remove('active');
            selectGeo(geoId);
        });
    });
}

function handleAutocompleteKeydown(e) {
    const items = autocompleteList.querySelectorAll('.autocomplete-item');
    if (items.length === 0) return;

    let selected = autocompleteList.querySelector('.autocomplete-item.selected');
    let idx = selected ? parseInt(selected.dataset.index) : -1;

    if (e.key === 'ArrowDown') {
        e.preventDefault();
        idx = Math.min(idx + 1, items.length - 1);
    } else if (e.key === 'ArrowUp') {
        e.preventDefault();
        idx = Math.max(idx - 1, 0);
    } else if (e.key === 'Enter') {
        e.preventDefault();
        if (selected) selected.click();
        return;
    } else if (e.key === 'Escape') {
        autocompleteList.classList.remove('active');
        return;
    } else {
        return;
    }

    items.forEach(it => it.classList.remove('selected'));
    if (items[idx]) items[idx].classList.add('selected');
}

function handleSearchClick() {
    const query = searchInput.value.trim().toLowerCase();
    if (!query) return;

    const match = geoList.find(g => g.name.toLowerCase() === query);
    if (match) {
        selectGeo(match.id);
    } else {
        const partial = geoList.find(g => g.name.toLowerCase().includes(query));
        if (partial) selectGeo(partial.id);
    }
}

// =============================================================
// Year Slider & Play
// =============================================================

function setupSlider() {
    yearSlider.addEventListener('input', () => {
        selectedYear = parseInt(yearSlider.value);
        yearDisplay.textContent = selectedYear;
        renderMap();
    });

    playBtn.addEventListener('click', togglePlay);
}

function togglePlay() {
    if (playInterval) {
        clearInterval(playInterval);
        playInterval = null;
        playBtn.classList.remove('playing');
        playBtn.innerHTML = '&#9654;';
        return;
    }

    playBtn.classList.add('playing');
    playBtn.innerHTML = '&#9646;&#9646;';

    const minYear = parseInt(yearSlider.min);
    const maxYear = parseInt(yearSlider.max);

    if (selectedYear >= maxYear) {
        selectedYear = minYear;
        yearSlider.value = selectedYear;
        yearDisplay.textContent = selectedYear;
        renderMap();
    }

    playInterval = setInterval(() => {
        selectedYear++;
        if (selectedYear > maxYear) {
            clearInterval(playInterval);
            playInterval = null;
            playBtn.classList.remove('playing');
            playBtn.innerHTML = '&#9654;';
            return;
        }
        yearSlider.value = selectedYear;
        yearDisplay.textContent = selectedYear;
        renderMap();
    }, 400);
}

// =============================================================
// Layer Toggle
// =============================================================

function setupLayerToggle() {
    const allBtns = [layerProvBtn, layerCmaBtn, layerCsdBtn].filter(Boolean);

    function setLayer(layer) {
        if (currentMapLayer === layer) return;
        currentMapLayer = layer;
        allBtns.forEach(btn => btn.classList.remove('active'));
        if (layer === 'provinces') layerProvBtn.classList.add('active');
        else if (layer === 'cmas') layerCmaBtn.classList.add('active');
        else if (layer === 'csds' && layerCsdBtn) layerCsdBtn.classList.add('active');
        renderMap();
    }

    layerProvBtn.addEventListener('click', () => setLayer('provinces'));
    layerCmaBtn.addEventListener('click', () => setLayer('cmas'));
    if (layerCsdBtn) {
        layerCsdBtn.addEventListener('click', () => setLayer('csds'));
    }
}

// =============================================================
// Event Listeners
// =============================================================

function setupEventListeners() {
    setupSearch();
    setupSlider();
    setupLayerToggle();

    document.querySelectorAll('.example-btn').forEach(btn => {
        btn.addEventListener('click', () => {
            const geoId = btn.dataset.geo;
            selectGeo(geoId);
        });
    });

    backBtn.addEventListener('click', () => {
        resultsEl.classList.add('hidden');
        selectedGeoId = null;
        window.location.hash = '';
        mapSection.scrollIntoView({ behavior: 'smooth' });
    });

    // Drill-down controls
    drilldownBackBtn.addEventListener('click', exitDrilldown);

    sublevelZonesBtn.addEventListener('click', () => {
        if (drilldownSublevel === 'zones') return;
        drilldownSublevel = 'zones';
        sublevelZonesBtn.classList.add('active');
        sublevelNbhdBtn.classList.remove('active');
        renderMap();
    });

    sublevelNbhdBtn.addEventListener('click', () => {
        if (drilldownSublevel === 'nbhd') return;
        drilldownSublevel = 'nbhd';
        sublevelNbhdBtn.classList.add('active');
        sublevelZonesBtn.classList.remove('active');
        renderMap();
    });
}

// =============================================================
// URL Hash
// =============================================================

function checkHash() {
    const hash = window.location.hash.replace('#', '');
    if (hash && startsData.geographies[hash]) {
        selectGeo(hash);
    }
}

function updateHash(geoId) {
    window.location.hash = geoId;
}

// =============================================================
// Error Handling
// =============================================================

function showError(msg) {
    errorEl.textContent = msg;
    errorEl.classList.remove('hidden');
}

function hideError() {
    errorEl.classList.add('hidden');
}

// =============================================================
// Launch
// =============================================================

document.addEventListener('DOMContentLoaded', init);
