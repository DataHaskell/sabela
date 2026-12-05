// ── Countries and territories ────────────────────────────────────
// The ISO 3166 list (alpha-3 code and short name), with the other forms a
// name takes in public data. It lets a filter tell a table's countries from
// the rows that are totals of them, by what a value is and not by the words
// in it: "South Africa" is a country, "Africa Eastern and Southern" is not.

const COUNTRY_LIST =
  "ABW:Aruba|AFG:Afghanistan|AGO:Angola|AIA:Anguilla|ALA:Aland Islands|ALB:Albania|AND:Andorra|ARE:United Arab Emirates|ARG:Argentina|ARM:Armenia|ASM:American Samoa|ATA:Antarctica|ATF:French Southern Territories|ATG:Antigua and Barbuda|AUS:Australia|AUT:Austria|AZE:Azerbaijan|BDI:Burundi|BEL:Belgium|BEN:Benin|BES:Bonaire, Sint Eustatius and Saba|BFA:Burkina Faso|BGD:Bangladesh|BGR:Bulgaria|BHR:Bahrain|BHS:Bahamas|BIH:Bosnia and Herzegovina|BLM:Saint Barthelemy|BLR:Belarus|BLZ:Belize|BMU:Bermuda|BOL:Bolivia|BRA:Brazil|BRB:Barbados|BRN:Brunei Darussalam|BTN:Bhutan|BVT:Bouvet Island|BWA:Botswana|CAF:Central African Republic|CAN:Canada|CCK:Cocos (Keeling) Islands|CHE:Switzerland|CHL:Chile|CHN:China|CIV:Cote d'Ivoire|CMR:Cameroon|COD:Congo, Dem. Rep.|COG:Congo|COK:Cook Islands|COL:Colombia|COM:Comoros|CPV:Cabo Verde|CRI:Costa Rica|CUB:Cuba|CUW:Curacao|CXR:Christmas Island|CYM:Cayman Islands|CYP:Cyprus|CZE:Czechia|DEU:Germany|DJI:Djibouti|DMA:Dominica|DNK:Denmark|DOM:Dominican Republic|DZA:Algeria|ECU:Ecuador|EGY:Egypt|ERI:Eritrea|ESH:Western Sahara|ESP:Spain|EST:Estonia|ETH:Ethiopia|FIN:Finland|FJI:Fiji|FLK:Falkland Islands|FRA:France|FRO:Faroe Islands|FSM:Micronesia|GAB:Gabon|GBR:United Kingdom|GEO:Georgia|GGY:Guernsey|GHA:Ghana|GIB:Gibraltar|GIN:Guinea|GLP:Guadeloupe|GMB:Gambia|GNB:Guinea-Bissau|GNQ:Equatorial Guinea|GRC:Greece|GRD:Grenada|GRL:Greenland|GTM:Guatemala|GUF:French Guiana|GUM:Guam|GUY:Guyana|HKG:Hong Kong|HMD:Heard Island and McDonald Islands|HND:Honduras|HRV:Croatia|HTI:Haiti|HUN:Hungary|IDN:Indonesia|IMN:Isle of Man|IND:India|IOT:British Indian Ocean Territory|IRL:Ireland|IRN:Iran|IRQ:Iraq|ISL:Iceland|ISR:Israel|ITA:Italy|JAM:Jamaica|JEY:Jersey|JOR:Jordan|JPN:Japan|KAZ:Kazakhstan|KEN:Kenya|KGZ:Kyrgyzstan|KHM:Cambodia|KIR:Kiribati|KNA:Saint Kitts and Nevis|KOR:Korea, Rep.|KWT:Kuwait|LAO:Lao PDR|LBN:Lebanon|LBR:Liberia|LBY:Libya|LCA:Saint Lucia|LIE:Liechtenstein|LKA:Sri Lanka|LSO:Lesotho|LTU:Lithuania|LUX:Luxembourg|LVA:Latvia|MAC:Macao|MAF:Saint Martin (French part)|MAR:Morocco|MCO:Monaco|MDA:Moldova|MDG:Madagascar|MDV:Maldives|MEX:Mexico|MHL:Marshall Islands|MKD:North Macedonia|MLI:Mali|MLT:Malta|MMR:Myanmar|MNE:Montenegro|MNG:Mongolia|MNP:Northern Mariana Islands|MOZ:Mozambique|MRT:Mauritania|MSR:Montserrat|MTQ:Martinique|MUS:Mauritius|MWI:Malawi|MYS:Malaysia|MYT:Mayotte|NAM:Namibia|NCL:New Caledonia|NER:Niger|NFK:Norfolk Island|NGA:Nigeria|NIC:Nicaragua|NIU:Niue|NLD:Netherlands|NOR:Norway|NPL:Nepal|NRU:Nauru|NZL:New Zealand|OMN:Oman|PAK:Pakistan|PAN:Panama|PCN:Pitcairn|PER:Peru|PHL:Philippines|PLW:Palau|PNG:Papua New Guinea|POL:Poland|PRI:Puerto Rico|PRK:Korea, Dem. People's Rep.|PRT:Portugal|PRY:Paraguay|PSE:Palestine|PYF:French Polynesia|QAT:Qatar|REU:Reunion|ROU:Romania|RUS:Russian Federation|RWA:Rwanda|SAU:Saudi Arabia|SDN:Sudan|SEN:Senegal|SGP:Singapore|SGS:South Georgia and the South Sandwich Islands|SHN:Saint Helena|SJM:Svalbard and Jan Mayen|SLB:Solomon Islands|SLE:Sierra Leone|SLV:El Salvador|SMR:San Marino|SOM:Somalia|SPM:Saint Pierre and Miquelon|SRB:Serbia|SSD:South Sudan|STP:Sao Tome and Principe|SUR:Suriname|SVK:Slovakia|SVN:Slovenia|SWE:Sweden|SWZ:Eswatini|SXM:Sint Maarten (Dutch part)|SYC:Seychelles|SYR:Syrian Arab Republic|TCA:Turks and Caicos Islands|TCD:Chad|TGO:Togo|THA:Thailand|TJK:Tajikistan|TKL:Tokelau|TKM:Turkmenistan|TLS:Timor-Leste|TON:Tonga|TTO:Trinidad and Tobago|TUN:Tunisia|TUR:Turkiye|TUV:Tuvalu|TWN:Taiwan|TZA:Tanzania|UGA:Uganda|UKR:Ukraine|UMI:United States Minor Outlying Islands|URY:Uruguay|USA:United States|UZB:Uzbekistan|VAT:Holy See|VCT:Saint Vincent and the Grenadines|VEN:Venezuela|VGB:British Virgin Islands|VIR:Virgin Islands (U.S.)|VNM:Viet Nam|VUT:Vanuatu|WLF:Wallis and Futuna|WSM:Samoa|XKX:Kosovo|YEM:Yemen|ZAF:South Africa|ZMB:Zambia|ZWE:Zimbabwe|CHI:Channel Islands";

// Other names the same places go by.
const COUNTRY_ALIASES =
  "Bahamas, The|Bolivia (Plurinational State of)|Brunei|Cape Verde|Channel Islands|Congo, Rep.|Republic of the Congo|Democratic Republic of the Congo|Czech Republic|Egypt, Arab Rep.|Gambia, The|Hong Kong SAR, China|Iran, Islamic Rep.|Iran (Islamic Republic of)|Ivory Coast|Korea|South Korea|North Korea|Korea, Republic of|Republic of Korea|Kyrgyz Republic|Laos|Lao People's Democratic Republic|Macao SAR, China|Macedonia|Micronesia, Fed. Sts.|Micronesia (Federated States of)|Moldova, Republic of|Republic of Moldova|Burma|Palestine, State of|West Bank and Gaza|Russia|St. Kitts and Nevis|St. Lucia|St. Martin (French part)|St. Vincent and the Grenadines|Slovak Republic|Swaziland|Syria|Taiwan, China|Tanzania, United Republic of|United Republic of Tanzania|East Timor|Turkey|United Kingdom of Great Britain and Northern Ireland|UK|Great Britain|United States of America|US|USA|Venezuela, RB|Venezuela (Bolivarian Republic of)|Vietnam|Virgin Islands (U.S.)|Yemen, Rep.|Curacao|Cote d'Ivoire|Sao Tome and Principe|Turkiye|Bahamas|Vatican City|Naoero|Eswatini|North Macedonia";

function countryKey(name) {
  return String(name)
    .normalize('NFD')
    .replace(/[̀-ͯ]/g, '')
    .toLowerCase()
    .replace(/&/g, ' and ')
    .replace(/[^a-z0-9]+/g, ' ')
    .trim();
}

const COUNTRY_CODES = new Set();
const COUNTRY_NAMES = new Set();
for (const entry of COUNTRY_LIST.split('|')) {
  const at = entry.indexOf(':');
  COUNTRY_CODES.add(entry.slice(0, at));
  COUNTRY_NAMES.add(countryKey(entry.slice(at + 1)));
}
for (const alias of COUNTRY_ALIASES.split('|')) COUNTRY_NAMES.add(countryKey(alias));

// Is this value a country or territory: its three-letter code, or its name
// in one of the forms it is written in?
function isCountry(value) {
  const v = String(value == null ? '' : value).trim();
  if (!v) return false;
  if (/^[A-Z]{3}$/.test(v)) return COUNTRY_CODES.has(v);
  // "Somalia, Fed. Rep." and "Puerto Rico (US)" are the place named before
  // the comma or the bracket, qualified.
  return [v, v.split(',')[0], v.split(' (')[0]].some((form) => COUNTRY_NAMES.has(countryKey(form)));
}

// Values that are a total by name alone, whatever the table is about.
const TOTAL_WORDS = new Set([
  'total',
  'grand total',
  'subtotal',
  'sub total',
  'all',
  'overall',
  'world',
]);

/* The values of a column that are probably totals of its other values, with
the reason. When most of the values are countries, the rest are the totals
(regions, income groups, the world). Otherwise only a value that is exactly
a word for a total is suggested; nothing is guessed from words inside names. */
function likelyTotals(values) {
  const known = values.filter(isCountry).length;
  if (values.length >= 4 && known * 2 >= values.length)
    return { values: values.filter((v) => !isCountry(v)), why: 'not countries' };
  return { values: values.filter((v) => TOTAL_WORDS.has(countryKey(v))), why: 'totals by name' };
}
