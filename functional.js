// @ts-ignore
"use strict";
// The goal of this version:
// Not using of the library Luxon.

// Outcomment the following line to use the
// standard DateTime object instead of Luxon
// import { DateTime } from "https://cdn.jsdelivr.net/npm/luxon@3.4.4/+esm";

let now =  new Date(); // This is as string in ISO format
// How to format it to UTC? AI did not know the following
// I found it in W3Schools 
// Checking the current time in ISO, UTC and local time
let utcDate = now.toUTCString();
let isoTime = now.toISOString();
console.log('ISO string', now.toISOString());
console.log('Local date and time', now.toString());
console.log('UTC date and time ' + utcDate);

// Probably not needed, but I keep it here for now
// function formatISO(value) {
// return value.toISO({precision: 'second'});
//}
/**
 * @typedef {object} City
 * @property {string} city
 * @property {number} latitude
 * @property {number} longitude
 * @property {string} timeZoneID
 */


function toJulianDate(y, m, d) {
    function dn(a, b) {
        let v = Math.floor(Math.abs(a / b));
        if (a < 0)
            v = -v;
        return v;
    }

    const dnm = dn(m - 14, 12);
    const A = y + 4800 + dnm;
    const B = m - 2 - 12 * dnm;
    const C = dn(y + 4900 + dnm, 100);
    const jdn = dn(1461 * A, 4) + dn(367 * B, 12) - dn(3 * C, 4) + d - 32075;
    return jdn; // Julian Day starts at noon
}

/**
 * Calculate the Julian Day (JD), including the time of day.
 * @function calculateJD
 * @param {number} y - The year.
 * @param {number} m - The Gregorian month (1-12).
 * @param {number} d - The day of the month.
 * @param {number} hr - The hour.
 * @param {number} mn - The minute.
 * @param {number} sc - The second.
 * @returns {number} The Julian Day for the given date and time.
 * @example
 * const jd = calculateJD(2026, 11, 1, 0, 0, 0); // Returns the JD for Nov 1, 2026 at 00:00:00
 * console.log('JD = ', jd); // Output: JD = 2461345.50 at 00:00:00 UTC
 * const jd = calculateJD(2026, 11, 1, 6, 0, 0); // Returns the JD for Nov 1, 2026 at 06:00:00
 * console.log('JD = ', jd); // Output: JD = 2461345.75 at 06:00:00 UTC
 */
function calculateJD(y, m, d, hr, mn, sc) {
    return toJulianDate(y, m, d) + (hr + mn / 60 + sc / 3600) / 24;
}
/** was in Luxon version, but not needed here
const localize = (dt, zone, locale) => {
  return dt.setZone(zone)
    .setLocale(locale)
    .toLocaleString(DateTime.DATETIME_FULL);
} */

function getOption() {
    const selectElement = document.querySelector("#select1");
    const output =
        selectElement.options[selectElement.selectedIndex].value;
    let row = output - 1;
    let name = cities[row].city;
    let lat = cities[row].latitude;
    let lon = cities[row].longitude;
    let tzName = cities[row].timeZoneID;
    let language = cities[row].language;
    now = new Date(); // Get current date and time in milliseconds since epoch
    let local_time = now; // Local time in the system's timezone
    let local_time_string = local_time.toString();
    // Get current date and time UTC
    let d = now;
    let currentUTC = now.toUTCString();
    let dateCity = d.toLocaleString(language,    { timeZone: tzName });
    //let dateCity = DateTime.fromISO(currentUTC).setZone(tzName)
    console.log('dateCity', dateCity);
    console.log('d.getHours, d always local?', d.getHours());
    console.log('d.getUTCHours ', d.getUTCHours());
    console.log('ISO UTC String', currentUTC);
    console.log('Tz name', tzName, 'dateCity', dateCity);
    console.log('Local String', local_time_string);
    console.log("UTC Year", d.getUTCFullYear());
    console.log("UTC Month", d.getUTCMonth() + 1);
    console.log("Day: ", d.getDate(), "UTC Day", d.getUTCDate());
    console.log("Hour local " + d.getHours(), "Hour UTC " + d.getUTCHours());
    console.log("Minute: ", d.getMinutes());
    console.log("Second: ", d.getSeconds());
    console.log("Time Zone Name: ", d.toLocaleString(language, { timeZoneName: 'short' }));
    console.log("Time Zone Offset: ", d.offset); 
    console.log('Other city time', tzName, dateCity); 
    let text = "UTC date and time " + currentUTC 
        + "<br>Local date and time " + local_time_string.slice(0, 33)
        + "<br>City " + name + " date and time " + dateCity
    
    const hour = d.getUTCHours();
    const minute = d.getUTCMinutes();
    const second = d.getUTCSeconds();
    const day = d.getUTCDate();
    const month = 1 + d.getUTCMonth();
    const year = d.getUTCFullYear();
    let zJDN = 0.5 + calculateJD(year, month, day, 0, 0, 0); // JD starts at noon, so subtract 0.5 to get the correct JD for the current time
    console.log('JDN', zJDN, 'for UTC');

    let otherCity = cities[row].city;
    let otherLang = cities[row].language;
    let otherTime = d.toLocaleString(otherLang, { timeZone: cities[row].timeZoneID });
    
    // Test Tokyo offset = 540 minutes = 9 hours
    let otherOffset = getOffset(cities[row].timeZoneID);
    let offsetUTC = otherOffset / 60;
    console.log(cities[row].city, otherOffset, 'offset minutes');

function getOffset(tzName) {
   let diso = new Date('2026-11-11T12:00:00.000Z');
   let dtString = diso.toLocaleString('de-DE', {timeZone: tzName});
   let hours = parseInt(dtString.slice(-8), 10);
   let minutes = parseInt(dtString.slice(-5), 10);
   let offset = 60*(hours - 12) + minutes;
   if (offset == -660) {offset += 1440};
   return (offset);
}
    // Read article https://www.slingacademy.com/article/manipulating-time-zones-in-javascript-without-libraries/
    otherOffset = getOffset(cities[row].timeZoneID);
    text += "<br>" + otherCity + ": " + otherTime + ' UTC + ' + offsetUTC 
         + "<br>Time Zone Name: " + tzName + "<br>";
    
    let JD = calculateJD(year, month, day, hour, minute, second) - 0.5; // JD starts at noon, so subtract 0.5 to get the correct JD for the current time
    zJDN = calculateJD(year, month, day, 0, 0, 0); // JD starts at noon, so subtract 0.5 to get the correct JD for the current time
    console.log('JD', JD, 'for UTC');
    let offset = -1*d.getTimezoneOffset(); // in minutes, local offset
    console.log('Local offset in minutes', offset);
    
    //  Checked using NOAA spreadsheet: 
    // https://www.esrl.noaa.gov/gmd/grad/solcalc/sunrise.html
 
let jCent = (JD - 2451545) / 36525;
    const rad = (g) => Math.PI * g / 180.0;
 
    const deg = (rd) => 180.0 * rd / Math.PI;
   
    /** Calculate the last day of October
     * @function JDN_LastDayOctober
     * @param {number} year - The year.
     * @returns {number} The Julian Day Number for the end of October.
     */
    const JDN_LastDayOctober = (year) => toJulianDate(year, 10, 31);

    /** Calculate the date of the last Sunday of October
     *  i.e. the end of Daylight Saving Time (DST) in most European countries.
     * @function JDN_End_DST
     * @param {number} year - The year.
     * @returns {number} The Julian Day Number for the last Sunday of October.
     */
    const JDN_End_DST = (year) => (31 - JDN_LastDayOctober(year) % 7 - 1);

    /** Calculate the date of the last day of March
     * @function JDN_LastDayMarch
     * @param {number} year - The year  
     * @returns {number} The Julian Day Number for the last day of March.
     */
    const JDN_LastDayMarch = (year) => toJulianDate(year, 3, 31);

    const JDN_Begin_DST = (year) => (31 - JDN_LastDayMarch(year) % 7 - 1);

    // End DST on 25.10.2026 European countries
    console.log("End DST (time 1 h backward) on " + JDN_End_DST(year) + ".10." + year);
    
    // Begin  DST on 28.03.2027 European countries
    console.log("Begin DST (time 1 h forward) on " + JDN_Begin_DST(year + 1) + ".3." + (year + 1));
   
    function geomMeanLong(jc) {
        let gML = (280.46646 + (jc * (36000.76983 + jc * 3.032e-4))) % 360.0;
        return gML;
    } // Geometric Mean Longitude of the Sun Ok

    console.log('Geom Mean Long', geomMeanLong(jCent).toFixed(6));

    function geomMeanAnom(jc) {
        let gMA = (357.52911 + jc * (35999.05029 - 1.537e-4 * jc)) % 360.0;
        return gMA;
    }
    console.log('Geom Mean Anom', geomMeanAnom(jCent).toFixed(6)); // Geometric Mean Anomaly of the Sun, test Ok

    // Eccent of earth orbit
    function acentricOrbit(jc) {
        const eccEO = 0.016708634 - jc * (4.2037e-5 + 1.267e-7 * jc);
        return eccEO;
    }

    let eccEO = acentricOrbit(jCent);
   
    console.log('Eccentricity of Earth orbit', eccEO.toFixed(6)); // test Ok
    
    function sunEqOfCtr(jc) {
        let gMA = geomMeanAnom(jc);
        let sunEoC = Math.sin(rad(gMA)) * (1.914602 - jc * (0.004817 + 0.000014 * jc))
            + Math.sin(2 * rad(gMA)) * (0.019993 - 0.000101 * jc)
            + Math.sin(3 * rad(gMA)) * 0.000289;
        return sunEoC;
    }

    console.log('Sun Eq of Center', sunEqOfCtr(jCent).toFixed(6)); // test Ok

    function obliqCorr(jc) {
        const meanObliqEcliptic = 23 + (26 + (21.448 - jc * (46.815 + jc * (0.00059 - jc * 0.001813))) / 60) / 60;
        const obCorr = meanObliqEcliptic + 0.00256 * Math.cos(rad(125.04 - 1934.136 * jc));
        return obCorr;
    }

    function sunDeclin(jc) {
        // sunTL is Sun true longitude 
        const sunTL = sunEqOfCtr(jc) + geomMeanLong(jc);
        const sunAppLong = sunTL - 0.00569 - 0.00478 * Math.sin(rad((125.04 - 1934.136 * jc)));
        const decl = deg(Math.asin(Math.sin(rad(obliqCorr(jc))) * Math.sin(rad(sunAppLong))));
        return decl;
    }

    console.log('Sun Declination', sunDeclin(jCent).toFixed(6)); // test Ok

    const maxAltitude = (latit, declin) => 90 - Math.abs(latit - declin);
    // Time Equation    
    function timeEquation(jc) {
        const y_var = Math.tan(rad(obliqCorr(jc)) / 2.0) ** 2;
        const gML = geomMeanLong(jc);
        const gMA = geomMeanAnom(jc);
        const eccEO = acentricOrbit(jc);
        const eot = y_var * Math.sin(2 * rad(gML)) - 2 * eccEO * Math.sin(rad(gMA))
          + 4 * eccEO * y_var * Math.sin(rad(gMA)) * Math.cos(2 * rad(gML))
          - 0.5 * y_var * y_var * Math.sin(4 * rad(gML))
          - 1.25 * eccEO * eccEO * Math.sin(2 * rad(gMA));
        const eqTime = deg(eot) * 4.0; // Convert to minutes
        return eqTime;
    }
    console.log('Time Equation', timeEquation(jCent).toFixed(6)); // test Ok

    let latitude = cities[row].latitude;
    let longitude = cities[row].longitude;
    
    let maxH = maxAltitude(latitude, sunDeclin(jCent));
    console.log('Max altitude', maxH);
    if (maxH <= 0.0) {console.log('Daylight zero today!');}
   
    let haSunrise = 0.0;
    if (maxH > 0.0) {haSunrise = deg(Math.acos(Math.cos(rad(90.833)) / (Math.cos(rad(latitude)) * Math.cos(rad(sunDeclin(jCent))))
        - Math.tan(rad(latitude)) * Math.tan(rad(sunDeclin(jCent)))));}
    
    console.log('Hour Angle Sunrise', haSunrise.toFixed(6), 'otherOffset', otherOffset,'minutes');
    // time_in_minutes: time in minutes (0..1440)
    let time_in_minutes = otherOffset + (JD - zJDN + 0.5) * 1440;
    console.log('time_in_minutes', time_in_minutes);
    // Next is Solar Noontime
    const solar_noon = (720 - 4 * longitude - timeEquation(jCent) + otherOffset) % 1440;
    const kurzeZeit = (zeitNummer) => new Date(60000 * zeitNummer).toISOString().slice(11,-5);  
    const noonString = kurzeZeit(solar_noon);
    console.log('Noon string', noonString);

    let decl = sunDeclin(jCent);
    // Solar altitude angle at noon (max altitude of the day):
    // Noon Sun Angle = 90° - [Latitude - Solar Declination]
    let noonText = "<br>☀️ Solar Noon \t" + noonString + ', max altitude '
     +  maxAltitude(latitude, decl).toFixed(2) + '°';
    let sunrise_time = solar_noon - haSunrise * 4; // in minutes
    let sunset_time = solar_noon + haSunrise * 4; // in minutes
    let sunriseString   = kurzeZeit(sunrise_time);
    let sunriseText = "<br>☀️ Sunrise Time " + sunriseString;
    let sunsetString = kurzeZeit(sunset_time);
    let sunsetText = "<br>☀️ Sunset Time " + sunsetString;
    if (maxH < 0.0) {sunsetText = "<br>"; sunriseText = "<br>☀️ No sunrise today!";}
    let dayLength = sunset_time - sunrise_time; // in minutes
    let dayLengthString = kurzeZeit(dayLength);
    let dayLengthText = "<br>☀️ Sunlight duration\t" + dayLengthString;
    if (sunset_time < sunrise_time) {
        dayLength += 1440;
    }

    console.log('Time in minutes', time_in_minutes, 'Longitude', longitude, 'Timezone', otherOffset); 
    
    // Calculate the True Solar Time (in minutes)
    let true_solar_time = (time_in_minutes + timeEquation(jCent) + 4 * longitude - otherOffset) % 1440;
    if (true_solar_time < 0) {true_solar_time += 1440}; // make allways positive minutes
    console.log('Time in minutes', time_in_minutes, 'True Solar Time', true_solar_time);
    console.log('true_solar_time', true_solar_time);
    
    // Calculate the solar zenith angle and solar elevation angle for the given time
    let solar_zenith_angle = deg(Math.acos(Math.sin(rad(latitude)) * Math.sin(rad(sunDeclin(jCent)))
        + Math.cos(rad(latitude)) * Math.cos(rad(sunDeclin(jCent))) * Math.cos(rad(true_solar_time / 4 - 180))));
    let solar_elevation_angle = 90 - solar_zenith_angle;
    let solarElevationText = "<br>☀️ Solar Elevation\t" + solar_elevation_angle.toFixed(3)
        + '° (without refraction correction)';
    let refraction_correction = atmosRefract(solar_elevation_angle);
    let solar_elevation_angle_corrected = solar_elevation_angle + refraction_correction;
    let refraction_corrected_elevation_text = "<br>☀️ Solar elevation " + solar_elevation_angle_corrected.toFixed(3)
        + "° with atmospheric refr. correction " + refraction_correction.toFixed(3) + '°';
    
    // Three categories of elevations angle: < 0, < 5, < 85
    // used for refraction angles
    
    function belowEightyFive(hx) {
        let v = (58.1 / Math.tan(rad(hx)) - 0.07 / Math.tan(rad(hx)) ** 3
            + 0.000086 / Math.tan(rad(hx)) ** 5) / 3600;
        return v;
    }
    
    function atmosRefract(h) {
        const belowZero = (h) => -20.774 / Math.tan(rad(h)) / 3600.0;
        const belowFive = (h) => {
        return (1735.0 - 518.2 * h + 103.4 * h ** 2
            - 12.79 * h ** 3 + 0.711 * h ** 4) / 3600;
        };

        let res;
        if (h < -0.575) {
            res = belowZero(h);
        }
        else if (h <= 5.0) {
            res = belowFive(h);
        }
        else if (h <= 85.0) {
            res = belowEightyFive(h);
        }
        else {
            res = 0.0;
        }
        return res;
    }
    
    function hourAngle(trueSolarTime) {
        let tst = trueSolarTime / 4.0;
        let res = tst;
        if (tst < 0) {
            res = tst + 180.0;
        }
        if (tst > 0) {
            res = tst - 180.0;
        }
        return res;
    }
    
    let ha = hourAngle(true_solar_time); 
    console.log("hourAngle " + ha.toFixed(3));

    let azimuth_angle = calcAzimuth(ha, solar_zenith_angle, jCent, latitude);
    let azimuthText = "<br>☀️ Azimuth angle " + azimuth_angle.toFixed(3) + '°';
    
    function calcAzimuth(hourAngle, zenith, jc, latit) {
        const radZenith = rad(zenith);
        const radLatit = rad(latit);
        const radS = rad(sunDeclin(jc));
        const numerator = Math.sin(radLatit) * Math.cos(radZenith) - Math.sin(radS);
        const denominator = Math.cos(radLatit) * Math.sin(radZenith);
        const acosValue = Math.acos(numerator / denominator);
        const degreesValue = acosValue * 180 / Math.PI;
        if (hourAngle > 0) {
            return (degreesValue + 180) % 360;
        }
        else {
            return (540 - degreesValue) % 360;
        }
    }

console.log("azimuthText", azimuthText);

// Calculate the distance from Earth to Sun
let sunTrueAnom = geomMeanAnom(jCent) + sunEqOfCtr(jCent);
let sunDistance = (1.000001018 * (1 - eccEO * eccEO)) / (1 + eccEO * Math.cos(rad(sunTrueAnom)));
let asMillionKM = 149.5978707 * sunDistance;
let asMillionMiles = 0.62137119223733 * asMillionKM;

console.log(`Sun Distance from Earth is ${sunDistance} AU`);
console.log(`Equal to ${asMillionKM.toFixed(3)} km`);

text += noonText +  sunriseText + sunsetText
     + dayLengthText + solarElevationText + refraction_corrected_elevation_text
     + azimuthText + "<br>"
     + "<br>Sun Distance from Earth is today " + sunDistance.toFixed(6) + " AU<br>"
     +  "That is equal to " + asMillionKM.toFixed(3) + " million km ("
     + asMillionMiles.toFixed(3) + " million miles)<br>"
/**
        + "<br>Most European countries<br>"
        + "End DST (time 1 h backward) on " + JDN_End_DST(year) + ".10." + year
        + "<br>Begin DST (time 1 h forward) on " + JDN_Begin_DST(year + 1) + ".03." + (year + 1);

*/

    document.getElementById("results").innerHTML = '<br>City ' + '<b>' + name + '</b>'
        + '<br> Latitude ' + lat + '°  Longitude ' + lon + '°<br>' + text
        + "<p>JDN " + zJDN + ", JD " + JD.toFixed(6) + "</p>"
        + "<p>Solar Declination " + sunDeclin(jCent).toFixed(3) + "°</p>";
}

const cities = [
    { city: "Helsinki", latitude: 60.1695, longitude: 24.9354, language: 'en-FI', timeZoneID: "Europe/Helsinki" },
    { city: "London", latitude: 51.5074, longitude: -0.1278, language: 'en-GB', timeZoneID: "Europe/London" },
    { city: "Stockholm", latitude: 59.3293, longitude: 18.0686, language: 'sv-SE', timeZoneID: "Europe/Stockholm" },
    { city: "Oslo", latitude: 59.9139, longitude: 10.7522, language: 'no-NO', timeZoneID: "Europe/Oslo" },
    { city: "Berlin", latitude: 52.5200, longitude: 13.4050, language: 'de-DE', timeZoneID: "Europe/Berlin" },
    { city: "München", latitude: 48.1380, longitude: 11.5750, language: 'de-DE', timeZoneID: "Europe/Berlin" },
    { city: "Wien", latitude: 48.2195, longitude: 16.3785, language: 'de-OE', timeZoneID: "Europe/Vienna" },
    { city: "Zürich", latitude: 47.3775, longitude: 8.49540, language: 'de-CH', timeZoneID: "Europe/Zurich" },
    { city: "Geneve", latitude: 46.2040, longitude: 6.14300, language: 'de-CH', timeZoneID: "Europe/Zurich" },
    { city: "Paris", latitude: 48.8555, longitude: 2.34880, language: 'fr-FR', timeZoneID: "Europe/Paris" },
    { city: "Brussels", latitude: 50.8524, longitude: 4.34180, language: 'en-BE', timeZoneID: "Europe/Brussels" },
    { city: "New York", latitude: 40.7128, longitude: -74.0059, language: 'en-US', timeZoneID: "America/New_York" },
    { city: "Washington D.C.", latitude: 38.9050, longitude: -77.0160, language: 'en-US', timeZoneID: "America/New_York" },
    { city: "Champaign IL", latitude: 40.1200, longitude: -88.2400, language: 'en-US', timeZoneID: "America/Chicago" },
    { city: "Anchorage Alaska", latitude: 61.1830, longitude: -149.883, language: 'en-US', timeZoneID: "America/Anchorage" },
    { city: "Vancouver B.C.", latitude: 49.2820, longitude: -123.120, language: 'en-US', timeZoneID: "Canada/Pacific" },
    { city: "Madrid", latitude: 40.4190, longitude: -3.6930, language: 'es-ES', timeZoneID: "Europe/Madrid" },
    { city: "Malaga", latitude: 36.7200, longitude: -4.4150, language: 'es-ES', timeZoneID: "Europe/Madrid" },
    { city: "Barcelona", latitude: 41.3860, longitude: 2.17300, language: 'es-ES', timeZoneID: "Europe/Madrid" },
    { city: "Murcia", latitude: 37.9880, longitude: -1.1330, language: 'es-ES', timeZoneID: "Europe/Madrid" },
    { city: "Kemi", latitude: 65.7360, longitude: 24.5560, language: 'fi-FI', timeZoneID: "Europe/Helsinki" },
    { city: "Tornio", latitude: 65.8480, longitude: 24.1446, language: 'fi-FI', timeZoneID: "Europe/Helsinki" },
    { city: "Oulu", latitude: 65.0140, longitude: 25.4730, language: 'fi-FI', timeZoneID: "Europe/Helsinki" },
    { city: "Rovaniemi", latitude: 66.5020, longitude: 25.7240, language: 'fi-FI', timeZoneID: "Europe/Helsinki" },
    { city: "Utsjoki", latitude: 69.90954, longitude: 27.0295, language: 'fi-FI', timeZoneID: "Europe/Helsinki" },
    { city: "Delhi", latitude: 28.6100, longitude:  77.2300, language: 'hi-IN', timeZoneID: "Asia/Kolkata" },
    { city: "Tokyo", latitude: 35.7000, longitude: 139.7700, language: 'ja-JP', timeZoneID: "Asia/Tokyo" },
    { city: "Sydney AUS",  latitude: -33.870, longitude: 151.2200, language: 'en-AU', timeZoneID: "Australia/Sydney" },
    { city: "Auckland NZ", latitude: -36.849, longitude: 174.7650, language: 'en-NZ', timeZoneID: "Pacific/Auckland" },
    { city: "Honolulu US", latitude:  21.307, longitude: -157.8580, language: 'en-US', timeZoneID: "Pacific/Honolulu" }
];

document.querySelector("#runButton").addEventListener("click", getOption);
