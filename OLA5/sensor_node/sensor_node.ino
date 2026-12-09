// Kø-tæller med LED-strimmel + afsendelse til AWS
// NodeMCU (ESP8266) + HC-SR04 + WS2812B
// Trin-detektion af ryk i køen. Kø-lys (rød) regnes ud fra en kalibreret baggrund.
// Hver måling sendes til plumber-API'et på EC2, som gemmer den i MySQL.
// Rådata i /afstand.csv, hændelser i /rykninger.csv, baggrund i /baggrund.txt.

#include <ESP8266WiFi.h>
#include <ESP8266WebServer.h>
#include <ESP8266HTTPClient.h>
#include <LittleFS.h>
#include <Adafruit_NeoPixel.h>
#include <time.h>
#include <sys/time.h>

// ---------- RET DISSE TRE ----------
const char* WIFI_NAME     = "DIT_WIFI_NAVN";
const char* WIFI_PASSWORD = "DIN_ADGANGSKODE";
const char* SERVER_URL    = "http://56.228.134.163:8001/measurement";   // serverens IP
// -----------------------------------

// ---------- Pins ----------
const int TRIG_PIN = D5;                        // Trig på sensoren
const int ECHO_PIN = D6;                        // Echo på sensoren
const int LED_PIN  = D2;                        // data (Din) til LED-strimlen

// ---------- LED-strimmel ----------
const int NUM_LEDS = 10;                        // RET: antal lysdioder på din strimmel
const uint8_t LED_BRIGHTNESS = 60;              // lysstyrke 0-255 (hold den lav)
Adafruit_NeoPixel strip(NUM_LEDS, LED_PIN, NEO_GRB + NEO_KHZ800);

// ---------- Filer og måling ----------
const char* RAW_FILE   = "/afstand.csv";        // rå målinger
const char* STEP_FILE  = "/rykninger.csv";      // én linje pr. trin i køen
const char* BASE_FILE  = "/baggrund.txt";       // gemt baggrundsafstand
const unsigned long INTERVAL = 100;             // ms mellem målinger
const unsigned long SEND_INTERVAL = 500;        // ms mellem afsendelser til serveren

// ---------- Indstillinger til trin ----------
const float FAR_CM = 400;                       // "ingen ekko" regnes som så langt væk
const int MED_N = 11;                           // median af de sidste 11 målinger (udglatning)
const float STEP_CM = 40;                       // så meget skal niveauet ændre sig for at tælle
const int HOLD_N = 6;                           // og blive der så mange målinger
const unsigned long MIN_GAP_MS = 2500;          // mindst så lang tid mellem to hændelser
const int NA_FAR_N = 5;                         // så mange NA i træk = "tomt"

// ---------- Indstillinger til kø (LED) ----------
const float CLOSE_FRACTION = 0.7;               // "nogen er her" = under 70 % af baggrunden
const unsigned long QUEUE_SEC = 10;             // så mange sekunder = det er en kø
const unsigned long QUEUE_GAP_MS = 3000;        // pause under dette afbryder ikke køen
const unsigned long CAL_MS = 4000;              // hvor længe kalibreringen måler

ESP8266WebServer server(80);
bool logging = false;                           // true = gemmer rå målinger i CSV
unsigned long lastMeasure = 0;
unsigned long lastSend = 0;
float lastCm = -1;                              // seneste rå måling

// Baggrund / kalibrering
float baseline = -1;                            // baggrundsafstand (-1 = aldrig målt)
bool calibrating = false;
unsigned long calStartMs = 0;
float calVals[40];
int calN = 0;

// Udglatning og niveau
float win[MED_N];
int winIdx = 0, winCount = 0, naStreak = 0;
float medCm = -1;                               // udglattet afstand
float level = -1;                               // nuværende niveau (-1 = endnu ikke målt)
unsigned long levelSinceMs = 0;
int holdCount = 0, holdSign = 0;

// Hændelser
int totalIn = 0, totalOut = 0;
float lastDurSec = 0, lastFrom = 0, lastTo = 0;
unsigned long eventId = 0;                      // stiger ved hvert trin
String lastEvent = "ingen";                     // "ind" eller "ud"

// Kø
unsigned long nearSinceMs = 0, farSinceMs = 0;
bool queueNow = false;
int stripState = -1;                            // sidste farve vist på strimlen

// ---------- Hjælpefunktioner ----------

void ensureHeader(const char* file, const char* header) {
  if (!LittleFS.exists(file)) {
    File f = LittleFS.open(file, "w");
    f.println(header);
    f.close();
  }
}

bool timeIsValid() {
  return time(nullptr) > 1700000000;            // klokken er stillet via NTP
}

// Lav dato og tid (med millisekunder) som tekst
void formatTv(struct timeval tv, String &d, String &t) {
  struct tm tm;
  localtime_r(&tv.tv_sec, &tm);
  char buf[16];
  snprintf(buf, sizeof(buf), "%04d-%02d-%02d", tm.tm_year + 1900, tm.tm_mon + 1, tm.tm_mday);
  d = String(buf);
  snprintf(buf, sizeof(buf), "%02d:%02d:%02d.%03d", tm.tm_hour, tm.tm_min, tm.tm_sec, (int)(tv.tv_usec / 1000));
  t = String(buf);
}

// Mål afstand i cm. Returnerer -1 hvis målingen er ugyldig.
float measureDistance() {
  digitalWrite(TRIG_PIN, LOW);
  delayMicroseconds(2);
  digitalWrite(TRIG_PIN, HIGH);
  delayMicroseconds(10);
  digitalWrite(TRIG_PIN, LOW);

  long duration = pulseIn(ECHO_PIN, HIGH, 30000);   // vent max 30 ms på ekko
  if (duration == 0) return -1;

  float cm = duration * 0.0343 / 2.0;
  if (cm < 10 || cm > 400) return -1;               // under 10 cm er støj
  return cm;
}

// Send én måling til serveren (HTTP GET) – samme princip som lærerens kode
void sendDistance(float cm) {
  if (WiFi.status() != WL_CONNECTED || !timeIsValid()) return;

  struct timeval tv;
  gettimeofday(&tv, nullptr);
  unsigned long long ms = (unsigned long long)tv.tv_sec * 1000ULL + tv.tv_usec / 1000;
  char ts[24];
  snprintf(ts, sizeof(ts), "%llu", ms);         // tid i millisekunder siden 1970

  String url = String(SERVER_URL);
  url += "?distance_cm=" + String(cm, 2);
  url += "&sensor_id=" + String(ESP.getChipId());
  url += "&measured_at=" + String(ts);

  WiFiClient client;
  HTTPClient http;
  http.begin(client, url);
  int response = http.GET();
  Serial.print("HTTP: ");
  Serial.println(response);
  http.end();
}

// Gem én rå måling i CSV
void logMeasurement(float cm) {
  struct timeval tv;
  gettimeofday(&tv, nullptr);
  String d, t;
  formatTv(tv, d, t);

  String row = d + "," + t + ",";
  row += (cm < 0) ? "NA" : String(cm, 1);        // manglende måling, aldrig 0

  File f = LittleFS.open(RAW_FILE, "a");
  f.println(row);
  f.close();
  Serial.println(row);
}

// Gem ét trin: dato, tid, retning, niveau før/efter, hvor længe forrige niveau varede
void saveStep(const String &dir) {
  struct timeval tv;
  gettimeofday(&tv, nullptr);
  String d, t;
  formatTv(tv, d, t);
  File f = LittleFS.open(STEP_FILE, "a");
  f.println(d + "," + t + "," + dir + "," + String(lastFrom, 0) + "," + String(lastTo, 0) + "," + String(lastDurSec, 1));
  f.close();
}

// Medianen af de seneste MED_N målinger
float medianOfWindow() {
  float tmp[MED_N];
  for (int i = 0; i < MED_N; i++) tmp[i] = win[i];
  for (int i = 1; i < MED_N; i++) {              // sortér (insertion sort)
    float x = tmp[i];
    int j = i - 1;
    while (j >= 0 && tmp[j] > x) { tmp[j + 1] = tmp[j]; j--; }
    tmp[j + 1] = x;
  }
  return tmp[MED_N / 2];
}

// ---------- Baggrund (gemmes i flash) ----------

void saveBaseline() {
  File f = LittleFS.open(BASE_FILE, "w");
  f.println(String(baseline, 1));
  f.close();
}

void loadBaseline() {
  if (!LittleFS.exists(BASE_FILE)) return;
  File f = LittleFS.open(BASE_FILE, "r");
  String s = f.readStringUntil('\n');
  f.close();
  float v = s.toFloat();
  if (v > 0) baseline = v;
}

// Samler gyldige målinger i CAL_MS og bruger medianen som baggrund
void collectCalibration(float cm) {
  if (cm >= 0 && calN < 40) calVals[calN++] = cm;

  if (millis() - calStartMs >= CAL_MS) {
    calibrating = false;
    if (calN >= 8) {
      for (int i = 1; i < calN; i++) {          // sortér (insertion sort)
        float x = calVals[i];
        int j = i - 1;
        while (j >= 0 && calVals[j] > x) { calVals[j + 1] = calVals[j]; j--; }
        calVals[j + 1] = x;
      }
      baseline = calVals[calN / 2];             // medianen
    } else {
      baseline = FAR_CM;                        // intet ekko = ingen baggrund i nærheden
    }
    saveBaseline();

    // nulstil udglatning og kø, så kalibreringen ikke giver falske hændelser
    winCount = 0; winIdx = 0; naStreak = 0;
    level = -1; medCm = -1;
    holdCount = 0; holdSign = 0;
    nearSinceMs = 0; farSinceMs = 0; queueNow = false;

    Serial.print("Baggrund: ");
    Serial.println(baseline);
  }
}

// ---------- LED-strimmel ----------

// Sæt alle lysdioder til én farve (r, g, b fra 0 til 255)
void showColor(uint8_t r, uint8_t g, uint8_t b) {
  for (int i = 0; i < NUM_LEDS; i++) {
    strip.setPixelColor(i, strip.Color(r, g, b));
  }
  strip.show();
}

// 3 = kalibrerer (blå), 2 = baggrund ikke målt (orange), 1 = kø (rød), 0 = ingen kø (grøn)
// Skriver kun til strimlen, når tilstanden skifter.
void updateStrip() {
  int state;
  if (calibrating) state = 3;
  else if (baseline < 0) state = 2;
  else state = queueNow ? 1 : 0;

  if (state == stripState) return;
  stripState = state;

  if (state == 3) showColor(0, 0, 255);
  else if (state == 2) showColor(255, 120, 0);
  else if (state == 1) showColor(255, 0, 0);
  else showColor(0, 255, 0);
}

// ---------- Kø ----------

void updateQueue() {
  if (baseline < 0 || medCm < 0) return;         // kræver baggrund og et fyldt vindue
  unsigned long now = millis();
  float threshold = baseline * CLOSE_FRACTION;

  if (medCm < threshold) {                       // nogen står tættere end baggrunden
    if (nearSinceMs == 0) nearSinceMs = now;
    farSinceMs = 0;
  } else {
    if (farSinceMs == 0) farSinceMs = now;
    if (now - farSinceMs > QUEUE_GAP_MS) nearSinceMs = 0;   // pausen var for lang
  }

  queueNow = (nearSinceMs > 0 && now - nearSinceMs >= QUEUE_SEC * 1000UL);
}

// ---------- Registrering af trin ----------

void updateDetection(float cm) {
  unsigned long now = millis();

  if (cm < 0) {
    naStreak++;
    if (naStreak < NA_FAR_N) return;             // enkelte NA ignoreres
    cm = (baseline > 0) ? baseline : FAR_CM;     // mange NA i træk = tomt = baggrund
  } else {
    naStreak = 0;
  }
  if (baseline > 0 && cm > baseline) cm = baseline;   // længere væk end baggrunden = baggrund

  win[winIdx] = cm;
  winIdx = (winIdx + 1) % MED_N;
  if (winCount < MED_N) winCount++;
  if (winCount < MED_N) return;                  // vent til vinduet er fyldt

  medCm = medianOfWindow();

  if (!timeIsValid()) return;                    // hændelser kræver, at klokken er stillet

  if (level < 0) {                               // første gang: sæt startniveau
    level = medCm;
    levelSinceMs = now;
    if (baseline > 0 && medCm < baseline * CLOSE_FRACTION) {   // nogen står allerede ved sensoren
      totalIn++;
      eventId++;
      lastEvent = "ind";
      lastFrom = baseline;
      lastTo = medCm;
      lastDurSec = 0;
      saveStep(lastEvent);
    }
    return;
  }

  float diff = medCm - level;
  int sign = (diff < 0) ? -1 : 1;

  if (fabs(diff) >= STEP_CM) {
    if (sign == holdSign) holdCount++;
    else { holdSign = sign; holdCount = 1; }
  } else {
    holdCount = 0;
    holdSign = 0;
    level += 0.1 * diff;                         // følg små ændringer langsomt
  }

  if (holdCount >= HOLD_N && now - levelSinceMs >= MIN_GAP_MS) {   // et rigtigt trin
    bool closer = (diff < 0);
    lastDurSec = (now - levelSinceMs) / 1000.0;
    lastFrom = level;
    lastTo = medCm;
    if (closer) totalIn++; else totalOut++;
    eventId++;
    lastEvent = closer ? "ind" : "ud";
    saveStep(lastEvent);

    Serial.print(closer ? "IND (tættere): " : "UD (længere væk): ");
    Serial.print(lastFrom, 0);
    Serial.print(" -> ");
    Serial.print(lastTo, 0);
    Serial.print(" cm, forrige niveau varede ");
    Serial.print(lastDurSec, 1);
    Serial.println(" sek");

    level = medCm;
    levelSinceMs = now;
    holdCount = 0;
    holdSign = 0;
  }
}

// ---------- Webside ----------

void handleRoot() {
  String html = "<!DOCTYPE html><html><head><meta charset='utf-8'>"
                "<meta name='viewport' content='width=device-width,initial-scale=1'>"
                "<title>Kø-tæller</title></head><body style='font-family:sans-serif'>"
                "<h1>Kø-tæller</h1>";
  html += "<p>Rå logning (CSV): <b>";
  html += logging ? "måler" : "stoppet";
  html += "</b> | Tid stillet: ";
  html += timeIsValid() ? "ja" : "nej (vent lidt)";
  html += "</p>";
  html += R"rawliteral(
<p>Baggrund: <b id='base'>-</b> cm &nbsp;
<a href='/calibrate'><button>Kalibrér baggrund</button></a>
<small>(tryk, når der ikke står nogen foran sensoren)</small></p>
<div id='qbar' style='display:inline-block;padding:10px 30px;border-radius:8px;background:#bbb;color:#fff;font-size:1.5em;font-weight:bold'>-</div>
<div id='light' style='width:120px;height:120px;border-radius:50%;background:#bbb;margin:10px 0'></div>
<h2 id='msg'>Venter på gæster...</h2>
<p>Velkommen (rykket tættere): <b id='in'>0</b> &nbsp;|&nbsp; Tak for i dag (gået væk): <b id='out'>0</b><br>
Sidste trin: <b id='step'>-</b></p>
<p><button id='snd'>Slå lyd til</button></p>
<h3>Afstand nu (udglattet): <span id='v'>-</span> cm</h3>
<canvas id='c' width='700' height='260' style='max-width:100%;border:1px solid #999'></canvas>
<p>Lysegrå = rå målinger. Blå = udglattet. Orange = nuværende niveau. Grå streg = grænsen for "nogen er her".<br>
<label><input type='checkbox' id='flip'> Vend grafen (stiger når nogen er tæt på)</label></p>
<script>
var raw = [];
var smooth = [];
var MAXPTS = 150;
var MAXCM = 300;
var lvl = null;
var thr = null;
var cvs = document.getElementById('c');
var ctx = cvs.getContext('2d');
var audioOn = false, ac = null;
var lastEvent = -1;
var greenUntil = 0, redUntil = 0;

function yPos(cm, flip) {
  var h = cvs.height;
  var f = Math.min(cm, MAXCM) / MAXCM;
  return flip ? f * h : h - f * h;
}

function drawLine(arr, colour, width, flip) {
  var w = cvs.width;
  ctx.strokeStyle = colour;
  ctx.lineWidth = width;
  ctx.beginPath();
  var started = false;
  for (var i = 0; i < arr.length; i++) {
    var x = i * (w / (MAXPTS - 1));
    if (arr[i] === null) { started = false; continue; }
    var y = yPos(arr[i], flip);
    if (!started) { ctx.moveTo(x, y); started = true; }
    else { ctx.lineTo(x, y); }
  }
  ctx.stroke();
}

function hLine(cm, colour, flip) {
  var w = cvs.width;
  ctx.strokeStyle = colour;
  ctx.lineWidth = 1;
  ctx.beginPath();
  ctx.moveTo(0, yPos(cm, flip));
  ctx.lineTo(w, yPos(cm, flip));
  ctx.stroke();
}

function draw() {
  var w = cvs.width, h = cvs.height;
  var flip = document.getElementById('flip').checked;
  ctx.clearRect(0, 0, w, h);
  ctx.fillStyle = '#666';
  ctx.fillText(flip ? '0 cm' : MAXCM + ' cm', 4, 12);
  ctx.fillText(flip ? MAXCM + ' cm' : '0 cm', 4, h - 4);
  if (thr !== null) hLine(thr, '#888', flip);
  if (lvl !== null) hLine(lvl, '#f80', flip);
  drawLine(raw, '#ccc', 1, flip);
  drawLine(smooth, '#1f77b4', 2, flip);
  ctx.lineWidth = 1;
}

function beep(freq, dur) {
  if (!audioOn || !ac) return;
  var o = ac.createOscillator();
  var g = ac.createGain();
  o.frequency.value = freq;
  g.gain.value = 0.2;
  o.connect(g);
  g.connect(ac.destination);
  o.start();
  o.stop(ac.currentTime + dur);
}

function speak(txt) {
  if (!audioOn || !('speechSynthesis' in window)) return;
  var u = new SpeechSynthesisUtterance(txt);
  u.lang = 'da-DK';
  speechSynthesis.speak(u);
}

document.getElementById('snd').onclick = function () {
  audioOn = true;
  ac = new (window.AudioContext || window.webkitAudioContext)();
  this.textContent = 'Lyd er slået til';
  beep(660, 0.15);
  speak('Lyd er slået til');
};

setInterval(function () {
  fetch('/status').then(function (r) { return r.json(); }).then(function (s) {
    lvl = s.level;
    thr = s.thr;
    document.getElementById('v').textContent = (s.med === null) ? '-' : s.med;
    raw.push(s.cm);
    smooth.push(s.med);
    if (raw.length > MAXPTS) { raw.shift(); smooth.shift(); }
    draw();

    document.getElementById('in').textContent = s.in;
    document.getElementById('out').textContent = s.out;
    document.getElementById('step').textContent =
      (s.event === 0) ? '-' : (s.from + ' til ' + s.to + ' cm (forrige niveau varede ' + s.dur + ' sek)');
    document.getElementById('base').textContent =
      s.cal ? 'måler...' : (s.base === null ? 'ikke målt - tryk Kalibrér' : s.base);

    var q = document.getElementById('qbar');
    if (s.cal) { q.textContent = 'Kalibrerer...'; q.style.background = '#26c'; }
    else if (s.base === null) { q.textContent = 'Kalibrér først'; q.style.background = '#e80'; }
    else { q.textContent = s.queue ? 'KØ' : 'Ingen kø'; q.style.background = s.queue ? '#d22' : '#2a2'; }

    var m = document.getElementById('msg');
    if (lastEvent === -1) {
      lastEvent = s.event;                 // ignorér gamle hændelser ved første indlæsning
    } else if (s.event !== lastEvent) {
      lastEvent = s.event;
      if (s.last === 'ind') {
        m.textContent = 'Velkommen!';
        greenUntil = Date.now() + 5000;
        beep(880, 0.25);
        speak('Velkommen!');
      } else {
        m.textContent = 'Tak for i dag!';
        redUntil = Date.now() + 5000;
        beep(440, 0.4);
        speak('Tak for i dag!');
      }
    }

    var light = document.getElementById('light');
    if (Date.now() < greenUntil) light.style.background = '#2a2';
    else if (Date.now() < redUntil) light.style.background = '#d22';
    else light.style.background = '#bbb';
  });
}, 200);
</script>
<p><a href='/start'><button>Start rå logning (CSV)</button></a>
<a href='/stop'><button>Stop</button></a>
<a href='/download'><button>Download rå CSV</button></a>
<a href='/downloadsteps'><button>Download rykninger</button></a>
<a href='/clear'><button>Slet data</button></a></p>
</body></html>)rawliteral";
  server.send(200, "text/html", html);
}

void redirectHome() {
  server.sendHeader("Location", "/");
  server.send(303);
}

void handleStart() { logging = true;  redirectHome(); }
void handleStop()  { logging = false; redirectHome(); }

void handleCalibrate() {
  calibrating = true;
  calStartMs = millis();
  calN = 0;
  redirectHome();
}

// Giver siden de seneste tal og hændelser som JSON
void handleStatus() {
  String j = "{\"cm\":";
  j += (lastCm < 0) ? "null" : String(lastCm, 1);
  j += ",\"med\":";
  j += (medCm < 0) ? "null" : String(medCm, 1);
  j += ",\"level\":";
  j += (level < 0) ? "null" : String(level, 1);
  j += ",\"base\":";
  j += (baseline < 0) ? "null" : String(baseline, 0);
  j += ",\"thr\":";
  j += (baseline < 0) ? "null" : String(baseline * CLOSE_FRACTION, 0);
  j += ",\"cal\":";
  j += calibrating ? "true" : "false";
  j += ",\"queue\":";
  j += queueNow ? "true" : "false";
  j += ",\"in\":" + String(totalIn);
  j += ",\"out\":" + String(totalOut);
  j += ",\"from\":" + String(lastFrom, 0);
  j += ",\"to\":" + String(lastTo, 0);
  j += ",\"dur\":" + String(lastDurSec, 1);
  j += ",\"event\":" + String(eventId);
  j += ",\"last\":\"" + lastEvent + "\"}";
  server.send(200, "application/json", j);
}

void sendFile(const char* path, const char* name) {
  File f = LittleFS.open(path, "r");
  server.sendHeader("Content-Disposition", String("attachment; filename=") + name);
  server.streamFile(f, "text/csv");
  f.close();
}

void handleDownload()      { sendFile(RAW_FILE, "afstand.csv"); }
void handleDownloadSteps() { sendFile(STEP_FILE, "rykninger.csv"); }

void handleClear() {                             // sletter data, men beholder baggrunden
  LittleFS.remove(RAW_FILE);
  LittleFS.remove(STEP_FILE);
  ensureHeader(RAW_FILE, "dato,tid,afstand_cm");
  ensureHeader(STEP_FILE, "dato,tid,retning,fra_cm,til_cm,varighed_forrige_niveau_sek");
  totalIn = 0; totalOut = 0;
  lastDurSec = 0; lastFrom = 0; lastTo = 0;
  winCount = 0; winIdx = 0; naStreak = 0;
  level = -1; medCm = -1;
  holdCount = 0; holdSign = 0;
  nearSinceMs = 0; farSinceMs = 0; queueNow = false;
  redirectHome();
}

// ---------- setup og loop ----------

void setup() {
  Serial.begin(115200);
  pinMode(TRIG_PIN, OUTPUT);
  pinMode(ECHO_PIN, INPUT);

  strip.begin();
  strip.setBrightness(LED_BRIGHTNESS);
  showColor(0, 0, 255);                          // blå = starter og forbinder til Wi-Fi

  LittleFS.begin();
  ensureHeader(RAW_FILE, "dato,tid,afstand_cm");
  ensureHeader(STEP_FILE, "dato,tid,retning,fra_cm,til_cm,varighed_forrige_niveau_sek");
  loadBaseline();                                // hent gemt baggrund, hvis der er en

  WiFi.mode(WIFI_STA);
  WiFi.begin(WIFI_NAME, WIFI_PASSWORD);
  Serial.print("Forbinder til Wi-Fi");
  while (WiFi.status() != WL_CONNECTED) {
    delay(500);
    Serial.print(".");
  }
  Serial.println();
  Serial.print("Open in browser: http://");
  Serial.println(WiFi.localIP());

  configTime("CET-1CEST,M3.5.0,M10.5.0/3", "pool.ntp.org", "time.google.com");

  server.on("/", handleRoot);
  server.on("/start", handleStart);
  server.on("/stop", handleStop);
  server.on("/calibrate", handleCalibrate);
  server.on("/status", handleStatus);
  server.on("/download", handleDownload);
  server.on("/downloadsteps", handleDownloadSteps);
  server.on("/clear", handleClear);
  server.begin();

  stripState = -1;
  updateStrip();                                 // orange = kalibrér, grøn = klar
}

void loop() {
  server.handleClient();

  if (millis() - lastMeasure >= INTERVAL) {
    lastMeasure = millis();
    lastCm = measureDistance();
    if (calibrating) {
      collectCalibration(lastCm);                // måler baggrunden
    } else {
      updateDetection(lastCm);                   // udglatning og trin
      updateQueue();                             // kø
    }
    updateStrip();                               // farve efter tilstand

    if (millis() - lastSend >= SEND_INTERVAL) {  // send til serveren (AWS)
      lastSend = millis();
      sendDistance(lastCm);
    }

    if (logging) {                               // valgfrit: gem også i CSV
      if (timeIsValid()) logMeasurement(lastCm);
    }
  }
}