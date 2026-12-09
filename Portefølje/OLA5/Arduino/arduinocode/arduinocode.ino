// ============================================================
// OLA5 opgave 1 - Threshold Customer Counting
// Persontæller med én fast HC-SR04 ultralydssensor på en ESP8266.
//
// Hardware
//   Board:   NodeMCU 1.0 (ESP-12E Module). Serial Monitor: 115200 baud.
//   HC-SR04: VCC = 3V3, GND = G, Trig = D5, Echo = D6 (direkte, ingen
//            spændingsdeler ved 3V3-forsyning).
//   Buzzer:  + = D1, - = G.
//
// Algoritme
//   1. Baggrund: sensoren lærer selv afstanden til det, den normalt ser
//      (median af de første 5 målinger), og følger med, hvis den ændrer sig.
//   2. Tærskel: noget er i strålen, når afstanden er mindst marginCm
//      kortere end baggrunden.
//   3. Passage: første måling under tærsklen starter passagen. Den slutter
//      efter gapMs uden registrering eller senest efter maxMs. Dommen
//      falder dermed altid inden for 5 sekunder.
//   4. Klassifikation: en person kræver mindst minMs varighed, minReads
//      registreringer og en mindste afstand over minCm. Afbrydes passagen
//      af tidsgrænsen, skal afstanden desuden have varieret (moveStd),
//      ellers er det en genstand, der står stille.
//   5. Retning: sensoren monteres skråt i forhold til gåretningen. En person
//      på vej mod sensoren giver faldende afstand, en person på vej væk
//      stigende. Hældningen (cm/s) findes med lineær regression af afstand
//      mod tid. Under minSlope eller minChange er retningen ukendt.
//        Bord: på siden af gangen, drejet ca. 45° mod gåretningen.
//        Loft: hældet ca. 30° fra lodret mod gåretningen.
//
// Dataflow
//   - events.csv og raw.csv gemmes lokalt i flash (LittleFS) som backup.
//   - Passager og hver RAW_UPLOAD_EVERY. måling sendes hvert 10. sekund
//     til plumber-API'et (SERVER_URL), som skriver til MySQL.
//   - Status og kapacitetsalarm sendes til Discord via webhook.
//
// Brug: åbn IP-adressen fra Serial Monitor i en browser på samme netværk.
// ============================================================

#include <ESP8266WiFi.h>
#include <ESP8266WebServer.h>
#include <ESP8266HTTPClient.h>
#include <WiFiClientSecure.h>
#include <LittleFS.h>
#include <time.h>
#include <sys/time.h>
#include <math.h>

// Lydtyper. Skal stå øverst, fordi Arduino IDE genererer funktions-
// prototyper i toppen af filen, og de skal kende typerne.
struct Tone { uint16_t f; uint16_t len; };                    // frekvens i Hz, længde
struct Song { const char* name; const Tone* t; uint8_t n; uint16_t ms16; };
struct Entry { Song s; bool jingle; };                        // jingle = egen komposition
#define SONG(navn, liste, tempo) { navn, liste, sizeof(liste) / sizeof(Tone), tempo }

const char* WIFI_NAME = "Casper IPhone";
const char* WIFI_PASSWORD = "kattemis";         
const char* TIME_ZONE = "CET-1CEST,M3.5.0,M10.5.0/3";   // dansk tid med sommertid

// Database via plumber-API på Ubuntu-serveren (se ola5_server/).
// API_KEY skal matche nøglen i serverens .env.
const char* SERVER_URL = "http://13.62.102.246:8000";
const char* API_KEY = "Storefedeapiwww2026";
const char* LOCATION = "EK Lyngby";       // gemmes i kolonnen location
// EKSTRA sendes med i hver JSON-besked som "ekstra". Skift teksten for at se den nå hele vejen til MySQL
const char* EKSTRA = "kurtverner";
const unsigned long UPLOAD_EVERY_MS = 10000;     // send samlet hvert 10. sekund
const int RAW_UPLOAD_EVERY = 5;                  // hver 5. måling = 2 pr. sekund

// Discord-webhook til kanalen #persontæller. Tom streng = sender ikke.
const char* DISCORD_WEBHOOK = "https://discord.com/api/webhooks/1577391880122146816/i_z_xc8V99TgAqMmXDMnqXcgv3PE3749Byhdy9i39mU0if4acnPLii0araLy-K2mYXL_";

// Grupper og opholdstid
const uint32_t GROUP_MS = 900;       // en passage længere end dette ...
const float    GROUP_STD = 8.0f;     // ... med residualspredning på mindst dette (cm) = 2 personer
const uint32_t STOP_MS = 3000;       // så længe i strålen = "stoppede op"

const uint8_t TRIG_PIN = D5;
const uint8_t ECHO_PIN = D6;
const uint8_t SPEAKER_PIN = D1;

const float MAX_CM = 200.0f;                     // længere væk regnes som intet ekko
const unsigned long ECHO_TIMEOUT_US = 12000;     // svarer til ca. 2 m
const char* EVENTS_PATH = "/events.csv";
const char* RAW_PATH = "/raw.csv";
const size_t MAX_FILE_BYTES = 300000;

// ==== LOGIK START ====
// Ren C++ uden Arduino-afhængigheder, så logikken kan testes på en pc.
#define INIT_N 5
#define SAMPLE_MS 100

struct Cfg {
  float    marginCm = 15.0f;   // så meget tættere end baggrunden = noget i strålen
  uint32_t gapMs = 700;        // pause uden registrering, der afslutter en passage
  uint32_t maxMs = 4000;       // maksimal måletid pr. passage
  uint32_t minMs = 300;        // kortere passager er ikke en person
  int      minReads = 3;       // færre registreringer er ikke en person
  float    minCm = 40.0f;      // tættere på er en hånd eller genstand
  float    moveStd = 2.0f;     // ved tidsgrænse: krævet variation (cm)
  float    maxCm = 200.0f;
  float    minSlope = 5.0f;    // retning: mindste hældning (cm/s)
  float    minChange = 3.0f;   // retning: mindste samlede afstandsændring (cm)
  bool     flip = false;       // byt IND og UD
};

struct Event {
  uint32_t startMs;
  uint32_t durMs;      // tid med noget i strålen
  uint32_t concMs;     // tid fra start til dom
  float    minCm;
  float    stdCm;
  int      reads;
  bool     forced;     // afsluttet af tidsgrænsen
  bool     person;
  float    slope;      // cm/s, negativ = på vej mod sensoren
  float    residCm;    // residualspredning (cm): stor = flere kroppe
  int      dir;        // +1 IND, -1 UD, 0 ukendt
};

struct Detector {
  Cfg      c;
  // Baggrund
  float    base;
  bool     ready;
  float    initVal[INIT_N];
  int      initN, initTry;
  int      farN;
  float    farSum;
  uint32_t nearSince;
  // Igangværende passage
  bool     occ, inEvent, suppress;
  uint32_t evStart, lastOcc;
  int      reads;
  float    minD, mean, m2;
  float    st, sd, stt, stdd;    // summer til regression af afstand mod tid
  float    sdd;                  // kvadratsum af afstand (til residualer)
  uint32_t noise;
};

static void detClearEvent(Detector& t) {
  t.inEvent = false;
  t.reads = 0;
  t.minD = 9999.0f;
  t.mean = 0;
  t.m2 = 0;
  t.st = 0;
  t.sd = 0;
  t.stt = 0;
  t.stdd = 0;
  t.sdd = 0;
}

void detReset(Detector& t) {
  t.base = 0;
  t.ready = false;
  t.initN = 0;
  t.initTry = 0;
  t.farN = 0;
  t.farSum = 0;
  t.nearSince = 0;
  t.occ = false;
  t.suppress = false;
  t.noise = 0;
  detClearEvent(t);
}

// Lærer baggrunden løbende, én måling ad gangen:
//  - Start: median af de første 5 gyldige målinger.
//  - 5 målinger i træk længere væk end baggrund + margin: baggrunden
//    flyttes ud (fx hvis nogen stod i strålen ved opstart).
//  - Et objekt, der står stille tættere på i 60 s, bliver ny baggrund.
//  - Målinger tæt på baggrunden justerer den langsomt (2 % pr. måling).
void detLearn(Detector& t, float d, uint32_t now) {
  if (!t.ready) {
    t.initTry++;
    if (d >= 0 && t.initN < INIT_N) t.initVal[t.initN++] = d;
    if (t.initN >= INIT_N) {
      for (int i = 1; i < INIT_N; i++) {            // indsætningssortering, tag medianen
        float v = t.initVal[i];
        int j = i - 1;
        while (j >= 0 && t.initVal[j] > v) {
          t.initVal[j + 1] = t.initVal[j];
          j--;
        }
        t.initVal[j + 1] = v;
      }
      t.base = t.initVal[INIT_N / 2];
      t.ready = true;
    } else if (t.initTry >= 3 * INIT_N) {
      float best = -1.0f;                           // for få ekkoer: brug det længste
      for (int i = 0; i < t.initN; i++) {
        if (t.initVal[i] > best) best = t.initVal[i];
      }
      // Under 3 gyldige målinger er der intet at stole på (åbent rum).
      t.base = t.initN >= 3 ? best : t.c.maxCm;
      t.ready = true;
    }
    return;
  }

  if (d < 0) return;                                // tabt ekko ændrer ikke baggrunden

  float b = t.base;
  if (d > b + t.c.marginCm) {
    t.nearSince = 0;
    t.farN++;
    t.farSum += d;
    if (t.farN >= 5) {
      t.base = t.farSum / (float)t.farN;
      t.farN = 0;
      t.farSum = 0;
    }
    return;
  }
  t.farN = 0;
  t.farSum = 0;

  if (d < b - t.c.marginCm) {
    if (t.nearSince == 0) {
      t.nearSince = now ? now : 1;
    } else if (now - t.nearSince > 60000UL) {
      t.base = d;
      t.nearSince = 0;
    }
    return;
  }
  t.nearSince = 0;
  t.base += (d - b) * 0.02f;
}

static void detFinish(Detector& t, uint32_t now, bool forced, Event& out) {
  out.startMs = t.evStart;
  out.durMs = (t.lastOcc - t.evStart) + SAMPLE_MS;
  out.concMs = now - t.evStart;
  out.minCm = t.minD;
  out.stdCm = t.reads > 1 ? sqrtf(t.m2 / (float)(t.reads - 1)) : 0.0f;
  out.reads = t.reads;
  out.forced = forced;
  out.person = out.durMs >= t.c.minMs && t.reads >= t.c.minReads &&
               t.minD >= t.c.minCm && (!forced || out.stdCm >= t.c.moveStd);
  // Retning: hældning (cm/s) af afstand mod tid, mindste kvadraters metode.
  out.slope = 0;
  out.residCm = 0;
  out.dir = 0;
  float n = (float)t.reads;
  float den = n * t.stt - t.st * t.st;
  if (t.reads >= 3 && den > 1e-6f) {
    out.slope = (n * t.stdd - t.st * t.sd) / den;
    // Residualspredning: afstandens afvigelse fra regressionslinjen.
    float sxx = t.stt - t.st * t.st / n;
    float sxy = t.stdd - t.st * t.sd / n;
    float syy = t.sdd - t.sd * t.sd / n;
    float rss = syy - out.slope * sxy;
    if (t.reads > 2 && rss > 0) out.residCm = sqrtf(rss / (n - 2.0f));
    (void)sxx;
    float span = (t.lastOcc - t.evStart) / 1000.0f;
    float change = out.slope * span;
    if (change < 0) change = -change;
    float as = out.slope < 0 ? -out.slope : out.slope;
    if (out.person && as >= t.c.minSlope && change >= t.c.minChange) {
      bool nearer = out.slope < 0;                  // på vej mod sensoren = IND
      out.dir = (nearer != t.c.flip) ? 1 : -1;
    }
  }
  detClearEvent(t);
}

// Modtager én måling ad gangen. Returnerer true, når en passage er
// afsluttet og lagt i "out" (også når det ikke var en person).
bool detFeed(Detector& t, float d, uint32_t now, Event& out) {
  if (!t.ready) {
    t.occ = false;
    return false;
  }
  bool occ = (d >= 0) && (d < t.base - t.c.marginCm);
  t.occ = occ;

  // Et objekt, der stod stille ved tidsgrænsen, ignoreres, til strålen er fri.
  if (t.suppress) {
    if (occ) t.lastOcc = now;
    else if (now - t.lastOcc > t.c.gapMs) t.suppress = false;
    return false;
  }

  if (occ) {
    t.lastOcc = now;
    if (!t.inEvent) {
      detClearEvent(t);
      t.inEvent = true;
      t.evStart = now;
    }
    t.reads++;
    if (d < t.minD) t.minD = d;
    float dl = d - t.mean;                          // Welford: løbende varians
    t.mean += dl / (float)t.reads;
    t.m2 += dl * (d - t.mean);
    float ts = (now - t.evStart) / 1000.0f;        // sekunder siden start
    t.st += ts;
    t.sd += d;
    t.stt += ts * ts;
    t.stdd += ts * d;
    t.sdd += d * d;
  }

  if (!t.inEvent) return false;

  // Et enkelt falsk ekko må ikke starte en passage.
  if (t.reads < 2 && (now - t.lastOcc) > 4UL * SAMPLE_MS) {
    t.noise++;
    detClearEvent(t);
    return false;
  }

  bool gapDone = (now - t.lastOcc) > t.c.gapMs;
  bool tooLong = (now - t.evStart) > t.c.maxMs;
  if (!gapDone && !tooLong) return false;

  bool forced = tooLong && !gapDone;
  detFinish(t, now, forced, out);
  if (forced) t.suppress = true;
  return true;
}
// ==== LOGIK SLUT ====

ESP8266WebServer server(80);
Detector T;
int cntPerson = 0;
int cntOther = 0;
int cntIn = 0;
int cntOut = 0;
int cntGroup = 0;                     // passager vurderet som 2 personer side om side
int cntStop = 0;                      // personer i strålen længere end STOP_MS
uint32_t durSum = 0, durN = 0, durMax = 0;   // opholdstid for personer
int capacity = 20;                    // maks antal inde, kan ændres i dashboardet
int insideOffset = 0, unkOffset = 0;  // nulpunkt sat af "Nulstil inde"
bool fullFlag = false;
int discordEveryMin = 0;              // status til Discord hvert x min, 0 = fra
String discordPending = "";
String discordMsg = "Ikke sendt endnu.";
uint32_t nextSummaryAt = 0;
bool placeCeiling = false;            // false = bord, true = loft
String statusMessage = "Starter.";

// Optagetimer: måler i recMin minutter og stopper selv. 0 = ingen slut.
bool recOn = true;                    // false = stoppet, sensoren måler ikke
uint32_t recEndAt = 0;                // millis() hvor optagelsen slutter
uint16_t recMin = 0;                  // længden af den aktuelle optagelse (min)

// Seneste passager til dashboardet
struct Row {
  char t[9];
  uint32_t dur;
  uint32_t conc;
  float minCm;
  bool person;
  bool forced;
  int dir;
  float slope;
};
const int NROWS = 10;
Row rows[NROWS];
int rowN = 0;

// Seneste minut af målinger til grafen (én pr. halve sekund)
const int NHIST = 120;
float hist[NHIST];
int histPos = 0;
uint32_t lastHist = 0;
float lastD = -1.0f;
uint32_t lastRaw = 0;

// ------------------------------------------------------------
// Dashboard (HTML, CSS og JavaScript)
// ------------------------------------------------------------
const char PAGE[] PROGMEM = R"rawliteral(<!DOCTYPE html>
<html lang="da"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1">
<title>Persontæller</title>
<style>
:root{--bg:#0e151d;--card:#17212c;--line:#263445;--tx:#e9eff5;--mut:#8fa1b3;--ok:#3ddc97;--warn:#ffb454;--ac:#4cc2ff;--bad:#ff6b6b}
*{box-sizing:border-box}body{margin:0;background:var(--bg);color:var(--tx);font:15px/1.4 system-ui,sans-serif}
main{max-width:760px;margin:0 auto;padding:14px}
h1{font-size:22px;margin:0}.top{display:flex;justify-content:space-between;align-items:center;margin-bottom:10px}
.pill{background:var(--card);border:1px solid var(--line);border-radius:99px;padding:5px 12px;font-size:13px}
.card{background:var(--card);border:1px solid var(--line);border-radius:12px;padding:12px;margin-bottom:10px}
.card h2{font-size:12px;letter-spacing:.08em;text-transform:uppercase;color:var(--mut);margin:0 0 8px}
.grid{display:grid;grid-template-columns:2fr 1fr;gap:8px}
.grid3{display:grid;grid-template-columns:1fr 1fr 1fr;gap:8px;margin-top:8px}
.big.i b{color:var(--ok);font-size:40px}.big.u b{color:var(--warn);font-size:40px}.big.q b{color:var(--mut);font-size:40px}
.big{background:var(--card);border:1px solid var(--line);border-radius:12px;text-align:center;padding:12px 4px}
.big b{display:block;font-size:54px;line-height:1.1}.big span{color:var(--mut);font-size:12px;letter-spacing:.1em}
.big.p b{color:var(--ok)}.big.inde b{color:var(--ac)}.big.inde small{font-size:24px;color:var(--mut)}.big.inde.full{border-color:var(--bad)}.big.inde.full b{color:var(--bad)}.big.o b{font-size:34px;color:var(--mut)}
canvas{width:100%;height:190px;display:block}
table{width:100%;border-collapse:collapse}th,td{text-align:left;padding:5px 6px;border-bottom:1px solid var(--line);font-size:14px}
th{color:var(--mut);font-weight:500}
label{display:inline-block;margin:4px 10px 4px 0;color:var(--mut);font-size:13px}
input,select,button{background:#0e151d;color:var(--tx);border:1px solid var(--line);border-radius:8px;padding:7px 9px;font:inherit}
input{width:80px}input[type=checkbox]{width:auto;margin:0 4px 0 0;vertical-align:middle}button{cursor:pointer}button.go{background:#2d6cb0;border-color:#2d6cb0}
.mut{color:var(--mut);font-size:13px}.ja{color:var(--ok)}.nej{color:var(--mut)}
a.btn{display:inline-block;text-decoration:none;color:var(--tx);background:#0e151d;border:1px solid var(--line);border-radius:8px;padding:7px 9px}
</style></head><body><main>
<div class="top"><h1>Persontæller</h1><span class="pill" id="pill">...</span></div>
<div class="mut" id="msg" style="margin-bottom:8px"></div>
<div class="card" style="margin-bottom:10px"><h2>Optagelse</h2>
<label>Minutter <input id="recMin" type="number" min="0" max="1440" value="5" style="width:70px"></label>
<label><input id="recNul" type="checkbox" checked> Nulstil først</label>
<button onclick="recStart()">▶ Start</button> <button onclick="act('/recstop')">■ Stop</button>
<div id="recTxt" class="mut" style="margin-top:6px"></div></div>
<div class="grid">
<div class="big p"><b id="cP">0</b><span>PERSONER</span></div>
<div class="big o"><b id="cO">0</b><span>IKKE PERSON</span></div>
</div>
<div class="big inde" id="indeBox" style="margin-top:8px"><b><span id="cInde">0</span><small id="cCap"> / 20</small></b><span>INDE NU</span><div class="mut" id="indeTxt" style="margin-top:4px"></div>
<button style="margin-top:6px" onclick="act('/resetinside')">Nulstil inde</button></div>
<div class="grid3">
<div class="big i"><b id="cI">0</b><span id="nI">IND</span></div>
<div class="big u"><b id="cU">0</b><span id="nU">UD</span></div>
<div class="big q"><b id="cQ">0</b><span>UKENDT RETNING</span></div>
</div>
<div style="margin-top:8px"><button id="muteBtn" onclick="mute()">Lyd</button> <button id="flipBtn" onclick="flip()">Byt IND og UD</button> <span class="mut" id="placeTxt"></span></div>
<div class="card" style="margin-top:10px"><h2>Afstand, seneste minut</h2><canvas id="cv" width="720" height="190"></canvas>
<div class="mut" id="cvTxt"></div></div>
<div class="card"><h2>Ophold og grupper</h2><div id="dwell" class="mut"></div></div>
<details class="card"><summary>Lydboks</summary>
<div class="mut" style="margin:8px 0 4px">Velkomst (ind)</div><div id="boxW"></div>
<div class="mut" style="margin:10px 0 4px">Farvel (ud)</div><div id="boxB"></div></details>
<div class="card"><h2>1:1 test mod facit</h2>
<label><span id="fnI">Gik IND</span> <input id="facI" type="number" min="0"></label>
<label><span id="fnU">Gik UD</span> <input id="facU" type="number" min="0"></label>
<div id="facTxt" class="mut"></div></div>
<div class="card"><h2>Seneste passager</h2>
<table><thead><tr><th>Tid</th><th>Varighed</th><th>Nærmest</th><th>Dom efter</th><th>Person?</th><th>Retning</th><th>cm/s</th></tr></thead><tbody id="tbl"></tbody></table></div>
<details class="card"><summary>Indstillinger</summary><div style="margin-top:8px">
<label>Placering <select id="sPlace" onchange="preset()"><option value="table">Bord (på skrå, ca. 45°)</option><option value="ceiling">Loft (hældet ca. 30°)</option></select></label><br>
<label>Navne <select id="sNames" onchange="render()"><option value="io">IND / UD</option><option value="lr">FRA HØJRE / FRA VENSTRE</option></select></label><br>
<label>Distance målt fra: <input id="sMar" type="number" min="3" max="100"></label>
<label>Maks sek pr. person <input id="sEv" type="number" min="2" max="5"></label>
<label>Maks inde <input id="sCap" type="number" min="1" max="999"></label>
<label>Discord-status hver min <input id="sDmin" type="number" min="0" max="1440"></label>
<button onclick="act('/discordtest')">Send test til Discord</button><br>
<label>Lyd <select id="sSrv"><option value="1">Alt</option><option value="2">Kun klassikere</option><option value="3">Kun jingler</option><option value="0">Fra</option></select></label>
<button class="go" onclick="save()">Gem</button>
<div class="mut" style="margin-top:6px">Distance målt fra: hvor mange cm tættere end baggrunden noget skal være, før det tæller. Baggrunden lærer sig selv. Lyd: en tilfældig velkomst ved ind og et tilfældigt farvel ved ud. Klassikerne er fra før 1929.</div>
</div></details>
<div class="card"><a class="btn" href="/events.csv" download="events.csv">Hent events.csv</a>
<a class="btn" href="/raw.csv" download="raw.csv">Hent raw.csv</a>
<button onclick="nulstil()">Nulstil alt</button></div>
<div class="mut" id="foot"></div>
</main><script>
var L=null,inited=false,clk=0;
function $(i){return document.getElementById(i)}
function preset(){$('sMar').value=$('sPlace').value==='ceiling'?30:15}
var lastMode=1;
function act(u){fetch(u,{method:'POST'}).then(poll)}
function recStart(){var m=parseInt($('recMin').value)||0;var go=function(){return fetch('/rec?min='+m,{method:'POST'}).then(poll)};
if($('recNul').checked){if(!confirm('Nulstil alt og start en ny optagelse?'))return;fetch('/nulstil',{method:'POST'}).then(go)}else go()}
function mute(){var m=L.srv?0:lastMode;fetch('/config?lyd='+m).then(poll)}
function play(p,i){fetch('/play?p='+p+'&i='+i)}
function songs(){fetch('/songs').then(function(r){return r.json()}).then(function(j){
  ['w','b'].forEach(function(p){var h='';j[p].forEach(function(n,i){h+='<button style="margin:3px" onclick="play(\''+p+'\','+i+')">'+n+'</button>'});$(p==='w'?'boxW':'boxB').innerHTML=h})
}).catch(function(){})}
function flip(){fetch('/config?flip='+(L.flip?0:1)).then(poll)}
function save(){fetch('/config?place='+$('sPlace').value+'&margin='+$('sMar').value+'&maxev='+$('sEv').value+'&lyd='+$('sSrv').value+'&cap='+$('sCap').value+'&dmin='+$('sDmin').value).then(poll)}
function nulstil(){if(confirm('Slette alle passager og målinger?'))fetch('/nulstil',{method:'POST'}).then(poll)}
function draw(){
  var c=$('cv'),g=c.getContext('2d'),W=c.width,H=c.height,h=L.h,mx=L.mx,n=h.length;
  g.clearRect(0,0,W,H);g.strokeStyle='#263445';g.lineWidth=1;g.fillStyle='#8fa1b3';g.font='12px sans-serif';
  for(var k=0;k<=4;k++){var y=H-14-(H-24)*k/4;g.beginPath();g.moveTo(34,y);g.lineTo(W,y);g.stroke();g.fillText(Math.round(mx*k/4),2,y+4)}
  function Y(v){return H-14-(H-24)*Math.min(v,mx)/mx}
  function X(i){return 34+(W-34)*i/(n-1)}
  if(L.b>0){g.setLineDash([6,4]);g.strokeStyle='#8fa1b3';g.beginPath();g.moveTo(34,Y(L.b));g.lineTo(W,Y(L.b));g.stroke();
    g.strokeStyle='#ffb454';g.beginPath();g.moveTo(34,Y(L.b-L.m));g.lineTo(W,Y(L.b-L.m));g.stroke();g.setLineDash([])}
  g.strokeStyle='#4cc2ff';g.lineWidth=2;g.beginPath();var pen=false;
  for(var i=0;i<n;i++){if(h[i]<0){pen=false;continue}if(!pen){g.moveTo(X(i),Y(h[i]));pen=true}else g.lineTo(X(i),Y(h[i]))}
  g.stroke();
  g.fillStyle='#ff6b6b';
  for(var i=0;i<n;i++){if(h[i]>=0&&L.b>0&&h[i]<L.b-L.m){g.beginPath();g.arc(X(i),Y(h[i]),3,0,6.3);g.fill()}}
}
function render(){
  if(!L)return;
  $('pill').textContent=L.s;$('msg').textContent=L.msg;
  $('recTxt').textContent=!L.rec?'Stoppet. Sensoren måler ikke.':(L.recl<0?'Optager uden slut.':'Optager. '+Math.floor(L.recl/60)+':'+('0'+(L.recl%60)).slice(-2)+' tilbage.');
  if(L.srv)lastMode=L.srv;
  $('cInde').textContent=L.inside;$('cCap').textContent=' / '+L.cap;
  $('indeBox').className='big inde'+(L.inside>=L.cap?' full':'');
  $('indeTxt').textContent=(L.inside>=L.cap?'FULDT! ':'')+(L.unkh>0?'Usikkerhed: '+L.unkh+' person'+(L.unkh>1?'er':'')+' uden retning siden nulstilling, så tallet kan være op til '+L.unkh+' skævt.':'Alle personer har fået en retning.');
  $('dwell').innerHTML='Gennemsnitligt ophold: '+L.avgd+' s. Længste: '+L.maxd+' s.<br>Stoppede op (over 3 s): '+L.stops+'. Grupper (talt som 2): '+L.grp+'.<br>Discord: '+L.dmsg+'<br>Database: '+L.up;$('muteBtn').textContent=L.srv?'🔊 Lyd til':'🔇 Lyd fra';
  $('cP').textContent=L.p;$('cO').textContent=L.o;
  $('cI').textContent=L.in;$('cU').textContent=L.out;$('cQ').textContent=L.p-L.in-L.out;
  var lr=$('sNames').value==='lr',nA=lr?'FRA HØJRE':'IND',nB=lr?'FRA VENSTRE':'UD';
  $('nI').textContent=nA;$('nU').textContent=nB;$('fnI').textContent='Gik '+nA.toLowerCase();$('fnU').textContent='Gik '+nB.toLowerCase();
  $('flipBtn').textContent='Byt '+nA.toLowerCase()+' og '+nB.toLowerCase()+' (nu: nærmere = '+(L.flip?nB:nA).toLowerCase()+')';
  $('placeTxt').textContent=L.ceil?'Loft: hæld sensoren ca. 30° fra lodret hen ad gåretningen.':'Bord: drej sensoren ca. 45° hen ad gåretningen. Drejet mod højre: folk fra højre går mod den.';
  $('cvTxt').textContent='Blå = måling. Grå stiplet = baggrund ('+Math.round(L.b)+' cm). Orange stiplet = tærskel ('+Math.round(L.b-L.m)+' cm). Røde prikker = noget er der.';
  function acc(c,f){return f>0?Math.max(0,Math.round((1-Math.abs(c-f)/f)*100)):(c===0?100:0)}
  var fi=$('facI').value,fu=$('facU').value;
  if(fi!==''||fu!==''){fi=+fi||0;fu=+fu||0;
    $('facTxt').innerHTML='Personer: sensor '+L.p+' mod facit '+(fi+fu)+' ('+acc(L.p,fi+fu)+' %).<br>'+nA+': '+L.in+' mod '+fi+' ('+acc(L.in,fi)+' %). '+nB+': '+L.out+' mod '+fu+' ('+acc(L.out,fu)+' %). '+(L.p-L.in-L.out)+' uden retning.'}
  else $('facTxt').textContent='Skriv hvor mange gange du gik ind og ud, så sammenligner den.';
  var t='';L.ev.forEach(function(e){t+='<tr><td>'+e[0]+'</td><td>'+(e[1]/1000).toFixed(1)+' s</td><td>'+Math.round(e[2])+' cm</td><td>'+(e[3]/1000).toFixed(1)+' s</td><td class="'+(e[4]?'ja':'nej')+'">'+(e[4]?'ja':'nej')+(e[5]?' (tidsgrænse)':'')+'</td><td>'+(e[4]?(e[6]>0?nA.toLowerCase():(e[6]<0?nB.toLowerCase():'?')):'')+'</td><td>'+e[7]+'</td></tr>'});
  $('tbl').innerHTML=t;
  $('foot').textContent='Ur '+L.t+(L.ok?'':' (ikke synkroniseret)')+'. events.csv '+L.evb+' bytes.';
  if(!inited){inited=true;$('sPlace').value=L.ceil?'ceiling':'table';$('sMar').value=L.m;$('sEv').value=L.mev;$('sSrv').value=L.srv;$('sCap').value=L.cap;$('sDmin').value=L.dmin}
  draw();
}
function poll(){
  fetch('/latest',{cache:'no-store'}).then(function(r){return r.json()}).then(function(j){
    L=j;if(!j.ok&&Date.now()-clk>8000){clk=Date.now();fetch('/settime?ms='+Date.now()).catch(function(){})}render()
  }).catch(function(){$('pill').textContent='Ingen forbindelse'})
}
setInterval(poll,500);poll();songs();
</script></body></html>)rawliteral";

// ------------------------------------------------------------
// Hjælpefunktioner
// ------------------------------------------------------------
bool clockReady() {
  return time(nullptr) > 1700000000;
}

// Tidsstempel "dato,tid.millisekunder". agoMs trækker tid fra, så
// stemplet kan pege på passagens start.
void makeStamp(char* out, size_t n, uint32_t agoMs) {
  struct timeval tv;
  gettimeofday(&tv, nullptr);
  int64_t ms = (int64_t)tv.tv_sec * 1000 + tv.tv_usec / 1000 - (int64_t)agoMs;
  time_t sec = (time_t)(ms / 1000);
  int msPart = (int)(ms % 1000);
  struct tm lt;
  localtime_r(&sec, &lt);
  char dt[24];
  strftime(dt, sizeof(dt), "%Y-%m-%d,%H:%M:%S", &lt);
  snprintf(out, n, "%s.%03d", dt, msPart);
}

void shortTime(char* out, size_t n, uint32_t agoMs) {
  char full[40];
  makeStamp(full, sizeof(full), agoMs);        // "YYYY-MM-DD,HH:MM:SS.mmm"
  snprintf(out, n, "%.8s", full + 11);
}

bool createFile(const char* path, const char* header) {
  File f = LittleFS.open(path, "w");
  if (!f) return false;
  size_t w = f.print(header);
  f.close();
  return w == strlen(header);
}

void ensureFiles() {
  if (!LittleFS.exists(EVENTS_PATH)) {
    createFile(EVENTS_PATH, "date,time,duration_ms,min_cm,std_cm,reads,person,forced,concl_ms,slope_cm_s,dir,group\n");
  }
  if (!LittleFS.exists(RAW_PATH)) {
    createFile(RAW_PATH, "date,time,distance_cm,baseline_cm,occupied\n");
  }
}

// Tæller passager i events.csv op igen, så tallene overlever en genstart.
void recountEvents() {
  cntPerson = 0;
  cntOther = 0;
  cntIn = 0;
  cntOut = 0;
  cntGroup = 0;
  File f = LittleFS.open(EVENTS_PATH, "r");
  if (!f) return;
  bool header = true;
  while (f.available()) {
    String line = f.readStringUntil('\n');
    if (header) {
      header = false;
      continue;
    }
    // Felter: date,time,duration_ms,min_cm,std_cm,reads,person,forced,concl_ms,slope_cm_s,dir,group
    const char* c = line.c_str();
    int field = 0;
    char person = 0;
    char grp = '0';
    const char* dirPtr = nullptr;
    const char* start = c;
    for (;; c++) {
      if (*c == ',' || *c == 0 || *c == '\r') {
        if (field == 6) person = *start;
        if (field == 10) dirPtr = start;
        if (field == 11) grp = *start;
        field++;
        if (*c != ',') break;
        start = c + 1;
      }
    }
    if (field < 7) continue;
    if (person == '1') {
      int n = (grp == '1') ? 2 : 1;
      if (grp == '1') cntGroup++;
      cntPerson += n;
      if (dirPtr) {
        int d = atoi(dirPtr);
        if (d > 0) cntIn += n;
        else if (d < 0) cntOut += n;
      }
    } else {
      cntOther++;
    }
  }
  f.close();
}

// ------------------------------------------------------------
// Sensor
// ------------------------------------------------------------
float pingOnce() {
  digitalWrite(TRIG_PIN, LOW);
  delayMicroseconds(2);
  digitalWrite(TRIG_PIN, HIGH);
  delayMicroseconds(10);
  digitalWrite(TRIG_PIN, LOW);
  unsigned long dur = pulseIn(ECHO_PIN, HIGH, ECHO_TIMEOUT_US);
  if (dur == 0) return -1.0f;
  float d = dur * 0.0343f / 2.0f;
  if (d < 2.0f || d > MAX_CM) return -1.0f;
  return d;
}

// Tre ping, median af de gyldige. Et enkelt falsk ekko slår ikke igennem.
float readDistance() {
  float v[3];
  int n = 0;
  for (int i = 0; i < 3; i++) {
    float d = pingOnce();
    if (d >= 0) v[n++] = d;
    delay(8);
  }
  if (n == 0) return -1.0f;
  if (n == 1) return v[0];
  if (n == 2) return (v[0] + v[1]) / 2.0f;
  float a = v[0], b = v[1], c = v[2];
  float lo = a < b ? a : b;
  float hi = a < b ? b : a;
  return c < lo ? lo : (c > hi ? hi : c);
}

// ------------------------------------------------------------
// Lyd: jingler og klassikere på buzzeren. Afspilles uden delay(), én tone
// ad gangen fra loop(), så sensoren måler uforstyrret imens.
//
// En sang er en liste af {frekvens, længde}. Længden er i 16.-dele, og
// sangens tempo angiver, hvor mange ms en 16.-del varer. Frekvens 0 = pause.
// Klassikerne er skrevet før 1929 og er dermed fri for ophavsret.
// Ny sang: opret en liste som de øvrige og tilføj den i WELCOME eller BYE.
// ------------------------------------------------------------
#define R   0
#define C4  262
#define G4  392
#define GS4 415
#define A4  440
#define B4  494
#define C5  523
#define CS5 554
#define D5  587
#define DS5 622
#define E5  659
#define F5  698
#define FS5 740
#define G5  784
#define GS5 831
#define A5  880
#define AS5 932
#define B5  988
#define C6  1047
#define D6  1175
#define DS6 1245
#define E6  1319
#define G6  1568
#define C7  2093


// ---- Egne jingler (længde i ms, tempo 1) ----
const Tone J_VELKOMMEN[] = {{D5,45},{E5,45},{R,30},{G5,45},{A5,45},{R,30},{C6,45},{D6,45},{E6,140}};
const Tone J_FANFARE[]   = {{G4,70},{C5,70},{E5,70},{G5,150},{R,40},{E5,70},{G5,240}};
const Tone J_POWERUP[]   = {{C5,40},{E5,40},{G5,40},{C6,40},{E6,40},{G6,40},{C7,180}};
const Tone J_DINGDONG[]  = {{E6,220},{R,30},{C6,380}};
const Tone J_BANE[]      = {{G5,70},{R,30},{G5,70},{A5,70},{B5,70},{R,30},{D6,260}};
const Tone J_BYEBYE[]    = {{B5,60},{A5,90},{R,60},{G5,60},{E5,220}};
const Tone J_FARVEL[]    = {{A5,55},{B5,55},{R,40},{G5,60},{E5,60},{C5,180}};
const Tone J_TROMBONE[]  = {{G5,160},{FS5,160},{F5,160},{E5,450}};

// ---- Klassikere (længde i 16.-dele) ----
const Tone K_ODE[] = {{E5,4},{E5,4},{F5,4},{G5,4},{G5,4},{F5,4},{E5,4},{D5,4},
                      {C5,4},{C5,4},{D5,4},{E5,4},{E5,6},{D5,2},{D5,8}};          // Beethoven 1824
const Tone K_CANCAN[] = {{C5,4},{D5,2},{F5,2},{E5,2},{D5,2},{G5,4},{G5,4},{G5,2},{A5,2},{E5,2},{F5,2},
                         {D5,4},{D5,4},{D5,2},{F5,2},{E5,2},{D5,2},{C5,2},{C6,2},{B5,2},{A5,2},{G5,2},{F5,2},{E5,2},{D5,2}}; // Offenbach 1858
const Tone K_TELL[] = {{G5,1},{G5,1},{G5,2},{G5,1},{G5,1},{G5,2},{G5,1},{G5,1},{C6,2},{D6,2},{E6,4},
                       {G5,1},{G5,1},{G5,2},{G5,1},{G5,1},{G5,2},{G5,1},{G5,1},{C6,2},{E6,2},{D6,4}}; // Rossini 1829
const Tone K_TYRKISK[] = {{B5,1},{A5,1},{GS5,1},{A5,1},{C6,4},{D6,1},{C6,1},{B5,1},{C6,1},{E6,4},
                          {F5*2,1},{E6,1},{DS6,1},{E6,1},{B5*2,1},{A5*2,1},{GS5*2,1},{A5*2,1},{B5*2,1},{A5*2,1},{GS5*2,1},{A5*2,1},{C7,8}};   // Mozart ca. 1783
const Tone K_ENTERTAINER[] = {{D5,1},{DS5,1},{E5,2},{C6,4},{E5,2},{C6,4},{E5,2},{C6,8},
                              {C6,2},{D6,2},{DS6,2},{E6,2},{C6,2},{D6,2},{E6,4},{B5,2},{D6,4},{C6,8}};    // Joplin 1902
const Tone K_MARSEILLAISE[] = {{D5,3},{D5,1},{G5,4},{G5,4},{A5,4},{A5,4},{D6,6},{B5,2},
                               {G5,3},{G5,1},{B5,3},{G5,1},{E5,4},{C6,8},{A5,3},{FS5,1},{G5,8}};          // Rouget de Lisle 1792
const Tone K_DOVRE[] = {{B4,2},{CS5,2},{D5,2},{E5,2},{FS5,2},{D5,2},{FS5,4},{F5,2},{CS5,2},{F5,4},{E5,2},{C5,2},{E5,4},
                        {B4,2},{CS5,2},{D5,2},{E5,2},{FS5,2},{D5,2},{FS5,2},{B5,2},{A5,2},{FS5,2},{D5,2},{FS5,2},{A5,8}}; // Grieg 1875
const Tone K_JINGLE[] = {{E5,2},{E5,2},{E5,4},{E5,2},{E5,2},{E5,4},{E5,2},{G5,2},{C5,3},{D5,1},{E5,8},
                         {F5,2},{F5,2},{F5,3},{F5,1},{F5,2},{E5,2},{E5,2},{E5,1},{E5,1},{E5,2},{D5,2},{D5,2},{E5,2},{D5,4},{G5,4}}; // Pierpont 1857
const Tone K_BIRTHDAY[] = {{G5,3},{G5,1},{A5,4},{G5,4},{C6,4},{B5,8},{G5,3},{G5,1},{A5,4},{G5,4},{D6,4},{C6,8}}; // Hill ca. 1893
const Tone K_ELISE[] = {{E6,1},{DS6,1},{E6,1},{DS6,1},{E6,1},{B5,1},{D6,1},{C6,1},{A5,3},
                        {C5,1},{E5,1},{A5,1},{B5,3},{E5,1},{GS5,1},{B5,1},{C6,3}};                        // Beethoven 1810
const Tone K_JAKOB[] = {{C5,4},{D5,4},{E5,4},{C5,4},{C5,4},{D5,4},{E5,4},{C5,4},{E5,4},{F5,4},{G5,8},{E5,4},{F5,4},{G5,8}}; // traditionel
const Tone K_STJERNE[] = {{C5,4},{C5,4},{G5,4},{G5,4},{A5,4},{A5,4},{G5,8},{F5,4},{F5,4},{E5,4},{E5,4},{D5,4},{D5,4},{C5,8}}; // traditionel
const Tone K_BRAHMS[] = {{E5,2},{E5,2},{G5,8},{E5,2},{E5,2},{G5,8},{E5,2},{G5,2},{C6,4},{B5,6},{A5,2},{A5,4},{G5,8}}; // Brahms 1868
const Tone K_AULD[] = {{C5,4},{F5,6},{F5,2},{F5,4},{A5,4},{G5,6},{F5,2},{G5,4},{A5,4},{F5,6},{F5,2},{A5,4},{C6,4},{D6,12}}; // traditionel

const Tone K_SAINTS[] = {{C5,4},{E5,4},{F5,4},{G5,12},{C5,4},{E5,4},{F5,4},{G5,12},
                         {C5,4},{E5,4},{F5,4},{G5,8},{E5,8},{C5,8},{E5,8},{D5,16}};               // traditionel
const Tone K_YANKEE[] = {{C5,2},{C5,2},{D5,2},{E5,2},{C5,2},{E5,2},{D5,2},{G4,2},
                         {C5,2},{C5,2},{D5,2},{E5,2},{C5,4},{B4,4}};                              // traditionel
const Tone K_CUCARACHA[] = {{C5,2},{C5,2},{C5,2},{F5,4},{A5,4},{C5,2},{C5,2},{C5,2},{F5,4},{A5,8},
                            {F5,2},{F5,2},{E5,2},{E5,2},{D5,2},{D5,2},{C5,8}};                   // traditionel
const Tone K_ROW[] = {{C5,3},{C5,3},{C5,2},{D5,1},{E5,3},{E5,2},{D5,1},{E5,2},{F5,1},{G5,6},
                      {C6,1},{C6,1},{C6,1},{G5,1},{G5,1},{G5,1},{E5,1},{E5,1},{E5,1},{C5,1},{C5,1},{C5,1},
                      {G5,2},{F5,1},{E5,2},{D5,1},{C5,6}};                                       // traditionel 1852
const Tone K_FORAAR[] = {{E5,2},{GS5,2},{GS5,2},{GS5,2},{FS5,1},{E5,1},{B5,6},
                         {B5,1},{A5,1},{GS5,2},{GS5,2},{GS5,2},{FS5,1},{E5,1},{B5,6}};           // Vivaldi ca. 1720
const Tone K_GLADEJUL[] = {{G5,3},{A5,1},{G5,2},{E5,6},{G5,3},{A5,1},{G5,2},{E5,6},
                           {D6,4},{D6,2},{B5,6},{C6,4},{C6,2},{G5,6}};                           // Gruber 1818
const Tone K_AMAZING[] = {{G5,2},{C6,4},{E6,1},{C6,1},{E6,4},{D6,2},{C6,4},{A5,2},{G5,4},
                          {G5,2},{C6,4},{E6,1},{C6,1},{E6,4},{D6,2},{G6,10}};                    // traditionel 1835
const Tone K_TAPS[] = {{G5,3},{G5,1},{C6,12},{G5,3},{C6,1},{E6,12},{G5,3},{C6,1},{E6,4},
                       {G5,3},{C6,1},{E6,4},{G5,3},{C6,1},{E6,12}};                              // signal 1862

// Lydpuljer: velkomst ved IND, farvel ved UD. jingle = egen komposition.
const Entry WELCOME[] = {
  {SONG("Vel-kom-men!",      J_VELKOMMEN, 1), true},
  {SONG("Fanfare",           J_FANFARE,   1), true},
  {SONG("Power-up",          J_POWERUP,   1), true},
  {SONG("Ding-dong",         J_DINGDONG,  1), true},
  {SONG("Bane klaret",       J_BANE,      1), true},
  {SONG("Ode til glæden",   K_ODE,        60), false},
  {SONG("Can-can",           K_CANCAN,     55), false},
  {SONG("Wilhelm Tell",      K_TELL,       65), false},
  {SONG("Tyrkisk march",     K_TYRKISK,   110), false},
  {SONG("The Entertainer",   K_ENTERTAINER,75), false},
  {SONG("Marseillaisen",     K_MARSEILLAISE,70), false},
  {SONG("Dovregubbens hall", K_DOVRE,      55), false},
  {SONG("Jingle Bells",      K_JINGLE,     65), false},
  {SONG("Happy Birthday",    K_BIRTHDAY,   70), false},
  {SONG("When the Saints",   K_SAINTS,     40), false},
  {SONG("Yankee Doodle",     K_YANKEE,     60), false},
  {SONG("La Cucaracha",      K_CUCARACHA,  55), false},
  {SONG("Row Your Boat",     K_ROW,        70), false},
  {SONG("Vivaldi: Foråret",  K_FORAAR,     75), false},
};
const Entry BYE[] = {
  {SONG("Bye-bye!",          J_BYEBYE,    1), true},
  {SONG("Far-vel!",          J_FARVEL,    1), true},
  {SONG("Trist trombone",    J_TROMBONE,  1), true},
  {SONG("Für Elise",        K_ELISE,     120), false},
  {SONG("Mester Jakob",      K_JAKOB,      55), false},
  {SONG("Blinke lille stjerne", K_STJERNE, 55), false},
  {SONG("Brahms' vuggevise",  K_BRAHMS,     70), false},
  {SONG("Auld Lang Syne",    K_AULD,       50), false},
  {SONG("Glade jul",         K_GLADEJUL,   80), false},
  {SONG("Amazing Grace",     K_AMAZING,    90), false},
  {SONG("Taps",              K_TAPS,       60), false},
};
const int N_WELCOME = sizeof(WELCOME) / sizeof(Entry);
const int N_BYE = sizeof(BYE) / sizeof(Entry);

// Lydtilstand: 0 = fra, 1 = alt, 2 = kun klassikere, 3 = kun jingler
int soundMode = 1;
int lastWelcome = -1, lastBye = -1;
String lastSong = "";

// Afspiller
const Tone* curT = nullptr;
int curN = 0, curPos = 0;
uint16_t curMs16 = 1;
bool inGap = false;                   // kort pause efter hver tone, så ens toner kan skelnes
uint32_t nextToneAt = 0;

void playSong(const Song& s) {
  curT = s.t;
  curN = s.n;
  curMs16 = s.ms16;
  curPos = 0;
  inGap = false;
  nextToneAt = millis();
  lastSong = s.name;
}

// Vælger en tilfældig sang fra puljen, som passer til lydtilstanden og
// ikke er den samme som sidst.
int pickSong(const Entry* pool, int n, int last) {
  int ok[32], m = 0;
  for (int k = 0; k < n && m < 32; k++) {
    if (soundMode == 2 && pool[k].jingle) continue;
    if (soundMode == 3 && !pool[k].jingle) continue;
    if (k == last && n > 1) continue;
    ok[m++] = k;
  }
  if (m == 0) return last >= 0 ? last : 0;
  return ok[random(m)];
}

// Kort signal ved opstart (ca. 0,2 s). Høres det midt i en måling,
// har ESP'en genstartet.
const Tone T_BOOT[] = {{1568,50},{R,15},{2093,110}};
void soundBoot() {
  if (soundMode == 0) return;
  Song sb = SONG("Opstart", T_BOOT, 1);
  playSong(sb);
}

void soundIn() {
  if (soundMode == 0) return;
  lastWelcome = pickSong(WELCOME, N_WELCOME, lastWelcome);
  playSong(WELCOME[lastWelcome].s);
}

void soundOut() {
  if (soundMode == 0) return;
  lastBye = pickSong(BYE, N_BYE, lastBye);
  playSong(BYE[lastBye].s);
}

const Tone T_BIP[] = {{A5,120}};
void soundUnknown() {                 // ukendt retning: kort bip
  if (soundMode == 0) return;
  Song s = SONG("bip", T_BIP, 1);
  playSong(s);
}

void soundTick() {                    // kaldes fra loop(): næste tone, når tiden er gået
  if (curT == nullptr) return;
  if ((int32_t)(millis() - nextToneAt) < 0) return;
  if (curPos >= curN) {               // færdig: sluk
    noTone(SPEAKER_PIN);
    curT = nullptr;
    return;
  }
  uint32_t dur = (uint32_t)curT[curPos].len * curMs16;
  uint32_t gap = curMs16 > 1 ? dur / 8 : 0;   // klassikere: kort pause mellem tonerne
  if (!inGap) {
    if (curT[curPos].f > 0) tone(SPEAKER_PIN, curT[curPos].f);
    else noTone(SPEAKER_PIN);
    nextToneAt = millis() + dur - gap;
    inGap = gap > 0;
    if (!inGap) curPos++;
  } else {
    noTone(SPEAKER_PIN);
    nextToneAt = millis() + gap;
    inGap = false;
    curPos++;
  }
}

// ------------------------------------------------------------
// Måling og logning
// ------------------------------------------------------------
void appendFile(const char* path, const String& row) {
  File f = LittleFS.open(path, "a");
  if (!f) return;
  if (f.size() + row.length() <= MAX_FILE_BYTES) f.print(row);
  f.close();
}

// ------------------------------------------------------------
// Upload til serveren (plumber-API -> MySQL)
// Målinger og passager lægges i en kø og sendes samlet hvert 10. sekund,
// kun når ingen passage er i gang. Er serveren nede, øges ventetiden
// gradvist op til 2 minutter, og køen beholder de nyeste data.
// CSV-filerne i flash fungerer som backup.
// ------------------------------------------------------------
struct RawUp { uint32_t sec; uint16_t ms; float d; };
struct PasUp { uint32_t sec; uint16_t ms; uint32_t dur, conc; float minCm, slope, stdCm; uint16_t reads; int8_t dir; bool person, forced, grp; };
const int RAW_MAX = 300;
const int PAS_MAX = 40;
RawUp rawQ[RAW_MAX];
PasUp pasQ[PAS_MAX];
int rawHead = 0, rawCount = 0;        // ringbuffer: head = ældste
int pasHead = 0, pasCount = 0;
int rawTick = 0;
uint32_t nextUploadAt = 0;
uint32_t uploadBackoff = 0;
unsigned long sentRows = 0, sentPas = 0;
String upMsg = "Ingen server sat op endnu.";

bool serverSet() {
  return strstr(SERVER_URL, "SERVER_IP") == nullptr;
}

void epochNow(uint32_t agoMs, uint32_t& sec, uint16_t& ms) {
  struct timeval tv;
  gettimeofday(&tv, nullptr);
  int64_t t = (int64_t)tv.tv_sec * 1000 + tv.tv_usec / 1000 - (int64_t)agoMs;
  sec = (uint32_t)(t / 1000);
  ms = (uint16_t)(t % 1000);
}

void queueRaw(float d) {
  if (!clockReady()) return;
  int i;
  if (rawCount < RAW_MAX) {
    i = (rawHead + rawCount) % RAW_MAX;
    rawCount++;
  } else {                                        // fuld: overskriv den ældste
    i = rawHead;
    rawHead = (rawHead + 1) % RAW_MAX;
  }
  epochNow(0, rawQ[i].sec, rawQ[i].ms);
  rawQ[i].d = d;
}

void queuePassage(const Event& ev, uint32_t now, bool isGroup) {
  if (!clockReady()) return;
  int i;
  if (pasCount < PAS_MAX) {
    i = (pasHead + pasCount) % PAS_MAX;
    pasCount++;
  } else {
    i = pasHead;
    pasHead = (pasHead + 1) % PAS_MAX;
  }
  PasUp& p = pasQ[i];
  epochNow(now - ev.startMs, p.sec, p.ms);
  p.dur = ev.durMs;
  p.conc = ev.concMs;
  p.minCm = ev.minCm;
  p.slope = ev.slope;
  p.dir = (int8_t)ev.dir;
  p.person = ev.person;
  p.forced = ev.forced;
  p.stdCm = ev.stdCm;
  p.reads = (uint16_t)ev.reads;
  p.grp = isGroup;
}

// Millisekunder siden 1970 som tekst (for stort til en 32-bit long).
void addEpoch(String& j, uint32_t sec, uint16_t ms) {
  char b[24];
  snprintf(b, sizeof(b), "%lu%03u", (unsigned long)sec, (unsigned)ms);
  j += b;
}

// Sætter uret fra serverens svar {"server_ms": ...}, hvis NTP ikke har gjort det.
void clockFromServer(const String& resp) {
  int k = resp.indexOf("\"server_ms\":");
  if (k < 0 || clockReady()) return;
  double ms = atof(resp.c_str() + k + 12);
  if (ms < 1.7e12) return;
  struct timeval tv;
  tv.tv_sec = (time_t)(ms / 1000.0);
  tv.tv_usec = (long)(fmod(ms, 1000.0) * 1000.0);
  settimeofday(&tv, nullptr);
}

void askServerTime() {
  if (!serverSet() || WiFi.status() != WL_CONNECTED) return;
  WiFiClient client;
  HTTPClient http;
  http.setTimeout(2000);
  if (!http.begin(client, String(SERVER_URL) + "/status")) return;
  int code = http.GET();
  if (code == 200) clockFromServer(http.getString());
  http.end();
}

void uploadNow() {
  if (!serverSet()) {
    upMsg = "Ingen server: skriv IP i SERVER_URL.";
    return;
  }
  if (WiFi.status() != WL_CONNECTED) {
    upMsg = "Ingen WiFi.";
    return;
  }
  if (rawCount == 0 && pasCount == 0) return;

  int nRaw = rawCount < 120 ? rawCount : 120;     // højst 120 målinger pr. upload
  int nPas = pasCount;

  // JSON: {"location":"...","rows":[[ms,cm],...],"passages":[[ms,dur,min,slope,dir,person,forced,conc,std,reads,grp],...]}
  String j;
  j.reserve(160 + nRaw * 24 + nPas * 60);
  // starten af beskeden: {"location":"EK Lyngby","ekstra":"kurtverner","rows":[...
  j += F("{\"location\":\"");
  j += LOCATION;
  j += F("\",\"ekstra\":\"");
  j += EKSTRA;
  j += F("\",\"rows\":[");
  for (int k = 0; k < nRaw; k++) {
    const RawUp& r = rawQ[(rawHead + k) % RAW_MAX];
    if (k) j += ',';
    j += '[';
    addEpoch(j, r.sec, r.ms);
    j += ',';
    if (r.d >= 0) j += String(r.d, 1);
    else j += F("null");
    j += ']';
  }
  j += F("],\"passages\":[");
  for (int k = 0; k < nPas; k++) {
    const PasUp& p = pasQ[(pasHead + k) % PAS_MAX];
    if (k) j += ',';
    j += '[';
    addEpoch(j, p.sec, p.ms);
    j += ',';
    j += (unsigned long)p.dur;
    j += ',';
    j += String(p.minCm, 1);
    j += ',';
    j += String(p.slope, 1);
    j += ',';
    j += (int)p.dir;
    j += ',';
    j += (p.person ? 1 : 0);
    j += ',';
    j += (p.forced ? 1 : 0);
    j += ',';
    j += (unsigned long)p.conc;
    j += ',';
    j += String(p.stdCm, 1);
    j += ',';
    j += (unsigned)p.reads;
    j += ',';
    j += (p.grp ? 1 : 0);
    j += ']';
  }
  j += F("]}");

  // viser hele JSON-beskeden i Serial Monitor (115200 baud), så man kan se præcis hvad der sendes
  Serial.println(j);

  WiFiClient client;
  HTTPClient http;
  http.setTimeout(2000);                          // vent højst 2 sekunder på serveren
  int code = -1;
  String resp;
  if (http.begin(client, String(SERVER_URL) + "/upload")) {
    http.addHeader("Content-Type", "application/json");
    http.addHeader("X-API-Key", API_KEY);
    code = http.POST(j);
    if (code > 0) resp = http.getString();
    http.end();
  }

  char tbuf[12];
  time_t nowT = time(nullptr);
  struct tm lt;
  localtime_r(&nowT, &lt);
  strftime(tbuf, sizeof(tbuf), "%H:%M:%S", &lt);

  if (code == 200) {
    rawHead = (rawHead + nRaw) % RAW_MAX;
    rawCount -= nRaw;
    pasHead = (pasHead + nPas) % PAS_MAX;
    pasCount -= nPas;
    sentRows += nRaw;
    sentPas += nPas;
    uploadBackoff = 0;
    clockFromServer(resp);
    upMsg = String("Sendt kl. ") + tbuf + ". I alt " + sentRows + " målinger og " +
            sentPas + " passager i databasen.";
  } else {
    uploadBackoff = uploadBackoff == 0 ? 20000 : (uploadBackoff * 2 > 120000 ? 120000 : uploadBackoff * 2);
    upMsg = String("Fejl kl. ") + tbuf + " (kode " + code + "). " +
            (code == 401 ? "Forkert API_KEY." : (code < 0 ? "Kan ikke nå serveren: IP, port 8000 og inbound rule?" : "Se serverens log.")) +
            " " + (rawCount + pasCount) + " venter.";
  }
}

void maybeUpload(uint32_t now) {
  if (!serverSet()) return;
  if (T.inEvent || T.occ) return;                 // aldrig midt i en passage
  if ((int32_t)(now - nextUploadAt) < 0) return;
  uploadNow();
  nextUploadAt = millis() + UPLOAD_EVERY_MS + uploadBackoff;
}

// Inde nu = ind minus ud siden "Nulstil inde". Kan ikke blive negativ.
int insideNow() {
  int v = cntIn - cntOut - insideOffset;
  return v < 0 ? 0 : v;
}

// Personer uden retning siden "Nulstil inde" = usikkerheden på "inde nu".
int unknownSinceReset() {
  int v = (cntPerson - cntIn - cntOut) - unkOffset;
  return v < 0 ? 0 : v;
}

String clockText() {
  char tbuf[8];
  time_t nowT = time(nullptr);
  struct tm lt;
  localtime_r(&nowT, &lt);
  strftime(tbuf, sizeof(tbuf), "%H:%M", &lt);
  return String(tbuf);
}

String summaryText() {
  float avg = durN ? (durSum / (float)durN) / 1000.0f : 0.0f;
  return String("📊 Persontæller kl. ") + clockText() + ": " + cntPerson + " personer (" +
         cntIn + " ind, " + cntOut + " ud, " + (cntPerson - cntIn - cntOut) + " ukendt). " +
         "Inde nu: " + insideNow() + "/" + capacity + ". Grupper: " + cntGroup +
         ". Stoppede op: " + cntStop + ". Gns. ophold: " + String(avg, 1) + " s.";
}

// ------------------------------------------------------------
// Discord: beskeder lægges i kø og sendes, når strålen er fri, fordi et
// HTTPS-kald tager et par sekunder, hvor der ikke måles.
// ------------------------------------------------------------
String jsonEscape(const String& in) {
  String out;
  out.reserve(in.length() + 8);
  const char* c = in.c_str();
  for (unsigned int k = 0; k < in.length(); k++) {
    char ch = c[k];
    if (ch == '"' || ch == '\\') { out += '\\'; out += ch; }
    else if (ch == '\n') out += "\\n";
    else out += ch;
  }
  return out;
}

void discordQueue(const String& text) {
  if (discordPending.length() > 0) discordPending += "\n";
  discordPending += text;
}

bool discordSend(const String& text) {
  if (strlen(DISCORD_WEBHOOK) < 30) {
    discordMsg = "Ingen webhook: skriv den i DISCORD_WEBHOOK.";
    return true;                      // ingen webhook: kassér beskeden
  }
  if (WiFi.status() != WL_CONNECTED) {
    discordMsg = "Ingen WiFi.";
    return false;
  }
  WiFiClientSecure client;
  client.setInsecure();               // certifikatet valideres ikke
  client.setBufferSizes(16384, 512);  // Discord sender TLS-blokke på op til 16 KB
  HTTPClient http;
  http.setTimeout(8000);
  if (!http.begin(client, DISCORD_WEBHOOK)) {
    discordMsg = "Kunne ikke starte forbindelsen.";
    return false;
  }
  http.addHeader("Content-Type", "application/json");
  int code = http.POST(String("{\"content\":\"") + jsonEscape(text) + "\"}");
  http.end();
  bool ok = (code == 204 || code == 200);
  discordMsg = ok ? String("Sendt kl. ") + clockText() + "."
                  : String("Fejl kl. ") + clockText() + " (kode " + code + ", RAM " + ESP.getFreeHeap() + ").";
  return ok;
}

void discordTick() {
  if (discordEveryMin > 0 && (int32_t)(millis() - nextSummaryAt) >= 0) {
    nextSummaryAt = millis() + (uint32_t)discordEveryMin * 60000UL;
    discordQueue(summaryText());
  }
  if (discordPending.length() == 0) return;
  if (T.inEvent || T.occ) return;     // aldrig midt i en passage
  static uint32_t retryAt = 0;
  if ((int32_t)(millis() - retryAt) < 0) return;
  if (discordSend(discordPending)) discordPending = "";
  else retryAt = millis() + 30000;    // nyt forsøg om 30 sekunder
}

const Tone T_FULD[] = {{1760,120},{R,40},{1319,120},{R,40},{1760,120},{R,40},{1319,120},{R,40},{1760,250}};
void soundFull() {                    // kapacitetsalarm (spiller også, når lyden er slået fra)
  Song sf = SONG("Fuldt!", T_FULD, 1);
  playSong(sf);
}

void checkFull() {
  int inside = insideNow();
  if (inside >= capacity && !fullFlag) {
    fullFlag = true;
    soundFull();
    discordQueue(String("🚨 Fuldt! ") + inside + "/" + capacity + " inde kl. " + clockText() + ".");
  } else if (inside < capacity && fullFlag) {
    fullFlag = false;
    discordQueue(String("✅ Der er plads igen: ") + inside + "/" + capacity + " inde.");
  }
}

void onEvent(const Event& ev, uint32_t now) {
  // Gruppe: lang passage i bevægelse (ikke afbrudt af tidsgrænsen), hvor
  // afstanden afviger meget fra regressionslinjen = to personer i forskellig
  // afstand. Tælles som 2. Tærsklerne er empiriske og bør valideres.
  bool isGroup = ev.person && !ev.forced && ev.durMs >= GROUP_MS && ev.residCm >= GROUP_STD;
  char ts[40];
  makeStamp(ts, sizeof(ts), now - ev.startMs);
  String row = String(ts) + "," + String((unsigned long)ev.durMs) + "," +
               String(ev.minCm, 1) + "," + String(ev.stdCm, 1) + "," +
               String(ev.reads) + "," + (ev.person ? "1" : "0") + "," +
               (ev.forced ? "1" : "0") + "," + String((unsigned long)ev.concMs) + "," +
               String(ev.slope, 1) + "," + String(ev.dir) + "," + (isGroup ? "1" : "0") + "\n";
  appendFile(EVENTS_PATH, row);
  queuePassage(ev, now, isGroup);              // passagen i køen til databasen

  if (ev.person) {
    int n = isGroup ? 2 : 1;
    if (isGroup) cntGroup++;
    cntPerson += n;
    if (ev.dir > 0) cntIn += n;
    else if (ev.dir < 0) cntOut += n;
    durSum += ev.durMs;
    durN++;
    if (ev.durMs > durMax) durMax = ev.durMs;
    if (ev.durMs >= STOP_MS || ev.forced) cntStop++;
  } else {
    cntOther++;
  }

  // Seneste 10 passager til dashboardet
  if (rowN < NROWS) rowN++;
  for (int i = rowN - 1; i > 0; i--) rows[i] = rows[i - 1];
  shortTime(rows[0].t, sizeof(rows[0].t), now - ev.startMs);
  rows[0].dur = ev.durMs;
  rows[0].conc = ev.concMs;
  rows[0].minCm = ev.minCm;
  rows[0].person = ev.person;
  rows[0].forced = ev.forced;
  rows[0].dir = ev.dir;
  rows[0].slope = ev.slope;

  statusMessage = String(ev.person ? (isGroup ? "Gruppe (2)" : "Person") : "Ikke en person") +
                  (ev.person ? (ev.dir > 0 ? ", IND" : (ev.dir < 0 ? ", UD" : ", retning ukendt")) : "") +
                  ". Dom efter " +
                  String(ev.concMs / 1000.0f, 1) + " sek.";
  Serial.println(row);
}

void recStop(const String& why) {
  if (!recOn) return;
  recOn = false;
  detReset(T);                        // kassér en halvfærdig passage
  statusMessage = why + " " + cntPerson + " personer (" + cntIn + " ind, " + cntOut + " ud).";
}

void recTick() {                      // kaldes fra loop(): er tiden gået?
  if (!recOn || recMin == 0) return;
  if ((int32_t)(millis() - recEndAt) < 0) return;
  recStop(String("Optagelse slut efter ") + recMin + " min.");
  soundOut();
  discordQueue(String("⏱️ Test slut efter ") + recMin + " min. " + summaryText());
}

void sample() {
  uint32_t now = millis();
  float d = readDistance();
  lastD = d;

  detLearn(T, d, now);
  Event ev;
  bool closed = detFeed(T, d, now, ev);

  if (now - lastHist >= 500) {
    lastHist = now;
    hist[histPos] = d;
    histPos = (histPos + 1) % NHIST;
  }

  // Hver RAW_UPLOAD_EVERY. måling lægges i køen til databasen
  if (++rawTick >= RAW_UPLOAD_EVERY) {
    rawTick = 0;
    queueRaw(d);
  }

  // Rå målinger til raw.csv: alle under en passage, ellers hvert 2. sekund
  if (T.occ || T.inEvent || now - lastRaw >= 2000) {
    lastRaw = now;
    char ts[40];
    makeStamp(ts, sizeof(ts), 0);
    String row = String(ts) + "," + (d >= 0 ? String(d, 1) : String("")) + "," +
                 String(T.base, 1) + "," + (T.occ ? "1" : "0") + "\n";
    appendFile(RAW_PATH, row);
  }

  if (closed) {
    onEvent(ev, now);
    if (ev.person) {
      if (ev.dir > 0) soundIn();
      else if (ev.dir < 0) soundOut();
      else soundUnknown();
      if (soundMode != 0 && ev.dir != 0) statusMessage += " Spiller: " + lastSong + ".";
      checkFull();                    // alarm og Discord, hvis kapaciteten netop er nået
    }
  }
}

// ------------------------------------------------------------
// Webserver og endpoints
// ------------------------------------------------------------
const char* stateName() {
  if (!recOn) return "stoppet";
  if (!T.ready) return "lærer";
  if (T.inEvent) return "registrerer";
  return "scanner";
}

void sendLatest() {
  char tbuf[16];
  time_t nowT = time(nullptr);
  struct tm lt;
  localtime_r(&nowT, &lt);
  strftime(tbuf, sizeof(tbuf), "%H:%M:%S", &lt);

  size_t evb = 0;
  File f = LittleFS.open(EVENTS_PATH, "r");
  if (f) {
    evb = f.size();
    f.close();
  }

  String j;
  j.reserve(1800);
  j += F("{\"s\":\"");
  j += stateName();
  j += F("\",\"p\":");
  j += cntPerson;
  j += F(",\"o\":");
  j += cntOther;
  j += F(",\"b\":");
  j += String(T.ready ? T.base : -1.0f, 1);
  j += F(",\"m\":");
  j += String(T.c.marginCm, 0);
  j += F(",\"mx\":");
  j += String(MAX_CM, 0);
  j += F(",\"mev\":");
  j += (unsigned long)(T.c.maxMs / 1000UL);
  j += F(",\"in\":");
  j += cntIn;
  j += F(",\"out\":");
  j += cntOut;
  j += F(",\"ceil\":");
  j += (placeCeiling ? 1 : 0);
  j += F(",\"flip\":");
  j += (T.c.flip ? 1 : 0);
  j += F(",\"up\":\"");
  j += upMsg;
  j += F("\",\"rec\":");
  j += (recOn ? 1 : 0);
  j += F(",\"recl\":");
  if (recOn && recMin > 0) j += (long)((int32_t)(recEndAt - millis()) / 1000);
  else j += -1;
  j += F(",\"inside\":");
  j += insideNow();
  j += F(",\"unkh\":");
  j += unknownSinceReset();
  j += F(",\"cap\":");
  j += capacity;
  j += F(",\"grp\":");
  j += cntGroup;
  j += F(",\"stops\":");
  j += cntStop;
  j += F(",\"avgd\":");
  j += String(durN ? (durSum / (float)durN) / 1000.0f : 0.0f, 1);
  j += F(",\"maxd\":");
  j += String(durMax / 1000.0f, 1);
  j += F(",\"dmin\":");
  j += discordEveryMin;
  j += F(",\"dmsg\":\"");
  j += discordMsg;
  j += F("\",\"srv\":");
  j += soundMode;
  j += F(",\"ok\":");
  j += (clockReady() ? 1 : 0);
  j += F(",\"t\":\"");
  j += tbuf;
  j += F("\",\"evb\":");
  j += (unsigned long)evb;
  j += F(",\"msg\":\"");
  j += statusMessage;
  j += F("\",\"h\":[");
  for (int i = 0; i < NHIST; i++) {
    float v = hist[(histPos + i) % NHIST];
    if (i) j += ',';
    j += String(v, 0);
  }
  j += F("],\"ev\":[");
  for (int i = 0; i < rowN; i++) {
    if (i) j += ',';
    j += F("[\"");
    j += rows[i].t;
    j += F("\",");
    j += (unsigned long)rows[i].dur;
    j += ',';
    j += String(rows[i].minCm, 0);
    j += ',';
    j += (unsigned long)rows[i].conc;
    j += ',';
    j += (rows[i].person ? 1 : 0);
    j += ',';
    j += (rows[i].forced ? 1 : 0);
    j += ',';
    j += rows[i].dir;
    j += ',';
    j += String(rows[i].slope, 0);
    j += ']';
  }
  j += F("]}");
  server.sendHeader("Cache-Control", "no-store");
  server.send(200, "application/json", j);
}

void handleConfig() {
  if (server.hasArg("place")) {
    placeCeiling = (server.arg("place") == "ceiling");
    T.c.marginCm = placeCeiling ? 30.0f : 15.0f;   // loft: kroppen fylder mere af afstanden
    T.c.minSlope = placeCeiling ? 8.0f : 5.0f;    // mere tolerant: retningen er sværere at bestemme
    T.c.minChange = placeCeiling ? 5.0f : 3.0f;
  }
  if (server.hasArg("margin")) {
    int v = server.arg("margin").toInt();
    if (v < 3) v = 3;
    if (v > 100) v = 100;
    T.c.marginCm = (float)v;
  }
  if (server.hasArg("maxev")) {
    int v = server.arg("maxev").toInt();
    if (v < 2) v = 2;
    if (v > 5) v = 5;
    T.c.maxMs = (uint32_t)v * 1000UL;
  }
  if (server.hasArg("flip")) {
    T.c.flip = (server.arg("flip") == "1");
  }
  if (server.hasArg("cap")) {
    int v = server.arg("cap").toInt();
    if (v < 1) v = 1;
    if (v > 999) v = 999;
    capacity = v;
    checkFull();
  }
  if (server.hasArg("dmin")) {
    int v = server.arg("dmin").toInt();
    if (v < 0) v = 0;
    if (v > 1440) v = 1440;
    discordEveryMin = v;
    nextSummaryAt = millis() + (uint32_t)v * 60000UL;
  }
  if (server.hasArg("lyd")) {
    soundMode = server.arg("lyd").toInt();
    if (soundMode < 0 || soundMode > 3) soundMode = 1;
  }
  server.send(200, "text/plain", "ok");
}

void streamCsv(const char* path, const char* name) {
  File f = LittleFS.open(path, "r");
  if (!f) {
    server.send(404, "text/plain", "ingen fil");
    return;
  }
  server.sendHeader("Content-Disposition", String("attachment; filename=\"") + name + "\"");
  server.streamFile(f, "text/csv");
  f.close();
}

void setup() {
  Serial.begin(115200);
  Serial.println();

  pinMode(TRIG_PIN, OUTPUT);
  pinMode(ECHO_PIN, INPUT);
  digitalWrite(TRIG_PIN, LOW);
  pinMode(SPEAKER_PIN, OUTPUT);
  digitalWrite(SPEAKER_PIN, LOW);

  LittleFSConfig fsConfig;
  fsConfig.setAutoFormat(false);
  LittleFS.setConfig(fsConfig);
  if (!LittleFS.begin()) {
    Serial.println("Filsystem mangler. Formaterer...");
    if (!LittleFS.format() || !LittleFS.begin()) {
      Serial.println("Filsystem kunne ikke startes.");
      while (true) delay(1000);
    }
  }
  ensureFiles();
  recountEvents();
  insideOffset = cntIn - cntOut;      // efter genstart starter "inde nu" på 0
  unkOffset = cntPerson - cntIn - cntOut;

  detReset(T);
  for (int i = 0; i < NHIST; i++) hist[i] = -1.0f;

  WiFi.mode(WIFI_STA);
  WiFi.begin(WIFI_NAME, WIFI_PASSWORD);
  WiFi.setAutoReconnect(true);
  Serial.print("Forbinder til WiFi");
  while (WiFi.status() != WL_CONNECTED) {
    delay(500);
    Serial.print(".");
  }
  Serial.println();
  Serial.print("Aabn i browseren: http://");
  Serial.println(WiFi.localIP());

  configTime(TIME_ZONE, "pool.ntp.org", "time.nist.gov");

  server.on("/", HTTP_GET, []() {
    server.sendHeader("Cache-Control", "no-store");
    server.send_P(200, "text/html; charset=utf-8", PAGE);
  });
  server.on("/latest", HTTP_GET, sendLatest);
  // Lydboks: liste over sange og afspilning af en bestemt (også når lyden er slået fra)
  server.on("/songs", HTTP_GET, []() {
    String j = "{\"w\":[";
    for (int k = 0; k < N_WELCOME; k++) {
      if (k) j += ',';
      j += '"';
      j += WELCOME[k].s.name;
      j += '"';
    }
    j += "],\"b\":[";
    for (int k = 0; k < N_BYE; k++) {
      if (k) j += ',';
      j += '"';
      j += BYE[k].s.name;
      j += '"';
    }
    j += "]}";
    server.send(200, "application/json", j);
  });
  server.on("/play", HTTP_GET, []() {
    int i = server.arg("i").toInt();
    if (server.arg("p") == "w" && i >= 0 && i < N_WELCOME) playSong(WELCOME[i].s);
    if (server.arg("p") == "b" && i >= 0 && i < N_BYE) playSong(BYE[i].s);
    server.send(200, "text/plain", "ok");
  });
  server.on("/config", HTTP_GET, handleConfig);
  // Ur fra browseren, hvis netværket ikke giver NTP-tid
  server.on("/settime", HTTP_GET, []() {
    if (server.hasArg("ms") && !clockReady()) {
      double ms = server.arg("ms").toDouble();
      struct timeval tv;
      tv.tv_sec = (time_t)(ms / 1000.0);
      tv.tv_usec = (long)(fmod(ms, 1000.0) * 1000.0);
      settimeofday(&tv, nullptr);
    }
    server.send(200, "text/plain", "ok");
  });
  server.on("/events.csv", HTTP_GET, []() { streamCsv(EVENTS_PATH, "events.csv"); });
  server.on("/raw.csv", HTTP_GET, []() { streamCsv(RAW_PATH, "raw.csv"); });
  server.on("/resetinside", HTTP_POST, []() {
    insideOffset = cntIn - cntOut;    // inde nu = 0 herfra
    unkOffset = cntPerson - cntIn - cntOut;
    fullFlag = false;
    server.send(200, "text/plain", "ok");
  });
  server.on("/discordtest", HTTP_POST, []() {
    discordQueue(String("👋 Hej Provst! Persontælleren er online. ") + summaryText());
    server.send(200, "text/plain", "ok");
  });
  // /rec?min=5 starter en optagelse på 5 min (0 = uden slut). /recstop stopper.
  server.on("/rec", HTTP_POST, []() {
    long m = server.hasArg("min") ? server.arg("min").toInt() : 0;
    if (m < 0) m = 0;
    if (m > 1440) m = 1440;
    recMin = (uint16_t)m;
    recEndAt = millis() + (uint32_t)m * 60000UL;
    recOn = true;
    detReset(T);                      // lær baggrunden igen, rummet kan have ændret sig
    statusMessage = m > 0 ? String("Optager i ") + m + " min." : String("Optager uden slut.");
    server.send(200, "text/plain", "ok");
  });
  server.on("/recstop", HTTP_POST, []() {
    recStop("Stoppet manuelt.");
    server.send(200, "text/plain", "ok");
  });
  server.on("/nulstil", HTTP_POST, []() {
    createFile(EVENTS_PATH, "date,time,duration_ms,min_cm,std_cm,reads,person,forced,concl_ms,slope_cm_s,dir,group\n");
    createFile(RAW_PATH, "date,time,distance_cm,baseline_cm,occupied\n");
    cntPerson = 0;
    cntOther = 0;
    cntIn = 0;
    cntOut = 0;
    cntGroup = 0;
    cntStop = 0;
    durSum = 0;
    durN = 0;
    durMax = 0;
    insideOffset = 0;
    unkOffset = 0;
    fullFlag = false;
    rowN = 0;
    statusMessage = "Nulstillet.";
    server.send(200, "text/plain", "ok");
  });
  server.begin();
  randomSeed(micros() ^ ESP.getChipId());   // nyt tilfældigt sangvalg ved hver opstart
  soundBoot();                        // kort signal ved opstart: bekræfter at buzzeren virker
  statusMessage = "Lærer rummet (ca. 1 sekund). Gå så forbi sensoren.";
}

uint32_t nextSampleAt = 0;

void loop() {
  server.handleClient();
  soundTick();                        // næste tone, hvis en sang spiller
  discordTick();                      // send til Discord, når strålen er fri
  // Intet ur endnu (hverken NTP eller browser): spørg serveren hvert 15. sekund
  static uint32_t nextClockTry = 0;
  if (!clockReady() && (int32_t)(millis() - nextClockTry) >= 0) {
    nextClockTry = millis() + 15000;
    askServerTime();
  }
  maybeUpload(millis());              // send køen til databasen, når det er tid
  recTick();                          // stop, når optagetimeren udløber
  uint32_t now = millis();
  if (recOn && now >= nextSampleAt) {
    nextSampleAt = now + SAMPLE_MS;
    bool wasReady = T.ready;
    sample();
    if (!wasReady && T.ready) statusMessage = "Scanner. Gå forbi sensoren.";
  }
}