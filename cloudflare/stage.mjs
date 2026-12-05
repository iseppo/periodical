#!/usr/bin/env node
// Stages the published reports into cloudflare/public/{kihlveod,tuleva}/ for `wrangler deploy`.
// Video goes to cloudflare/media/ instead (uploaded to R2: static assets can't serve byte ranges).
// Run from the repo root after run_turuylevaade.R.
//
// Aruanded on rühmad: kui rühmast puudub mõni fail (nt render nurjus), võtame
// KOGU rühma eelmisest edukast avaldusest (cloudflare/last-good/, CI cache),
// et töötav aruanne ei kaoks saidilt ega jääks poolikuks.
import "./ci-only.mjs"; // ainult GitHub Actions; kohalikud aruanded on vanad
import fs from "node:fs";
import path from "node:path";

const OUT = "cloudflare/public";
const MEDIA_OUT = "cloudflare/media";
const LAST_GOOD = "cloudflare/last-good";
const MEDIA = /\.(mp4|webm|mov)$/i;

// dir: avalik kaust; files: rühma failid (kaustad lõpevad "/").
const GROUPS = [
  { name: "kihlvedu", dir: "kihlveod", files: ["tuleva.html", "tuleva_files/", "tuleva-style.css"] },
  { name: "kihlveo pildid", dir: "kihlveod", files: ["aastane_tulu_tuleva_lhv.png", "kihlvedu.png"] },
  { name: "kihlveo video", dir: "kihlveod", files: ["aastane_tulu_animeeritud.mp4"] },
  // optional: kui puudub ja varukoopiat pole, jätame vahele (ei katkesta kogu avaldust).
  { name: "kihlveo eelvaade", dir: "kihlveod", files: ["kihlvedu_og.png"], optional: true },
  // PNG-d jäävad seniks, kuni varukoopias võib olla vana tuleva.html, mis neile viitab.
  { name: "kihlveo staatilised", dir: "kihlveod",
    files: ["ekspress_screenshot.webp", "fb_screenshot.webp", "ekspress_screenshot.png", "fb_screenshot.png"] },
  // Ise majutatud fondid (tuleva-style.css viitab fonts/). Eraldi rühmad, sest
  // fonts/ on repos alati olemas: aruanderühma varukoopia ei sõltu sellest.
  { name: "fondid kihlveod", dir: "kihlveod", files: ["fonts/"] },
  { name: "fondid tuleva", dir: "tuleva", files: ["fonts/"] },
  {
    name: "turuülevaade", dir: "tuleva",
    files: ["turuylevaade.html", "turuylevaade_files/", "ojs-lib/", "tuleva-style.css", "turuylevaade-style.css",
      "koguturg_indeksfondid_osakaal.csv", "koguturg_koguinfo.csv"],
  },
  {
    name: "III sammas", dir: "tuleva",
    // Ühised CSS ja OJS teegid ka siin, et rühm oleks eelmisest versioonist
    // taastatav ka siis, kui turuülevaade puudub.
    files: ["III_sammas.html", "III_sammas_files/", "ojs-lib/", "tuleva-style.css", "turuylevaade-style.css",
      "iii_sammas_koguturg.csv", "iii_sammas_ajalugu.csv",
      "iii_sammas_investorid_ajalugu.csv", "iii_sammas_top_fondid.csv"],
    // Enne 2026-11 oli III_sammas.html iseseisev (self-contained): vana varukoopia
    // sobib varuks ka siis, kui uusi faile seal veel pole.
    legacy: ["III_sammas.html", "iii_sammas_koguturg.csv", "iii_sammas_ajalugu.csv",
      "iii_sammas_investorid_ajalugu.csv", "iii_sammas_top_fondid.csv"],
  },
];

const src = (f) => f.replace(/\/$/, "");
const destOf = (dir, f) => path.join(MEDIA.test(f) ? MEDIA_OUT : OUT, dir, src(f));
const copy = (from, to) => {
  fs.mkdirSync(path.dirname(to), { recursive: true });
  fs.cpSync(from, to, { recursive: true, filter: (p) => !path.basename(p).startsWith(".") });
};

fs.rmSync(OUT, { recursive: true, force: true });
fs.rmSync(MEDIA_OUT, { recursive: true, force: true });

// Vana (legacy) faililoend sobib ainult iseseisvale HTML-ile: kui HTML viitab
// kaustale <nimi>_files/, mida loendis pole, on see uus formaat ilma ressurssideta.
const iseseisev = (dir, fl) => fl.filter((f) => f.endsWith(".html")).every((f) => {
  const html = fs.readFileSync(path.join(LAST_GOOD, dir, f), "utf8");
  const kaust = f.replace(/\.html$/, "_files/");
  return fl.includes(kaust) || !html.includes(kaust);
});

// 1) Otsus iga rühma kohta: värske, eelmine versioon või katkestus
const plaan = [];
let fallbacks = 0;
for (const g of GROUPS) {
  const missing = g.files.filter((f) => !fs.existsSync(src(f)));
  if (missing.length === 0) { plaan.push({ g, from: null, files: g.files }); continue; }
  // Video on R2-s: kui seda pole, jääb sinna eelmine objekt alles.
  if (g.files.every((f) => MEDIA.test(f))) {
    console.log(`::warning::${g.name}: ${missing.join(", ")} puudub — R2-s jääb eelmine versioon`);
    continue;
  }
  const olemas = (fl) => fl.every((f) => fs.existsSync(path.join(LAST_GOOD, g.dir, src(f))));
  const varu = [g.files, g.legacy && olemas(g.legacy) && iseseisev(g.dir, g.legacy) ? g.legacy : null]
    .filter(Boolean).find(olemas);
  if (!varu && g.optional) {
    console.log(`::warning::${g.name}: ${missing.join(", ")} puudub ja varukoopiat pole — jätan vahele`);
    continue;
  }
  if (!varu) {
    // Varukoopiat pole: `wrangler deploy` asendab kogu saidi, seega pooliku
    // komplekti avaldamine kustutaks töötava aruande. Katkestame — sait jääb
    // eelmisesse seisu ja jooks läheb punaseks.
    console.log(`::error::${g.name}: puudub ${missing.join(", ")} ja varukoopiat pole — ei avalda midagi`);
    process.exit(1);
  }
  console.log(`::warning::${g.name}: puudub ${missing.join(", ")} — avaldan eelmise eduka versiooni`);
  plaan.push({ g, from: LAST_GOOD, files: varu });
  fallbacks++;
}

// 2) Kopeerimine: värsked rühmad enne. Ühised failid (CSS, ojs-lib) võtab
// eelmisest versioonist ainult siis, kui ükski värske rühm neid ei andnud —
// muidu kirjutaks vana koopia üle brauseris kontrollitud värske aruande ressursid.
for (const { g, from, files } of [...plaan.filter((x) => !x.from), ...plaan.filter((x) => x.from)]) {
  for (const f of files) {
    const dest = destOf(g.dir, f);
    if (from && fs.existsSync(dest)) continue;
    copy(from ? path.join(from, g.dir, src(f)) : src(f), dest);
  }
}

// seppo.ai/tuleva/ avaleht on turuülevaade (kausta sisu enam ei kuvata).
// Ressursid on suhtelised ja samas kaustas, seega koopia töötab otse.
const tuleva = path.join(OUT, "tuleva");
if (fs.existsSync(path.join(tuleva, "turuylevaade.html"))) {
  fs.copyFileSync(path.join(tuleva, "turuylevaade.html"), path.join(tuleva, "index.html"));
} else {
  console.log("::warning::turuylevaade.html puudub — seppo.ai/tuleva/ avaleht puudub");
}

// Külastusstatistika: sama beacon nagu seppoai repo cloudflare/build.mjs-is (hoia need ühesugused).
// POST /_s läheb seppo.ai põhi-Workerile (repo seppoai, src/stats.js), mis salvestab D1-sse.
// Ei saadeta, kui brauser annab Global Privacy Control või Do Not Track signaali.
const BEACON = `<script>(function(){if(navigator.globalPrivacyControl||navigator.doNotTrack==="1"||window.doNotTrack==="1")return;function s(){try{var d=JSON.stringify({p:location.pathname,r:document.referrer,q:location.search});if(!navigator.sendBeacon||!navigator.sendBeacon("/_s",d))fetch("/_s",{method:"POST",body:d,keepalive:true})}catch(e){}}if(document.prerendering)document.addEventListener("prerenderingchange",s,{once:true});else s()})();</script>`;
let beaconed = 0;
for (const f of fs.readdirSync(OUT, { recursive: true })) {
  const file = path.join(OUT, f);
  if (!/\.html?$/i.test(f) || !fs.statSync(file).isFile()) continue;
  const html = fs.readFileSync(file, "utf8");
  if (html.includes('sendBeacon("/_s"')) continue;
  const i = html.lastIndexOf("</body>");
  if (i < 0) continue;
  fs.writeFileSync(file, html.slice(0, i) + BEACON + html.slice(i));
  beaconed++;
}
console.log(`statistika-beacon: ${beaconed} lehte`);

// tuleva/ is working data, not meant for search results (kihlveod/tuleva.html stays indexable).
fs.writeFileSync(path.join(OUT, "_headers"), "/tuleva/*\n  X-Robots-Tag: noindex, nofollow\n");

for (const d of [OUT, MEDIA_OUT]) {
  if (!fs.existsSync(d)) continue;
  for (const f of fs.readdirSync(d, { recursive: true })) {
    if (fs.statSync(path.join(d, f)).isFile()) console.log(`${d}/${f}`);
  }
}
if (fallbacks > 0) console.log(`::warning::${fallbacks} aruanderühma tuli eelmisest avaldusest`);
