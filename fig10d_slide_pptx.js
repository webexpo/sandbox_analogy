// One-slide PowerPoint version of Figure 10 (uniform 20% category prior: IHDA, EDD, WEBEXPO, Expostats/IHSTAT_Bayes)
// Run after fig10c_slide.R (reuses tmp/p10_*.png): node fig10d_slide_pptx.js
// Coordinates follow fig10c_slide.R (7680 x 4320 units) and are converted to inches on a 13.333" x 7.5" slide.
const pptxgen = require("pptxgenjs");
const { applyTheme } = require("./js/apply_theme.js");   // theme colours for pptxgenjs decks

const THEME = { name: "Sandbox priors", headFontFace: "Arial", bodyFontFace: "Arial",
  colors: { dk1: "222222", lt1: "FFFFFF", dk2: "444444", lt2: "F2F2F2", accent1: "2E6DB4", accent2: "008B8B",
            accent3: "458B00", accent4: "FFA500", accent5: "FF0000", accent6: "B4EEB4", hlink: "2E6DB4", folHlink: "6D2E46" } };
const EC = ["008B8B", "458B00", "B4EEB4", "FFA500", "FF0000"];   // Tool1 colours: <1%, 1-10%, 10-50%, 50-100%, >OEL
const BLUE = "2E6DB4", GREY = "555555";

const U = 13.333 / 7680;                       // inches per drawing unit
const u = (v) => v * U;
const xLeft = 60, wLeft = 1250, nCol = 4, wCol = (7680 - xLeft - wLeft - 60) / nCol;
const xc = [0, 1, 2, 3].map((k) => xLeft + wLeft + k * wCol);
const yHead = 330, yR1 = 640, yR2 = 1420, yR3 = 2950, yEnd = 4060;

const pres = new pptxgen();
pres.layout = "LAYOUT_WIDE";
pres.theme = { headFontFace: THEME.headFontFace, bodyFontFace: THEME.bodyFontFace };
pres.title = "Interpretation of a uniform category prior";
const C = pres.SchemeColor;
pres.defineSlideMaster({ title: "TITLE_ONLY", background: { color: "FFFFFF" },
  objects: [{ placeholder: { options: { name: "title", type: "title", x: u(xLeft), y: 0.08, w: 13.0, h: 0.55,
    fontSize: 24, color: C.text1, align: "left", valign: "middle", margin: 0 }, text: "" } }] });

const s = pres.addSlide({ masterName: "TITLE_ONLY" });
s.addText("Interpretation of a “uniform” category prior (20% to each of the 5 categories)", { placeholder: "title" });

const box = (text, x, y, w, h, o = {}) => s.addText(text, Object.assign({ x: u(x), y: u(y), w: u(w), h: u(h), isTextBox: true,
  fontSize: 12, color: C.text1, valign: "top", margin: 0, paraSpaceAfter: 0 }, o));
const line = (x1, y1, x2, y2) => s.addShape(pres.shapes.LINE, { x: u(x1), y: u(y1), w: u(x2 - x1), h: u(y2 - y1),
  line: { color: BLUE, width: 1 } });

// grid
line(xLeft, yR2 - 60, 7620, yR2 - 60); line(xLeft, yR3 - 40, 7620, yR3 - 40);
xc.forEach((x) => line(x, yHead, x, yEnd));

// row labels
box("What the user’s 20% values do", xLeft, yR1 - 20, wLeft - 80, 400, { fontSize: 13 });
box([{ text: "Resulting prior, drawn as a sandbox (n = 0)", options: { fontSize: 13, breakLine: true } },
     { text: " ", options: { fontSize: 8, breakLine: true } },
     { text: "Height: probability density", options: { fontSize: 10, color: GREY, breakLine: true } },
     { text: " ", options: { fontSize: 8, breakLine: true } },
     { text: "IHDA, EDD, WEBEXPO: same rectangle, GM from OEL/2000 to 5×OEL, GSD from 1.05 to 4", options: { fontSize: 10, color: GREY } }],
    xLeft, yR2 + 120, wLeft - 80, 1300);
box("Resulting share of each P95 category (n = 0)", xLeft, yR3 + 120, wLeft - 80, 500, { fontSize: 13 });

// column content
const heads = ["IHDA", "EDD", "WEBEXPO", "Expostats & IHSTAT_Bayes\ndefault analysis"];
const row1 = [
  "The 20% values set the HEIGHT. Same height in every zone of the rectangle, so each category gets a share equal to its area.",
  "The 20% values set the AMOUNT, one GSD row at a time. Edge categories (<1%, >OEL) become ramps.",
  "The 20% values set the AMOUNT, spread evenly over each zone: one flat level per category.",
  "No category input: a fixed prior, flat in ln GM, with a GSD prior based on observed GSDs.*"];
const pics = ["tmp/p10_ihda.png", "tmp/p10_edd.png", "tmp/p10_webexpo.png", "tmp/p10_expostats.png"];
const picAspect = [3256 / 4473, 3256 / 4473, 3256 / 4473, 2394 / 4473];
const shares = [[19.7, 25.0, 17.5, 7.5, 30.4], [20, 20, 20, 20, 20], [20, 20, 20, 20, 20], [34.3, 5.8, 4.0, 1.7, 54.2]];
const cats = ["<1%", "1\u201310", "10\u201350", "50\u2013100", ">OEL"];   // % of OEL

for (let k = 0; k < nCol; k++) {
  const x = xc[k];
  box(heads[k], x + 15, yHead + 20, wCol - 30, 280, { fontSize: k === 3 ? 14 : 22, color: BLUE, align: "center", valign: "middle" });
  box(row1[k], x + 60, yR1, wCol - 120, 680, { fontSize: 12 });
  const iw = wCol - 200, ih = iw * picAspect[k], ix = x + 100, iy = yR2 + (yR3 - yR2 - 80 - ih) / 2;
  s.addImage({ path: pics[k], x: u(ix), y: u(iy), w: u(iw), h: u(ih),
    altText: `Sandbox picture of the ${heads[k].replace("\n", " ")} prior`, objectName: `sandbox_${k + 1}` });
  if (k === 0) {                                     // axis labels on the IHDA sandbox only (anchors from p10_pics.rds)
    const sc = iw / 4473, off = 110;
    const lab = (ax, ay, angle, text) => {
      let a = -angle; if (a > 90) a -= 180; if (a <= -90) a += 180;
      const r = a * Math.PI / 180, cx = ix + sc * ax - off * Math.sin(r), cy = iy + sc * ay + off * Math.cos(r);
      const w = 700, h = 140;
      box(text, cx - w / 2, cy - h / 2, w, h, { fontSize: 10, align: "center", valign: "middle", rotate: a });
    };
    lab(2956.7, 2802.8, 15.96, "ln(GM / OEL)");
    lab(688.3, 2485.4, 131.66, "ln(GSD)");
  }
  s.addChart(pres.charts.BAR, [{ name: "Share", labels: cats, values: shares[k] }], {
    x: u(x + 80), y: u(yR3 + 40), w: u(wCol - 160), h: u(yEnd - yR3 - 80), barDir: "col",
    chartColors: EC, barGapWidthPct: 45,
    valAxisMinVal: 0, valAxisMaxVal: 60, valAxisMajorUnit: 20, valAxisLabelFormatCode: '0"%"',
    valAxisLabelFontSize: 8, valAxisLabelColor: "888888", valAxisLabelFontFace: "+mn-lt", valAxisLineShow: false,
    catAxisLabelFontSize: 8, catAxisLabelColor: "444444", catAxisLabelFontFace: "+mn-lt",
    valGridLine: { color: "CCCCCC", size: 0.5, style: "dash" }, catGridLine: { style: "none" },
    showValue: true, dataLabelPosition: "outEnd", dataLabelFormatCode: '0"%"', dataLabelFontSize: 9,
    dataLabelFontBold: true, dataLabelColor: "222222", dataLabelFontFace: "+mn-lt", showLegend: false,
    objectName: `shares_${k + 1}` });
}
box("(wider GM axis: ln GM from −20 to 20)", xc[3] + 40, yR3 - 190, wCol - 80, 130, { fontSize: 10, color: GREY, align: "center" });
box("* IHSTAT_Bayes 2.0 also offers a uniform prior on a GM/GSD rectangle (user-set limits) and a prior based on past measurements (GM, GSD, n). " +
    "Category values can also be applied after the analysis: the posterior probability of each category is multiplied by the user’s value and " +
    "the results are rescaled to sum to 100%, which reproduces IHDA.", xLeft, yEnd + 30, 7560, 230, { fontSize: 10, color: "444444" });

(async () => {
  await pres.writeFile({ fileName: "output/fig10_slide.pptx" });
  await applyTheme("output/fig10_slide.pptx", THEME);
})();
