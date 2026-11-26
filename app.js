(() => {
  "use strict";

  // =========================================================================
  // 1. Safe Math Expression Parser & Evaluator
  // =========================================================================
  const MATH_FUNCS = {
    sin: Math.sin,
    cos: Math.cos,
    tan: Math.tan,
    asin: Math.asin,
    acos: Math.acos,
    atan: Math.atan,
    sinh: Math.sinh,
    cosh: Math.cosh,
    tanh: Math.tanh,
    sqrt: Math.sqrt,
    cbrt: Math.cbrt,
    abs: Math.abs,
    ln: Math.log,
    log: Math.log10,
    log10: Math.log10,
    log2: Math.log2,
    exp: Math.exp,
  };

  const MATH_CONSTS = {
    pi: Math.PI,
    e: Math.E,
  };

  function tokenize(input) {
    const tokens = [];
    let i = 0;
    const str = input.trim();

    while (i < str.length) {
      const ch = str[i];

      if (/\s/.test(ch)) {
        i++;
        continue;
      }

      if (/[0-9.]/.test(ch)) {
        let numStr = "";
        let hasDot = false;
        while (i < str.length && (/[0-9]/.test(str[i]) || (str[i] === "." && !hasDot))) {
          if (str[i] === ".") hasDot = true;
          numStr += str[i++];
        }
        // Optional scientific notation: e.g. 1e-4, 2.5E+3
        if (i < str.length && (str[i] === "e" || str[i] === "E")) {
          const next = str[i + 1];
          const next2 = str[i + 2];
          if (/[0-9]/.test(next) || ((next === "+" || next === "-") && /[0-9]/.test(next2))) {
            numStr += str[i++];
            if (str[i] === "+" || str[i] === "-") numStr += str[i++];
            while (i < str.length && /[0-9]/.test(str[i])) {
              numStr += str[i++];
            }
          }
        }
        const value = Number(numStr);
        if (!Number.isFinite(value)) {
          throw new Error(`Invalid number "${numStr}"`);
        }
        tokens.push({ type: "number", value });
        continue;
      }

      if (/[a-zA-Z_]/.test(ch)) {
        let ident = "";
        while (i < str.length && /[a-zA-Z0-9_]/.test(str[i])) {
          ident += str[i++];
        }
        tokens.push({ type: "ident", value: ident.toLowerCase() });
        continue;
      }

      if ("+-*/^".includes(ch)) {
        tokens.push({ type: "op", value: ch });
        i++;
        continue;
      }

      if (ch === "(" || ch === ")") {
        tokens.push({ type: "paren", value: ch });
        i++;
        continue;
      }

      throw new Error(`Unexpected character "${ch}"`);
    }

    // Insert implicit multiplication tokens (e.g. 2x, 3(x+1), (x+1)(x-1), x sin(x))
    const expanded = [];
    for (let idx = 0; idx < tokens.length; idx++) {
      const curr = tokens[idx];
      expanded.push(curr);
      if (idx === tokens.length - 1) break;

      const next = tokens[idx + 1];
      const currIsValue =
        curr.type === "number" ||
        (curr.type === "paren" && curr.value === ")") ||
        (curr.type === "ident" && !Object.prototype.hasOwnProperty.call(MATH_FUNCS, curr.value));
      const nextStartsFactor =
        next.type === "number" ||
        next.type === "ident" ||
        (next.type === "paren" && next.value === "(");

      if (currIsValue && nextStartsFactor) {
        expanded.push({ type: "op", value: "*" });
      }
    }

    return expanded;
  }

  function compileMathExpression(expr) {
    if (!expr || !expr.trim()) {
      throw new Error("Expression cannot be empty.");
    }

    const tokens = tokenize(expr);
    let pos = 0;

    function peek() {
      return tokens[pos] || null;
    }

    function consume() {
      return tokens[pos++];
    }

    function parseExpression() {
      let left = parseTerm();
      while (peek() && peek().type === "op" && (peek().value === "+" || peek().value === "-")) {
        const op = consume().value;
        const right = parseTerm();
        const prevLeft = left;
        left = op === "+" ? (x) => prevLeft(x) + right(x) : (x) => prevLeft(x) - right(x);
      }
      return left;
    }

    function parseTerm() {
      let left = parseUnary();
      while (peek() && peek().type === "op" && (peek().value === "*" || peek().value === "/")) {
        const op = consume().value;
        const right = parseUnary();
        const prevLeft = left;
        left = op === "*" ? (x) => prevLeft(x) * right(x) : (x) => prevLeft(x) / right(x);
      }
      return left;
    }

    function parseUnary() {
      if (peek() && peek().type === "op" && (peek().value === "+" || peek().value === "-")) {
        const op = consume().value;
        const operand = parseUnary();
        return op === "-" ? (x) => -operand(x) : operand;
      }
      return parsePower();
    }

    function parsePower() {
      const base = parsePrimary();
      if (peek() && peek().type === "op" && peek().value === "^") {
        consume();
        const exponent = parseUnary();
        return (x) => Math.pow(base(x), exponent(x));
      }
      return base;
    }

    function parsePrimary() {
      const tok = peek();
      if (!tok) {
        throw new Error("Unexpected end of expression.");
      }

      if (tok.type === "number") {
        consume();
        const val = tok.value;
        return () => val;
      }

      if (tok.type === "ident") {
        consume();
        const name = tok.value;

        if (name === "x") {
          return (x) => x;
        }

        if (Object.prototype.hasOwnProperty.call(MATH_CONSTS, name)) {
          const c = MATH_CONSTS[name];
          return () => c;
        }

        if (Object.prototype.hasOwnProperty.call(MATH_FUNCS, name)) {
          const paren = peek();
          if (!paren || paren.type !== "paren" || paren.value !== "(") {
            throw new Error(`Function "${name}" must be followed by parentheses, e.g. ${name}(x).`);
          }
          consume(); // '('
          const arg = parseExpression();
          const close = peek();
          if (!close || close.type !== "paren" || close.value !== ")") {
            throw new Error(`Missing closing ")" after ${name}(...).`);
          }
          consume(); // ')'
          const fn = MATH_FUNCS[name];
          return (x) => fn(arg(x));
        }

        throw new Error(`Unknown symbol "${name}". Use x as the variable.`);
      }

      if (tok.type === "paren" && tok.value === "(") {
        consume();
        const inner = parseExpression();
        const close = peek();
        if (!close || close.type !== "paren" || close.value !== ")") {
          throw new Error('Missing closing ")".');
        }
        consume();
        return inner;
      }

      throw new Error(`Unexpected token "${tok.value}".`);
    }

    const compiled = parseExpression();
    if (pos < tokens.length) {
      throw new Error(`Unexpected token "${tokens[pos].value}".`);
    }
    return compiled;
  }

  // =========================================================================
  // 2. Numerical Derivatives & Newton-Raphson Solver
  // =========================================================================
  function createDerivatives(f, customDf) {
    const df = customDf
      ? customDf
      : (x) => {
          const h = 1e-6 * Math.max(1, Math.abs(x));
          return (f(x + h) - f(x - h)) / (2 * h);
        };

    const d2f = customDf
      ? (x) => {
          const h = 1e-5 * Math.max(1, Math.abs(x));
          return (customDf(x + h) - customDf(x - h)) / (2 * h);
        }
      : (x) => {
          const h = 1e-4 * Math.max(1, Math.abs(x));
          return (f(x + h) - 2 * f(x) + f(x - h)) / (h * h);
        };

    return { df, d2f };
  }

  function computeConvergenceRatio(f, df, d2f, x) {
    const fx = f(x);
    const dfx = df(x);
    const d2fx = d2f(x);
    if (!Number.isFinite(fx) || !Number.isFinite(dfx) || !Number.isFinite(d2fx)) {
      return NaN;
    }
    if (Math.abs(dfx) < 1e-14) {
      return Infinity;
    }
    return Math.abs((fx * d2fx) / (dfx * dfx));
  }

  function solveNewtonRaphson({ f, df, d2f, x0, tol, maxIter }) {
    const steps = [];
    let xi = x0;
    let stopReason = "max_iter";
    let warning = null;

    const initialRatio = computeConvergenceRatio(f, df, d2f, x0);

    for (let i = 0; i < maxIter; i++) {
      const fx = f(xi);
      const dfx = df(xi);
      const ratio = computeConvergenceRatio(f, df, d2f, xi);

      if (!Number.isFinite(fx) || !Number.isFinite(dfx)) {
        stopReason = "undefined";
        warning = `Function or derivative is undefined at x_${i} = ${formatNum(xi)}.`;
        break;
      }

      if (Math.abs(dfx) < 1e-12) {
        stopReason = "zero_deriv";
        warning = `Derivative f'(x_${i}) is 0 at x_${i} = ${formatNum(xi)} (horizontal tangent).`;
        break;
      }

      const xNext = xi - fx / dfx;
      if (!Number.isFinite(xNext)) {
        stopReason = "diverged";
        warning = `Iteration diverged at step i = ${i}.`;
        break;
      }

      const error = Math.abs(xNext - xi);
      steps.push({ i, xi, fx, dfx, xNext, error, ratio });

      if (error < tol || Math.abs(f(xNext)) < 1e-14) {
        stopReason = "converged";
        xi = xNext;
        break;
      }

      xi = xNext;
    }

    const finalX = steps.length > 0 ? steps[steps.length - 1].xNext : x0;
    const finalFx = f(finalX);

    return {
      steps,
      initialRatio,
      finalX,
      finalFx,
      stopReason,
      warning,
    };
  }

  // =========================================================================
  // 3. Localization (EN / AR)
  // =========================================================================
  const I18N = {
    en: {
      title: "The Newton-Raphson Method",
      subtitle: "Interactive Root-Finding Visualizer & Step-by-Step Iteration Solver",
      iterFormulaLabel: "The formula of the iteration:",
      convCondLabel: "The condition of convergence:",
      inputsTitle: "Parameters & Function",
      presetsLabel: "Quick Examples:",
      fnLabel: "Function f(x) = 0",
      fnHint: "Supports +, -, *, /, ^, sin, cos, tan, exp, ln, log, sqrt, abs, pi, e",
      x0Label: "Initial Guess (x\u2080)",
      tolLabel: "Tolerance (\u03B5)",
      maxIterLabel: "Max Iterations",
      derivLabel: "f'(x) (Optional)",
      solveBtn: "Calculate & Plot",
      resetBtn: "Reset",
      convAtX0: "Convergence Check at x\u2080",
      finalRootLabel: "Estimated Root (Solution)",
      subCardTitle: "Step Substitution",
      graphTitle: "Illustration of the Newton-Raphson Method",
      graphCaption: "Tangents from (x\u1D62, f(x\u1D62)) intersect the x-axis at x\u1D62\u208A\u2081 toward the solution.",
      prevBtn: "Prev",
      playBtn: "Play",
      pauseBtn: "Pause",
      nextBtn: "Next",
      allBtn: "Show All",
      legendTangent: "Tangent (Slope f'(x\u1D62))",
      legendActive: "Active Step",
      legendSolution: "Solution",
      tableTitle: "Iteration Steps Table",
      tableHint: "Click any row to inspect its tangent on the graph",
      colConv: "Conv. Ratio",
      toggleLang: "العربية",
      convOkBadge: "< 1 (Satisfied)",
      convWarnBadge: ">= 1 (Warning)",
      convNaBadge: "Undefined",
      convOkDesc: "Convergence condition holds at x\u2080.",
      convWarnDesc: "Ratio >= 1 at x\u2080; convergence is not guaranteed from this x\u2080.",
      stepsUnit: "steps",
    },
    ar: {
      title: "طريقة نيوتن-رافسون (Newton-Raphson)",
      subtitle: "تمثيل تفاعلي لحساب الجذور والانتقال من x\u2080 إلى x\u2081 ثم x\u2082 ثم x\u2083 خطوة بخطوة",
      iterFormulaLabel: "قانون التكرار:",
      convCondLabel: "شرط التقارب:",
      inputsTitle: "المعطيات والدالة",
      presetsLabel: "أمثلة سريعة:",
      fnLabel: "الدالة f(x) = 0",
      fnHint: "يدعم +, -, *, /, ^, sin, cos, tan, exp, ln, log, sqrt, abs, pi, e",
      x0Label: "القيمة الابتدائية (x\u2080)",
      tolLabel: "نسبة الخطأ (\u03B5)",
      maxIterLabel: "أقصى عدد خطوات",
      derivLabel: "المشتقة f'(x) (اختياري)",
      solveBtn: "احسب وارسم",
      resetBtn: "إعادة ضبط",
      convAtX0: "فحص شرط التقارب عند x\u2080",
      finalRootLabel: "الجذر التقديري (الحل)",
      subCardTitle: "التعويض في القانون",
      graphTitle: "الرسم التوضيحي لطريقة نيوتن-رافسون",
      graphCaption: "المماس عند (x\u1D62, f(x\u1D62)) يقطع محور x في x\u1D62\u208A\u2081 مقترباً من الحل.",
      prevBtn: "السابق",
      playBtn: "تشغيل",
      pauseBtn: "إيقاف",
      nextBtn: "التالي",
      allBtn: "عرض الكل",
      legendTangent: "المماس (الميل f'(x\u1D62))",
      legendActive: "الخطوة الحالية",
      legendSolution: "الحل",
      tableTitle: "جدول خطوات التكرار",
      tableHint: "اضغط على أي صف لعرض مماسه على الرسم البياني",
      colConv: "معامل التقارب",
      toggleLang: "English",
      convOkBadge: "< 1 (متحقق)",
      convWarnBadge: ">= 1 (تحذير)",
      convNaBadge: "غير معرّف",
      convOkDesc: "شرط التقارب متحقق عند x\u2080.",
      convWarnDesc: "القيمة >= 1 عند x\u2080؛ قد لا يتقارب من هذه البداية.",
      stepsUnit: "خطوات",
    },
  };

  // =========================================================================
  // 4. DOM Elements & Application State
  // =========================================================================
  const els = {
    langToggle: document.getElementById("langToggle"),
    presetsGrid: document.getElementById("presetsGrid"),
    solverForm: document.getElementById("solverForm"),
    fnInput: document.getElementById("fnInput"),
    x0Input: document.getElementById("x0Input"),
    tolInput: document.getElementById("tolInput"),
    maxIterInput: document.getElementById("maxIterInput"),
    derivInput: document.getElementById("derivInput"),
    resetBtn: document.getElementById("resetBtn"),
    errorBanner: document.getElementById("errorBanner"),
    convBadge: document.getElementById("convBadge"),
    convValue: document.getElementById("convValue"),
    convDesc: document.getElementById("convDesc"),
    finalRootValue: document.getElementById("finalRootValue"),
    finalFxValue: document.getElementById("finalFxValue"),
    iterCountBadge: document.getElementById("iterCountBadge"),
    activeStepPill: document.getElementById("activeStepPill"),
    substitutionBody: document.getElementById("substitutionBody"),
    graphCanvas: document.getElementById("graphCanvas"),
    prevStepBtn: document.getElementById("prevStepBtn"),
    playBtn: document.getElementById("playBtn"),
    nextStepBtn: document.getElementById("nextStepBtn"),
    showAllBtn: document.getElementById("showAllBtn"),
    zoomInBtn: document.getElementById("zoomInBtn"),
    zoomOutBtn: document.getElementById("zoomOutBtn"),
    fitViewBtn: document.getElementById("fitViewBtn"),
    trailBar: document.getElementById("trailBar"),
    stepsTbody: document.getElementById("stepsTbody"),
  };

  const state = {
    lang: "en",
    f: null,
    df: null,
    d2f: null,
    x0: 5,
    result: null,
    activeStepIndex: 0, // Currently highlighted step i
    showAll: true,
    playTimer: null,
    view: { xMin: -2, xMax: 6, yMin: -6, yMax: 25 },
    dragging: false,
    dragStart: null,
  };

  // =========================================================================
  // 5. Formatting Helpers
  // =========================================================================
  function formatNum(n, digits = 6) {
    if (!Number.isFinite(n)) return "NaN";
    if (Math.abs(n) < 1e-12) return "0";
    if (Math.abs(n) >= 1e5 || Math.abs(n) < 1e-4) {
      return n.toExponential(4);
    }
    return Number(n.toFixed(digits)).toString();
  }

  function showError(msg) {
    if (!msg) {
      els.errorBanner.textContent = "";
      els.errorBanner.classList.add("hidden");
      return;
    }
    els.errorBanner.textContent = msg;
    els.errorBanner.classList.remove("hidden");
  }

  // =========================================================================
  // 6. Canvas Plotting (Matches Slide Illustration)
  // =========================================================================
  function fitViewToResult() {
    if (!state.result || !state.f) return;

    const xs = [state.x0];
    const ys = [0];

    for (const step of state.result.steps) {
      xs.push(step.xi, step.xNext);
      if (Number.isFinite(step.fx)) ys.push(step.fx);
    }
    const f0 = state.f(state.x0);
    if (Number.isFinite(f0)) ys.push(f0);

    let minX = Math.min(...xs);
    let maxX = Math.max(...xs);
    let minY = Math.min(...ys, 0);
    let maxY = Math.max(...ys, 0);

    // Include origin gently if already fairly close
    if (minX > -2 && minX < 3) minX = Math.min(minX, -0.8);
    if (maxX < 2 && maxX > -3) maxX = Math.max(maxX, 0.8);

    const spanX = Math.max(maxX - minX, 2);
    const spanY = Math.max(maxY - minY, 2);

    state.view = {
      xMin: minX - spanX * 0.18,
      xMax: maxX + spanX * 0.18,
      yMin: minY - spanY * 0.18,
      yMax: maxY + spanY * 0.18,
    };
  }

  function niceStep(range, targetTicks = 7) {
    const rough = range / targetTicks;
    const pow10 = Math.pow(10, Math.floor(Math.log10(rough)));
    const frac = rough / pow10;
    let nice;
    if (frac <= 1.5) nice = 1;
    else if (frac <= 3) nice = 2;
    else if (frac <= 7) nice = 5;
    else nice = 10;
    return nice * pow10;
  }

  function drawGraph() {
    const canvas = els.graphCanvas;
    const dpr = window.devicePixelRatio || 1;
    const rect = canvas.getBoundingClientRect();
    const width = Math.max(300, Math.floor(rect.width));
    const height = Math.max(240, Math.floor(rect.height));

    if (canvas.width !== width * dpr || canvas.height !== height * dpr) {
      canvas.width = width * dpr;
      canvas.height = height * dpr;
    }

    const ctx = canvas.getContext("2d");
    ctx.setTransform(dpr, 0, 0, dpr, 0, 0);
    ctx.clearRect(0, 0, width, height);

    const { xMin, xMax, yMin, yMax } = state.view;
    const toPxX = (x) => ((x - xMin) / (xMax - xMin)) * width;
    const toPxY = (y) => height - ((y - yMin) / (yMax - yMin)) * height;

    // 1) Grid lines
    const xStep = niceStep(xMax - xMin, 8);
    const yStep = niceStep(yMax - yMin, 6);

    ctx.lineWidth = 1;
    ctx.strokeStyle = "#eef2f7";
    ctx.fillStyle = "#64748b";
    ctx.font = '11px "Segoe UI", sans-serif';

    const startXTick = Math.ceil(xMin / xStep) * xStep;
    for (let x = startXTick; x <= xMax; x += xStep) {
      const px = toPxX(x);
      ctx.beginPath();
      ctx.moveTo(px, 0);
      ctx.lineTo(px, height);
      ctx.stroke();

      if (Math.abs(x) > 1e-10) {
        const axisY = Math.min(Math.max(toPxY(0), 14), height - 16);
        ctx.textAlign = "center";
        ctx.fillText(formatNum(x, 3), px, axisY + 13);
      }
    }

    const startYTick = Math.ceil(yMin / yStep) * yStep;
    for (let y = startYTick; y <= yMax; y += yStep) {
      const py = toPxY(y);
      ctx.beginPath();
      ctx.moveTo(0, py);
      ctx.lineTo(width, py);
      ctx.stroke();

      if (Math.abs(y) > 1e-10) {
        const axisX = Math.min(Math.max(toPxX(0), 28), width - 10);
        ctx.textAlign = "right";
        ctx.fillText(formatNum(y, 3), axisX - 6, py + 4);
      }
    }

    // 2) Axes
    ctx.strokeStyle = "#475569";
    ctx.lineWidth = 1.4;
    if (yMin <= 0 && yMax >= 0) {
      const y0 = toPxY(0);
      ctx.beginPath();
      ctx.moveTo(0, y0);
      ctx.lineTo(width, y0);
      ctx.stroke();
      ctx.fillStyle = "#334155";
      ctx.font = 'bold 12px "Segoe UI", sans-serif';
      ctx.textAlign = "right";
      ctx.fillText("x", width - 8, y0 - 6);
    }
    if (xMin <= 0 && xMax >= 0) {
      const x0Px = toPxX(0);
      ctx.beginPath();
      ctx.moveTo(x0Px, 0);
      ctx.lineTo(x0Px, height);
      ctx.stroke();
      ctx.fillStyle = "#334155";
      ctx.font = 'bold 12px "Segoe UI", sans-serif';
      ctx.textAlign = "left";
      ctx.fillText("y", x0Px + 6, 14);
    }

    if (!state.f) return;

    // 3) Curve y = f(x)
    ctx.strokeStyle = "#0f172a";
    ctx.lineWidth = 2.4;
    ctx.beginPath();
    let drawing = false;
    let prevPy = null;
    const samples = Math.max(width, 400);
    for (let s = 0; s <= samples; s++) {
      const x = xMin + (s / samples) * (xMax - xMin);
      const y = state.f(x);
      if (!Number.isFinite(y) || Math.abs(y) > (yMax - yMin) * 8 + 1e4) {
        drawing = false;
        prevPy = null;
        continue;
      }
      const px = toPxX(x);
      const py = toPxY(y);
      if (prevPy !== null && Math.abs(py - prevPy) > height * 1.5) {
        drawing = false;
      }
      if (!drawing) {
        ctx.moveTo(px, py);
        drawing = true;
      } else {
        ctx.lineTo(px, py);
      }
      prevPy = py;
    }
    ctx.stroke();

    // 4) Newton-Raphson Steps & Tangents
    const result = state.result;
    if (!result || result.steps.length === 0) return;

    const maxStepToShow = state.showAll ? result.steps.length - 1 : state.activeStepIndex;
    const axisY = toPxY(0);

    for (let idx = 0; idx <= maxStepToShow; idx++) {
      const step = result.steps[idx];
      const isActive = idx === state.activeStepIndex;

      const xStart = toPxX(step.xi);
      const yStart = toPxY(step.fx);
      const xIntercept = toPxX(step.xNext);

      // Vertical dashed line from x_i on x-axis to (x_i, f(x_i))
      ctx.save();
      ctx.setLineDash([4, 4]);
      ctx.strokeStyle = isActive ? "rgba(220, 38, 38, 0.7)" : "rgba(100, 116, 139, 0.45)";
      ctx.lineWidth = isActive ? 1.6 : 1.1;
      ctx.beginPath();
      ctx.moveTo(xStart, axisY);
      ctx.lineTo(xStart, yStart);
      ctx.stroke();
      ctx.restore();

      // Tangent line passing through (x_i, f(x_i)) and (x_{i+1}, 0)
      const dx = step.xNext - step.xi;
      const extX1 = step.xi - dx * 0.2;
      const extY1 = step.fx + step.dfx * (extX1 - step.xi);
      const extX2 = step.xNext + dx * 0.15;
      const extY2 = step.fx + step.dfx * (extX2 - step.xi);

      ctx.strokeStyle = isActive ? "#dc2626" : "#64748b";
      ctx.lineWidth = isActive ? 2.3 : 1.3;
      ctx.beginPath();
      ctx.moveTo(toPxX(extX1), toPxY(extY1));
      ctx.lineTo(toPxX(extX2), toPxY(extY2));
      ctx.stroke();

      // Point on curve (x_i, f(x_i))
      ctx.fillStyle = isActive ? "#dc2626" : "#334155";
      ctx.beginPath();
      ctx.arc(xStart, yStart, isActive ? 5 : 3.5, 0, Math.PI * 2);
      ctx.fill();

      // X-axis marker for x_i
      ctx.fillStyle = isActive ? "#dc2626" : "#1e293b";
      ctx.beginPath();
      ctx.arc(xStart, axisY, isActive ? 4.5 : 3, 0, Math.PI * 2);
      ctx.fill();

      // Labels for first few steps and active step to avoid clutter
      if (isActive || idx < 4) {
        ctx.font = isActive ? 'bold 12px Georgia, serif' : '11px Georgia, serif';
        ctx.fillStyle = isActive ? "#b91c1c" : "#1e293b";
        ctx.textAlign = "center";
        const labelYOffset = step.fx >= 0 ? axisY + 26 : axisY - 12;
        ctx.fillText(`x${toSubscript(idx)}`, xStart, Math.min(Math.max(labelYOffset, 14), height - 6));

        if (isActive) {
          ctx.fillStyle = "#b91c1c";
          ctx.fillText(`f(x${toSubscript(idx)})`, xStart, Math.max(14, yStart - 10));

          // Target x_{i+1} marker on x-axis
          ctx.fillStyle = "#2563eb";
          ctx.beginPath();
          ctx.arc(xIntercept, axisY, 5, 0, Math.PI * 2);
          ctx.fill();
          ctx.font = 'bold 12px Georgia, serif';
          ctx.fillText(`x${toSubscript(idx + 1)}`, xIntercept, Math.min(Math.max(axisY - 10, 14), height - 8));
        }
      }
    }

    // 5) Final Solution marker
    if (result.stopReason === "converged") {
      const rootX = toPxX(result.finalX);
      ctx.fillStyle = "#059669";
      ctx.beginPath();
      ctx.arc(rootX, axisY, 5.5, 0, Math.PI * 2);
      ctx.fill();
      ctx.font = 'bold 11px "Segoe UI", sans-serif';
      ctx.textAlign = "center";
      ctx.fillText("Solution", rootX, Math.max(14, axisY - 12));
    }
  }

  function toSubscript(num) {
    const subs = ["\u2080", "\u2081", "\u2082", "\u2083", "\u2084", "\u2085", "\u2086", "\u2087", "\u2088", "\u2089"];
    return String(num)
      .split("")
      .map((d) => subs[Number(d)] ?? d)
      .join("");
  }

  // =========================================================================
  // 7. UI Updates (Summary, Substitution, Trail, Table)
  // =========================================================================
  function renderUI() {
    const dict = I18N[state.lang];
    const result = state.result;
    if (!result) return;

    // Convergence Card at x0
    const ratio = result.initialRatio;
    if (!Number.isFinite(ratio)) {
      els.convBadge.className = "badge badge-warn";
      els.convBadge.textContent = dict.convNaBadge;
      els.convValue.textContent = "Undefined";
      els.convDesc.textContent = "";
    } else if (ratio < 1) {
      els.convBadge.className = "badge badge-ok";
      els.convBadge.textContent = dict.convOkBadge;
      els.convValue.textContent = `|Ratio| = ${formatNum(ratio, 6)}`;
      els.convDesc.textContent = dict.convOkDesc;
    } else {
      els.convBadge.className = "badge badge-warn";
      els.convBadge.textContent = dict.convWarnBadge;
      els.convValue.textContent = `|Ratio| = ${formatNum(ratio, 6)}`;
      els.convDesc.textContent = dict.convWarnDesc;
    }

    // Final Root Card
    els.iterCountBadge.textContent = `${result.steps.length} ${dict.stepsUnit}`;
    els.finalRootValue.textContent = `x \u2248 ${formatNum(result.finalX, 6)}`;
    els.finalFxValue.textContent = `f(x) = ${formatNum(result.finalFx, 8)}`;

    if (result.warning) {
      showError(result.warning);
    }

    // Clamp activeStepIndex
    if (result.steps.length === 0) {
      state.activeStepIndex = 0;
    } else {
      state.activeStepIndex = Math.max(0, Math.min(state.activeStepIndex, result.steps.length - 1));
    }

    renderSubstitution();
    renderTrail();
    renderTable();
    updatePlaybackButtons();
    drawGraph();
  }

  function renderSubstitution() {
    const result = state.result;
    if (!result || result.steps.length === 0) {
      els.activeStepPill.textContent = "i = 0";
      els.substitutionBody.textContent =
        state.lang === "ar" ? "لا توجد خطوات تكرار محسوبة." : "No iteration steps computed.";
      return;
    }

    const s = result.steps[state.activeStepIndex];
    els.activeStepPill.textContent = `i = ${s.i}`;
    els.substitutionBody.innerHTML = [
      `<div>x${toSubscript(s.i + 1)} = x${toSubscript(s.i)} - f(x${toSubscript(s.i)}) / f'(x${toSubscript(s.i)})</div>`,
      `<div>x${toSubscript(s.i + 1)} = ${formatNum(s.xi, 6)} - (${formatNum(s.fx, 6)}) / (${formatNum(s.dfx, 6)})</div>`,
      `<div><strong>x${toSubscript(s.i + 1)} = ${formatNum(s.xNext, 6)}</strong></div>`,
    ].join("");
  }

  function renderTrail() {
    const result = state.result;
    els.trailBar.innerHTML = "";
    if (!result || result.steps.length === 0) return;

    const points = [{ label: `x\u2080 = ${formatNum(state.x0, 4)}` }];
    for (const s of result.steps) {
      points.push({
        label: `x${toSubscript(s.i + 1)} = ${formatNum(s.xNext, 4)}`,
      });
    }

    points.forEach((pt, idx) => {
      const btn = document.createElement("button");
      btn.type = "button";
      let cls = "trail-chip";
      if (state.showAll) {
        if (idx === points.length - 1 && result.stopReason === "converged") {
          cls += " solution";
        } else if (idx === state.activeStepIndex) {
          cls += " active";
        }
      } else {
        if (idx === state.activeStepIndex) cls += " active";
        else if (idx === state.activeStepIndex + 1) cls += " target";
      }
      btn.className = cls;
      btn.textContent = pt.label;
      btn.addEventListener("click", () => {
        stopPlayback();
        if (idx === points.length - 1) {
          state.showAll = true;
          state.activeStepIndex = result.steps.length - 1;
        } else {
          state.showAll = false;
          state.activeStepIndex = idx;
        }
        renderUI();
      });
      els.trailBar.appendChild(btn);

      if (idx < points.length - 1) {
        const arrow = document.createElement("span");
        arrow.className = "trail-arrow";
        arrow.textContent = "\u2192";
        els.trailBar.appendChild(arrow);
      }
    });
  }

  function renderTable() {
    const result = state.result;
    els.stepsTbody.innerHTML = "";
    if (!result) return;

    for (const s of result.steps) {
      const tr = document.createElement("tr");
      if (s.i === state.activeStepIndex) {
        tr.classList.add("active-row");
      }
      tr.innerHTML = `
        <td>${s.i}</td>
        <td>${formatNum(s.xi, 6)}</td>
        <td>${formatNum(s.fx, 6)}</td>
        <td>${formatNum(s.dfx, 6)}</td>
        <td><strong>${formatNum(s.xNext, 6)}</strong></td>
        <td>${formatNum(s.error, 6)}</td>
        <td>${Number.isFinite(s.ratio) ? formatNum(s.ratio, 4) : "NaN"}</td>
      `;
      tr.addEventListener("click", () => {
        stopPlayback();
        state.showAll = false;
        state.activeStepIndex = s.i;
        renderUI();
      });
      els.stepsTbody.appendChild(tr);
    }
  }

  function updatePlaybackButtons() {
    const total = state.result ? state.result.steps.length : 0;
    els.prevStepBtn.disabled = total === 0 || state.activeStepIndex <= 0;
    els.nextStepBtn.disabled = total === 0 || state.activeStepIndex >= total - 1;
    els.playBtn.disabled = total <= 1;
    els.showAllBtn.disabled = total === 0;
  }

  // =========================================================================
  // 8. Actions & Event Handlers
  // =========================================================================
  function runSolver() {
    stopPlayback();
    showError("");

    const fnExpr = els.fnInput.value.trim();
    const derivExpr = els.derivInput.value.trim();
    const x0 = Number(els.x0Input.value);
    const tol = Number(els.tolInput.value);
    const maxIter = Math.max(1, Math.min(50, Math.floor(Number(els.maxIterInput.value) || 15)));

    if (!Number.isFinite(x0)) {
      showError("Please enter a valid initial guess x0.");
      return;
    }
    if (!Number.isFinite(tol) || tol <= 0) {
      showError("Tolerance must be a positive number.");
      return;
    }

    try {
      const f = compileMathExpression(fnExpr);
      const testVal = f(x0);
      if (typeof testVal !== "number") {
        throw new Error("Could not evaluate f(x0).");
      }

      const customDf = derivExpr ? compileMathExpression(derivExpr) : null;
      const { df, d2f } = createDerivatives(f, customDf);

      state.f = f;
      state.df = df;
      state.d2f = d2f;
      state.x0 = x0;
      state.result = solveNewtonRaphson({ f, df, d2f, x0, tol, maxIter });
      state.activeStepIndex = Math.max(0, state.result.steps.length - 1);
      state.showAll = true;

      fitViewToResult();
      renderUI();
    } catch (err) {
      showError(err.message || "Invalid expression.");
    }
  }

  function stopPlayback() {
    if (state.playTimer !== null) {
      clearInterval(state.playTimer);
      state.playTimer = null;
      const dict = I18N[state.lang];
      els.playBtn.innerHTML = `&#9654; <span>${dict.playBtn}</span>`;
    }
  }

  function togglePlayback() {
    if (!state.result || state.result.steps.length <= 1) return;

    if (state.playTimer !== null) {
      stopPlayback();
      return;
    }

    const dict = I18N[state.lang];
    els.playBtn.innerHTML = `&#10074;&#10074; <span>${dict.pauseBtn}</span>`;
    state.showAll = false;
    state.activeStepIndex = 0;
    renderUI();

    state.playTimer = setInterval(() => {
      if (!state.result || state.activeStepIndex >= state.result.steps.length - 1) {
        stopPlayback();
        return;
      }
      state.activeStepIndex++;
      renderUI();
    }, 950);
  }

  function applyLanguage(lang) {
    state.lang = lang;
    const dict = I18N[lang];
    document.documentElement.lang = lang;
    document.documentElement.dir = lang === "ar" ? "rtl" : "ltr";
    els.langToggle.textContent = dict.toggleLang;

    document.querySelectorAll("[data-i18n]").forEach((el) => {
      const key = el.getAttribute("data-i18n");
      if (dict[key]) {
        el.textContent = dict[key];
      }
    });

    if (state.result) renderUI();
  }

  // Presets
  els.presetsGrid.addEventListener("click", (e) => {
    const btn = e.target.closest(".preset-btn");
    if (!btn) return;
    els.presetsGrid.querySelectorAll(".preset-btn").forEach((b) => b.classList.remove("active"));
    btn.classList.add("active");
    els.fnInput.value = btn.dataset.fn;
    els.x0Input.value = btn.dataset.x0;
    els.derivInput.value = "";
    runSolver();
  });

  els.solverForm.addEventListener("submit", (e) => {
    e.preventDefault();
    runSolver();
  });

  els.resetBtn.addEventListener("click", () => {
    els.fnInput.value = "x^2 - 4";
    els.x0Input.value = "5";
    els.tolInput.value = "0.0001";
    els.maxIterInput.value = "15";
    els.derivInput.value = "";
    els.presetsGrid.querySelectorAll(".preset-btn").forEach((b, idx) => {
      b.classList.toggle("active", idx === 0);
    });
    runSolver();
  });

  els.prevStepBtn.addEventListener("click", () => {
    stopPlayback();
    state.showAll = false;
    state.activeStepIndex = Math.max(0, state.activeStepIndex - 1);
    renderUI();
  });

  els.nextStepBtn.addEventListener("click", () => {
    stopPlayback();
    if (!state.result) return;
    state.showAll = false;
    state.activeStepIndex = Math.min(state.result.steps.length - 1, state.activeStepIndex + 1);
    renderUI();
  });

  els.playBtn.addEventListener("click", togglePlayback);

  els.showAllBtn.addEventListener("click", () => {
    stopPlayback();
    if (!state.result) return;
    state.showAll = true;
    state.activeStepIndex = Math.max(0, state.result.steps.length - 1);
    renderUI();
  });

  // Zoom & Pan controls
  function zoomBy(factor) {
    const cx = (state.view.xMin + state.view.xMax) / 2;
    const cy = (state.view.yMin + state.view.yMax) / 2;
    const halfW = ((state.view.xMax - state.view.xMin) / 2) * factor;
    const halfH = ((state.view.yMax - state.view.yMin) / 2) * factor;
    state.view = { xMin: cx - halfW, xMax: cx + halfW, yMin: cy - halfH, yMax: cy + halfH };
    drawGraph();
  }

  els.zoomInBtn.addEventListener("click", () => zoomBy(0.75));
  els.zoomOutBtn.addEventListener("click", () => zoomBy(1.33));
  els.fitViewBtn.addEventListener("click", () => {
    fitViewToResult();
    drawGraph();
  });

  els.graphCanvas.addEventListener("mousedown", (e) => {
    state.dragging = true;
    state.dragStart = { x: e.clientX, y: e.clientY, view: { ...state.view } };
  });

  window.addEventListener("mousemove", (e) => {
    if (!state.dragging || !state.dragStart) return;
    const rect = els.graphCanvas.getBoundingClientRect();
    const dxPx = e.clientX - state.dragStart.x;
    const dyPx = e.clientY - state.dragStart.y;
    const v = state.dragStart.view;
    const dxWorld = (dxPx / rect.width) * (v.xMax - v.xMin);
    const dyWorld = (dyPx / rect.height) * (v.yMax - v.yMin);
    state.view = {
      xMin: v.xMin - dxWorld,
      xMax: v.xMax - dxWorld,
      yMin: v.yMin + dyWorld,
      yMax: v.yMax + dyWorld,
    };
    drawGraph();
  });

  window.addEventListener("mouseup", () => {
    state.dragging = false;
    state.dragStart = null;
  });

  els.graphCanvas.addEventListener(
    "wheel",
    (e) => {
      e.preventDefault();
      zoomBy(e.deltaY > 0 ? 1.15 : 0.87);
    },
    { passive: false }
  );

  els.langToggle.addEventListener("click", () => {
    applyLanguage(state.lang === "en" ? "ar" : "en");
  });

  window.addEventListener("resize", drawGraph);

  // Initialize
  applyLanguage("en");
  runSolver();
})();
