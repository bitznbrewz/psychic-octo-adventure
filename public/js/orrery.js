(function () {
  var canvas = document.getElementById("orrery-canvas");
  var portal = document.getElementById("orrery-portal");
  var stage = canvas && canvas.parentElement;
  if (!canvas || !canvas.getContext) return;

  var ctx = canvas.getContext("2d");
  if (!ctx) return;

  var motionQuery =
    window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)");
  var reducedMotion = !!(motionQuery && motionQuery.matches);
  var rafId = null;

  var PALETTES = {
    light: {
      // Lustrous silver & antique gold
      ringPrimary: "rgba(184, 142, 46, 0.42)",
      ringSecondary: "rgba(128, 142, 162, 0.44)",
      ringDashed: "rgba(184, 142, 46, 0.24)",
      bezelTick: "rgba(154, 118, 36, 0.45)",
      bezelMajor: "rgba(126, 94, 24, 0.72)",
      spoke: "rgba(160, 134, 72, 0.24)",
      sunCore: "#fff7db",
      sunMid: "#e2bc5b",
      sunEdge: "#a97d22",
      sunHalo: "rgba(214, 171, 68, 0.26)",
      sunGlow: "rgba(196, 152, 48, 0.35)",
      starDust: null,
      planets: [
        { light: "#f8fafc", mid: "#cbd5e1", dark: "#64748b", trail: "rgba(148, 163, 184, 0.38)" }, // silver
        { light: "#fef3c7", mid: "#dfc06a", dark: "#966d1b", trail: "rgba(196, 155, 58, 0.36)" }, // gold
        { light: "#f1f5f9", mid: "#b6c2d1", dark: "#526072", trail: "rgba(125, 142, 164, 0.34)" }, // platinum
        { light: "#fffbeb", mid: "#d4af37", dark: "#855d12", trail: "rgba(184, 142, 46, 0.32)" }, // burnished gold (ringed)
        { light: "#e2e8f0", mid: "#9aa8ba", dark: "#475569", trail: "rgba(116, 132, 154, 0.30)" }  // brushed silver
      ],
      planetRing: "rgba(184, 142, 46, 0.62)",
      moon: "#94a3b8"
    },
    dark: {
      // Cosmic aurora: luminous cyan starlight, amethyst & warm rose-copper
      ringPrimary: "rgba(125, 211, 252, 0.28)",
      ringSecondary: "rgba(192, 132, 252, 0.28)",
      ringDashed: "rgba(244, 162, 135, 0.22)",
      bezelTick: "rgba(148, 163, 184, 0.30)",
      bezelMajor: "rgba(125, 211, 252, 0.62)",
      spoke: "rgba(167, 139, 250, 0.20)",
      sunCore: "#f0f9ff",
      sunMid: "#818cf8",
      sunEdge: "#4c1d95",
      sunHalo: "rgba(96, 165, 250, 0.24)",
      sunGlow: "rgba(167, 139, 250, 0.55)",
      starDust: "rgba(224, 242, 254, 0.55)",
      planets: [
        { light: "#e0f2fe", mid: "#38bdf8", dark: "#0369a1", trail: "rgba(56, 189, 248, 0.40)" },  // starlight cyan
        { light: "#ffedd5", mid: "#f59e8b", dark: "#9a3412", trail: "rgba(245, 158, 139, 0.36)" }, // rose-copper
        { light: "#f3e8ff", mid: "#c084fc", dark: "#6b21a8", trail: "rgba(192, 132, 252, 0.36)" }, // amethyst
        { light: "#fef9c3", mid: "#fbbf24", dark: "#92400e", trail: "rgba(251, 191, 36, 0.32)" },  // amber star (ringed)
        { light: "#cffafe", mid: "#2dd4bf", dark: "#115e59", trail: "rgba(45, 212, 191, 0.32)" }   // seafoam nebula
      ],
      planetRing: "rgba(251, 191, 36, 0.55)",
      moon: "#bae6fd"
    }
  };

  var ORBITS = [
    { rFrac: 0.21, speed: 0.22, phase: 0.4, tilt: 0.88, size: 5.5, primary: true, spoke: true, moon: null },
    { rFrac: 0.29, speed: 0.145, phase: 2.35, tilt: 0.86, size: 7.5, primary: false, spoke: false, moon: { dist: 14, speed: 0.95, size: 2.2 } },
    { rFrac: 0.37, speed: 0.098, phase: 4.1, tilt: 0.85, size: 8.5, primary: true, spoke: true, moon: { dist: 16, speed: -0.75, size: 2.4 } },
    { rFrac: 0.46, speed: 0.066, phase: 1.15, tilt: 0.84, size: 11.0, primary: false, spoke: false, ringed: true, moon: null },
    { rFrac: 0.55, speed: 0.042, phase: 5.2, tilt: 0.83, size: 6.5, primary: true, spoke: false, moon: { dist: 13, speed: 0.65, size: 2.0 } }
  ];

  // Deterministic faint stars for dark mode
  var STARS = [];
  for (var i = 0; i < 42; i++) {
    var a = i * 2.399963229728653; // golden angle
    var dist = 0.24 + ((i * 37) % 100) / 145;
    STARS.push({
      angle: a,
      dist: dist,
      radius: 0.7 + (i % 3) * 0.45,
      twinkleSpeed: 0.4 + (i % 5) * 0.22,
      twinklePhase: i * 1.7
    });
  }

  var state = {
    width: 0,
    height: 0,
    dpr: 1,
    dark: document.documentElement.classList.contains("dark"),
    hoveringPortal: false,
    hoverBlend: 0,
    startTime: null
  };

  function easeOutCubic(t) {
    var clamped = Math.max(0, Math.min(1, t));
    return 1 - Math.pow(1 - clamped, 3);
  }

  function resize() {
    var w = canvas.clientWidth || (stage ? stage.clientWidth : 0);
    var h = canvas.clientHeight || (stage ? stage.clientHeight : 0);
    state.dpr = Math.min(window.devicePixelRatio || 1, 2);
    state.width = Math.max(1, Math.floor(w));
    state.height = Math.max(1, Math.floor(h));
    canvas.width = Math.floor(state.width * state.dpr);
    canvas.height = Math.floor(state.height * state.dpr);
    ctx.setTransform(state.dpr, 0, 0, state.dpr, 0, 0);
  }

  function syncTheme() {
    state.dark = document.documentElement.classList.contains("dark");
    if (reducedMotion) {
      drawFrame(performance.now());
    }
  }

  function drawStarfield(cx, cy, maxR, t, reveal, palette) {
    if (!palette.starDust) return;
    ctx.save();
    for (var i = 0; i < STARS.length; i++) {
      var s = STARS[i];
      var x = cx + Math.cos(s.angle + t * 0.008) * maxR * s.dist;
      var y = cy + Math.sin(s.angle + t * 0.008) * maxR * s.dist * 0.92;
      var twinkle = 0.4 + 0.6 * (0.5 + 0.5 * Math.sin(t * s.twinkleSpeed + s.twinklePhase));
      ctx.globalAlpha = reveal * twinkle * 0.7;
      ctx.fillStyle = palette.starDust;
      ctx.beginPath();
      ctx.arc(x, y, s.radius, 0, Math.PI * 2);
      ctx.fill();
    }
    ctx.restore();
  }

  function drawOuterBezel(cx, cy, maxR, t, reveal, palette) {
    var outerR = maxR * 0.61 * (0.94 + 0.06 * reveal);
    var innerR = outerR - 8;
    var rot = -t * 0.018;

    ctx.save();
    ctx.globalAlpha = reveal * 0.9;
    ctx.strokeStyle = palette.ringDashed;
    ctx.lineWidth = 1;
    ctx.beginPath();
    ctx.ellipse(cx, cy, outerR, outerR * 0.83, 0, 0, Math.PI * 2);
    ctx.stroke();

    for (var i = 0; i < 72; i++) {
      var ang = rot + (i / 72) * Math.PI * 2;
      var isMajor = i % 6 === 0;
      var len = isMajor ? 8 : 4;
      var r1 = outerR;
      var r2 = outerR - len;
      ctx.strokeStyle = isMajor ? palette.bezelMajor : palette.bezelTick;
      ctx.lineWidth = isMajor ? 1.35 : 0.85;
      ctx.beginPath();
      ctx.moveTo(cx + Math.cos(ang) * r1, cy + Math.sin(ang) * r1 * 0.83);
      ctx.lineTo(cx + Math.cos(ang) * r2, cy + Math.sin(ang) * r2 * 0.83);
      ctx.stroke();
    }

    // Subtle secondary engraved inner track
    ctx.strokeStyle = palette.ringDashed;
    ctx.lineWidth = 0.75;
    ctx.setLineDash([3, 6]);
    ctx.beginPath();
    ctx.ellipse(cx, cy, innerR - 4, (innerR - 4) * 0.83, 0, 0, Math.PI * 2);
    ctx.stroke();
    ctx.restore();
  }

  function drawOrbitRing(cx, cy, rx, ry, isPrimary, reveal, palette) {
    ctx.save();
    ctx.globalAlpha = reveal;
    ctx.strokeStyle = isPrimary ? palette.ringPrimary : palette.ringSecondary;
    ctx.lineWidth = isPrimary ? 1.2 : 0.95;
    ctx.beginPath();
    ctx.ellipse(cx, cy, rx, ry, 0, 0, Math.PI * 2);
    ctx.stroke();
    ctx.restore();
  }

  function drawCentralOrb(cx, cy, baseR, t, reveal, palette) {
    var pulse = 1 + 0.025 * Math.sin(t * 1.4) + state.hoverBlend * 0.08;
    var sunR = baseR * pulse;

    ctx.save();
    ctx.globalAlpha = reveal;

    // Soft outer halo
    var haloGrad = ctx.createRadialGradient(cx, cy, sunR * 0.5, cx, cy, sunR * 2.15);
    haloGrad.addColorStop(0, palette.sunHalo);
    haloGrad.addColorStop(1, "rgba(0,0,0,0)");
    ctx.fillStyle = haloGrad;
    ctx.beginPath();
    ctx.arc(cx, cy, sunR * 2.15, 0, Math.PI * 2);
    ctx.fill();

    // Slowly counter-rotating filigree rings around the central orb
    var ringR1 = sunR * 1.24;
    var ringR2 = sunR * 1.38;
    ctx.strokeStyle = palette.ringPrimary;
    ctx.lineWidth = 1.1;
    ctx.setLineDash([10, 8]);
    ctx.beginPath();
    ctx.arc(cx, cy, ringR1, t * 0.14, t * 0.14 + Math.PI * 2);
    ctx.stroke();

    ctx.strokeStyle = palette.ringSecondary;
    ctx.lineWidth = 0.9;
    ctx.setLineDash([3, 7]);
    ctx.beginPath();
    ctx.arc(cx, cy, ringR2, -t * 0.1, -t * 0.1 + Math.PI * 2);
    ctx.stroke();
    ctx.setLineDash([]);

    // Metallic / luminous core sphere
    if (state.dark) {
      ctx.shadowColor = palette.sunGlow;
      ctx.shadowBlur = 26 + state.hoverBlend * 14;
    } else {
      ctx.shadowColor = palette.sunGlow;
      ctx.shadowBlur = 16 + state.hoverBlend * 10;
    }

    var grad = ctx.createRadialGradient(
      cx - sunR * 0.28,
      cy - sunR * 0.28,
      sunR * 0.12,
      cx,
      cy,
      sunR
    );
    grad.addColorStop(0, palette.sunCore);
    grad.addColorStop(0.55, palette.sunMid);
    grad.addColorStop(1, palette.sunEdge);
    ctx.fillStyle = grad;
    ctx.beginPath();
    ctx.arc(cx, cy, sunR, 0, Math.PI * 2);
    ctx.fill();

    // Crisp rim highlight
    ctx.shadowBlur = 0;
    ctx.strokeStyle = palette.bezelMajor;
    ctx.lineWidth = 1.2;
    ctx.beginPath();
    ctx.arc(cx, cy, sunR, 0, Math.PI * 2);
    ctx.stroke();

    ctx.restore();
  }

  function drawPlanet(body, palette, reveal) {
    var colors = palette.planets[body.index];
    var r = body.radius;

    ctx.save();
    ctx.globalAlpha = reveal * body.depthAlpha;

    // Subtle mechanical spoke to the hub
    if (body.spoke) {
      ctx.strokeStyle = palette.spoke;
      ctx.lineWidth = 0.85;
      ctx.beginPath();
      ctx.moveTo(body.cx, body.cy);
      ctx.lineTo(body.x, body.y);
      ctx.stroke();
    }

    // Delicate arc trail behind the planet
    ctx.strokeStyle = colors.trail;
    ctx.lineWidth = Math.max(1.2, r * 0.28);
    ctx.lineCap = "round";
    ctx.beginPath();
    var trailSteps = 18;
    var trailArc = 0.42;
    for (var s = 0; s <= trailSteps; s++) {
      var frac = s / trailSteps;
      var a = body.angle - frac * trailArc;
      var tx = body.cx + Math.cos(a) * body.rx;
      var ty = body.cy + Math.sin(a) * body.ry;
      if (s === 0) ctx.moveTo(tx, ty);
      else ctx.lineTo(tx, ty);
    }
    ctx.stroke();

    // Back half of planetary ring (if ringed)
    if (body.ringed) {
      ctx.strokeStyle = palette.planetRing;
      ctx.lineWidth = 1.6;
      ctx.beginPath();
      ctx.ellipse(body.x, body.y, r * 1.95, r * 0.65, -0.35, Math.PI, Math.PI * 2);
      ctx.stroke();
    }

    // Sphere with directional specular gradient
    if (state.dark) {
      ctx.shadowColor = colors.mid;
      ctx.shadowBlur = 12;
    }
    var pGrad = ctx.createRadialGradient(
      body.x - r * 0.32,
      body.y - r * 0.32,
      r * 0.1,
      body.x,
      body.y,
      r
    );
    pGrad.addColorStop(0, colors.light);
    pGrad.addColorStop(0.55, colors.mid);
    pGrad.addColorStop(1, colors.dark);
    ctx.fillStyle = pGrad;
    ctx.beginPath();
    ctx.arc(body.x, body.y, r, 0, Math.PI * 2);
    ctx.fill();
    ctx.shadowBlur = 0;

    // Front half of planetary ring (if ringed)
    if (body.ringed) {
      ctx.strokeStyle = palette.planetRing;
      ctx.lineWidth = 1.8;
      ctx.beginPath();
      ctx.ellipse(body.x, body.y, r * 1.95, r * 0.65, -0.35, 0, Math.PI);
      ctx.stroke();
    }

    // Tiny orbiting moon
    if (body.moonPos) {
      ctx.strokeStyle = palette.ringDashed;
      ctx.lineWidth = 0.6;
      ctx.beginPath();
      ctx.arc(body.x, body.y, body.moonDist, 0, Math.PI * 2);
      ctx.stroke();

      ctx.fillStyle = palette.moon;
      ctx.beginPath();
      ctx.arc(body.moonPos.x, body.moonPos.y, body.moonSize, 0, Math.PI * 2);
      ctx.fill();
    }

    ctx.restore();
  }

  function drawFrame(now) {
    if (state.startTime === null) {
      state.startTime = now;
    }

    var elapsed = (now - state.startTime) / 1000;
    var reveal = reducedMotion ? 1 : easeOutCubic(elapsed / 2.4);
    var t = reducedMotion ? 1.8 : elapsed;

    // Smooth hover transition
    var targetHover = state.hoveringPortal ? 1 : 0;
    state.hoverBlend += (targetHover - state.hoverBlend) * 0.08;

    var w = state.width;
    var h = state.height;
    ctx.clearRect(0, 0, w, h);

    var palette = state.dark ? PALETTES.dark : PALETTES.light;
    var minDim = Math.min(w, h);
    var maxR = minDim * 0.78;
    var cx = w * 0.5;
    var cy = h * 0.5;
    var sunR = Math.max(40, Math.min(54, minDim * 0.105));

    // Keep portal button sized to the fixed central orb
    if (portal) {
      portal.style.width = (sunR * 2.05).toFixed(1) + "px";
      portal.style.height = (sunR * 2.05).toFixed(1) + "px";
    }

    drawStarfield(cx, cy, maxR, t, reveal, palette);
    drawOuterBezel(cx, cy, maxR, t, reveal, palette);

    // Draw orbital rings and collect planet depth layers
    var backBodies = [];
    var frontBodies = [];

    for (var i = 0; i < ORBITS.length; i++) {
      var o = ORBITS[i];
      var ringReveal = reducedMotion ? 1 : easeOutCubic((elapsed - i * 0.16) / 1.9);
      var rx = maxR * o.rFrac * (0.9 + 0.1 * ringReveal);
      var ry = rx * o.tilt;

      drawOrbitRing(cx, cy, rx, ry, o.primary, ringReveal, palette);

      var angle = o.phase + t * o.speed;
      var sinA = Math.sin(angle);
      var cosA = Math.cos(angle);
      var depthScale = 0.84 + 0.24 * ((sinA + 1) * 0.5);
      var x = cx + cosA * rx;
      var y = cy + sinA * ry;
      var radius = Math.max(3.5, (o.size * minDim) / 560) * depthScale;

      var moonPos = null;
      var moonDist = 0;
      var moonSize = 0;
      if (o.moon) {
        moonDist = (o.moon.dist * minDim) / 560;
        moonSize = Math.max(1.5, (o.moon.size * minDim) / 560);
        var mAng = t * o.moon.speed + i;
        moonPos = {
          x: x + Math.cos(mAng) * moonDist,
          y: y + Math.sin(mAng) * moonDist * 0.85
        };
      }

      var body = {
        index: i,
        cx: cx,
        cy: cy,
        rx: rx,
        ry: ry,
        x: x,
        y: y,
        angle: angle,
        radius: radius,
        spoke: o.spoke,
        ringed: !!o.ringed,
        moonPos: moonPos,
        moonDist: moonDist,
        moonSize: moonSize,
        depthAlpha: 0.72 + 0.28 * ((sinA + 1) * 0.5),
        reveal: ringReveal
      };

      if (sinA < 0) backBodies.push(body);
      else frontBodies.push(body);
    }

    // Painter's order: back planets -> central sun orb -> front planets
    for (var b = 0; b < backBodies.length; b++) {
      drawPlanet(backBodies[b], palette, backBodies[b].reveal);
    }

    drawCentralOrb(cx, cy, sunR, t, reveal, palette);

    for (var f = 0; f < frontBodies.length; f++) {
      drawPlanet(frontBodies[f], palette, frontBodies[f].reveal);
    }

    if (!reducedMotion) {
      rafId = requestAnimationFrame(drawFrame);
    } else {
      rafId = null;
    }
  }

  function handleResize() {
    resize();
    if (reducedMotion) {
      drawFrame(performance.now());
    }
  }

  function handleMotionChange(ev) {
    reducedMotion = !!ev.matches;
    if (reducedMotion) {
      if (rafId !== null) {
        cancelAnimationFrame(rafId);
        rafId = null;
      }
      drawFrame(performance.now());
    } else if (rafId === null) {
      rafId = requestAnimationFrame(drawFrame);
    }
  }

  if (motionQuery) {
    if (motionQuery.addEventListener) {
      motionQuery.addEventListener("change", handleMotionChange);
    } else if (motionQuery.addListener) {
      motionQuery.addListener(handleMotionChange);
    }
  }

  // Observe light/dark theme toggle changes live
  var themeObserver = new MutationObserver(syncTheme);
  themeObserver.observe(document.documentElement, {
    attributes: true,
    attributeFilter: ["class"]
  });

  if (portal) {
    portal.addEventListener("mouseenter", function () {
      state.hoveringPortal = true;
    });
    portal.addEventListener("mouseleave", function () {
      state.hoveringPortal = false;
    });
    portal.addEventListener("focus", function () {
      state.hoveringPortal = true;
    });
    portal.addEventListener("blur", function () {
      state.hoveringPortal = false;
    });
  }

  if (window.ResizeObserver) {
    var ro = new ResizeObserver(handleResize);
    if (stage) ro.observe(stage);
    ro.observe(canvas);
  } else {
    window.addEventListener("resize", handleResize);
  }

  resize();
  // Only hide for slow fade-in once orrery.js is running cleanly; never hides portal if script fails
  if (stage && !reducedMotion) {
    stage.classList.add("is-entering");
  }
  rafId = requestAnimationFrame(function (ts) {
    if (stage) {
      stage.classList.remove("is-entering");
      stage.classList.add("is-ready");
    }
    drawFrame(ts);
  });
})();
