// Sets the package name apart in running text: every plain "whippr" outside code, links and headings gets a span
// that extra.css styles.
document.addEventListener("DOMContentLoaded", () => {
  const skip = "code, pre, a, script, style, h1, h2, h3, h4, h5, h6, .whippr-name";
  const root = document.querySelector("main") || document.body;
  const walker = document.createTreeWalker(root, NodeFilter.SHOW_TEXT, {
    acceptNode: (node) =>
      /\bwhippr\b/.test(node.nodeValue) && !node.parentElement.closest(skip)
        ? NodeFilter.FILTER_ACCEPT
        : NodeFilter.FILTER_REJECT,
  });
  const nodes = [];
  while (walker.nextNode()) nodes.push(walker.currentNode);
  for (const node of nodes) {
    const fragment = document.createDocumentFragment();
    node.nodeValue.split(/\b(whippr)\b/).forEach((part, i) => {
      if (i % 2 === 1) {
        const name = document.createElement("span");
        name.className = "whippr-name";
        name.textContent = part;
        fragment.append(name);
      } else if (part) {
        fragment.append(part);
      }
    });
    node.replaceWith(fragment);
  }
});


// Writes the symbols of gas exchange as the papers do, wherever the text has them plain (reference pages, the
// changelog, menus): VO2 becomes V̇O2 with a subscript, VE becomes V̇E, PETCO2 becomes PETCO2 with subscripts. Code is
// left alone. The parts are those of the Exercise Thresholds app.
document.addEventListener("DOMContentLoaded", () => {
  const symbols = {
    VO2max: ["V̇O", "2max"], VO2peak: ["V̇O", "2peak"], VCO2: ["V̇CO", "2"], VO2: ["V̇O", "2"],
    PETCO2: ["P", "ET", "CO", "2"], PETO2: ["P", "ET", "O", "2"], VE: ["V̇", "E"], CO2: ["CO", "2"],
    O2: ["O", "2"], dVO2: ["dV̇O", "2"],
  };
  const pattern = new RegExp(`\\b(${Object.keys(symbols).join("|")})\\b`);
  const skip = "code, pre, script, style, math, textarea, input";
  const walker = document.createTreeWalker(document.body, NodeFilter.SHOW_TEXT, {
    acceptNode: (node) =>
      pattern.test(node.nodeValue) && !node.parentElement.closest(skip)
        ? NodeFilter.FILTER_ACCEPT
        : NodeFilter.FILTER_REJECT,
  });
  const nodes = [];
  while (walker.nextNode()) nodes.push(walker.currentNode);
  for (const node of nodes) {
    const fragment = document.createDocumentFragment();
    node.nodeValue.split(pattern).forEach((part, i) => {
      if (i % 2 === 0) {
        if (part) fragment.append(part);
        return;
      }
      // baseline and subscript parts alternate
      symbols[part].forEach((piece, j) => {
        if (j % 2 === 0) {
          fragment.append(piece);
        } else {
          const sub = document.createElement("sub");
          sub.textContent = piece;
          fragment.append(sub);
        }
      });
    });
    node.replaceWith(fragment);
  }

  // Draws the dot of V̇: the web font has no combining dot above, so the browser would take it from another font.
  // Every V followed by U+0307 becomes a span that extra.css dots.
  const dotted = document.createTreeWalker(document.body, NodeFilter.SHOW_TEXT, {
    acceptNode: (node) =>
      node.nodeValue.includes("V̇") && !node.parentElement.closest(skip)
        ? NodeFilter.FILTER_ACCEPT
        : NodeFilter.FILTER_REJECT,
  });
  const dottedNodes = [];
  while (dotted.nextNode()) dottedNodes.push(dotted.currentNode);
  for (const node of dottedNodes) {
    const fragment = document.createDocumentFragment();
    node.nodeValue.split("V̇").forEach((part, i) => {
      if (i > 0) {
        const v = document.createElement("span");
        v.className = "vdot";
        v.textContent = "V";
        fragment.append(v);
      }
      if (part) fragment.append(part);
    });
    node.replaceWith(fragment);
  }
});
