// Standalone, local observations. No requests to listing websites.
(function () {
  const key = "bcn-watch-v1:" + location.pathname,
    form = $("watchForm"),
    note = $("watchMessage");
  const today = () => new Intl.DateTimeFormat("sv-SE", { timeZone: "Europe/Madrid" }).format(new Date());
  const statuses = Object.fromEntries(Array.from($("status").options, (o) => [o.value, o.text]));
  const priced = (s) => ["indexed", "seen"].includes(s);
  const days = (a, b) => (Date.parse(b) - Date.parse(a)) / 86400000;
  function normalise(row) {
    const { date, id, status, price, area, basis } = row;
    const url = new URL(row.url);
    if (!["https:", "http:"].includes(url.protocol) || url.username || url.password || url.pathname === "/")
      throw Error("Use a public listing URL with a property path.");
    url.search = url.hash = "";
    url.pathname = url.pathname.replace(/\/+$/, "");
    if (
      !/^\d{4}-\d{2}-\d{2}$/.test(date) ||
      !Number.isFinite(Date.parse(date)) ||
      new Date(date).toISOString().slice(0, 10) !== date ||
      date > today()
    )
      throw Error("Check observation date.");
    if (
      !ids.includes(id) ||
      !Object.hasOwn(statuses, status) ||
      !["unknown", "built", "usable"].includes(basis)
    )
      throw Error("Check area and status.");
    if (priced(status) ? !Number.isSafeInteger(price) || price <= 0 : price !== null)
      throw Error("Only advertised and indexed results take a positive whole-euro ask.");
    if (area !== null && (!Number.isFinite(area) || area <= 0)) throw Error("Check floor area.");
    return { url: url.href, date, id, status, price, area, basis };
  }
  let log = [];
  function merge(source) {
    if (!Array.isArray(source)) throw Error("Expected an array of observations.");
    const byDay = new Map();
    for (const r of [...log, ...source]) {
      const entry = normalise(r),
        k = entry.date + " " + entry.url;
      if (byDay.has(k) && JSON.stringify(byDay.get(k)) !== JSON.stringify(entry))
        throw Error("Conflict on " + entry.date + ". Remove the previous observation to correct it.");
      byDay.set(k, entry);
    }
    log = Array.from(byDay.values()).sort((a, b) => a.date.localeCompare(b.date));
  }
  function save() {
    try {
      localStorage.setItem(key, JSON.stringify(log));
      $("saveState").textContent = "Saved in this browser · Export for backup";
    } catch {
      $("saveState").textContent = "Storage unavailable · Export before closing";
    }
    render();
  }
  function priceInput() {
    const p = priced($("status").value);
    $("askPrice").disabled = !p;
    $("askPrice").required = p;
  }
  function fill(r) {
    $("ad").value = r?.url || "";
    $("barri").value = r?.id || selected;
    $("seenOn").value = $("seenOn").max = today();
    $("status").value = "seen";
    $("askPrice").value = r?.price || "";
    $("sqm").value = r?.area || "";
    $("surface").value = r?.basis || "unknown";
    priceInput();
  }
  function el(root, type, txt, cls) {
    const e = document.createElement(type);
    if (cls) e.className = cls;
    if (txt != null) e.textContent = txt;
    root.append(e);
    return e;
  }
  function render() {
    const list = $("watchList");
    list.replaceChildren();
    const groups = new Map();
    for (const entry of log) {
      if (!groups.has(entry.url)) groups.set(entry.url, []);
      groups.get(entry.url).push(entry);
    }
    if (!groups.size)
      el(
        list,
        "p",
        "No observations yet. Paste a URL with the property ID in the path. Query strings and fragments are removed.",
      );
    for (const [url, entries] of groups) {
      const quotes = entries.filter((e) => priced(e.status)),
        first = quotes[0],
        last = quotes.at(-1),
        latest = entries.at(-1);
      const cuts = quotes.filter((e, i) => i > 0 && e.price < quotes[i - 1].price);
      let returns = 0;
      for (let j = 1; j < entries.length; j++)
        if (!priced(entries[j - 1].status) && priced(entries[j].status)) returns++;
      const card = el(list, "article", null, "box watchCard"),
        header = el(card, "div", null, "flex");
      const a = el(
        header,
        "a",
        label(latest.id) + " · " + new URL(url).hostname.replace(/^www\./, "") + " ↗",
      );
      a.href = url;
      a.rel = "noopener noreferrer";
      a.target = "_blank";
      el(header, "span", latest.date + " · " + statuses[latest.status]);
      const facts = el(card, "div", null, "facts");
      function fact(name, value) {
        const cell = el(facts, "div");
        el(cell, "small", name);
        el(cell, "b", value);
      }
      fact("Last recorded ask", last ? eur(last.price) : "—");
      if (last?.area) fact("€/m² · " + last.basis, eur(last.price / last.area));
      fact("Dated asks", quotes.length);
      fact("First to last ask", quotes.length > 1 ? days(first.date, last.date) + " days" : "—");
      fact("Net change", quotes.length > 1 ? pct(100 * (last.price / first.price - 1)) : "—");
      fact("Observed cuts", quotes.length > 1 ? String(cuts.length) : "—");
      if (cuts.length) fact("First cut by", "Day " + days(first.date, cuts[0].date));
      if (returns) fact("Reappearances", returns);
      if (last?.area && last.basis === "built") {
        const t = dates.length - 1,
          sold = get(last.id, "price", t);
        if (sold && get(last.id, "volume", t) >= 30) {
          const difference = pct(100 * (last.price / last.area / sold - 1));
          el(
            card,
            "p",
            "Ask per built m² is " +
              difference +
              " versus " +
              label(last.id) +
              " sales (" +
              eur(sold) +
              "/m², year to " +
              dates[t] +
              "). This comparison ignores condition and other differences between homes.",
            "small",
          );
        }
      } else if (last) {
        el(card, "p", "A confirmed built area is needed for comparison with registered sales.", "small");
      }
      const bottom = el(card, "div", null, "flex");
      const detail = el(bottom, "details");
      el(detail, "summary", "Observations (" + entries.length + ")");
      const timeline = el(detail, "ul");
      for (const obs of entries) {
        const li = el(
          timeline,
          "li",
          obs.date +
            " · " +
            statuses[obs.status] +
            (obs.price ? " · " + eur(obs.price) : "") +
            (obs.area ? " · " + obs.area + " m² (" + obs.basis + ")" : "") +
            " ",
        );
        el(li, "button", "Remove").onclick = () => {
          if (confirm("Remove this observation from your local watchlist?")) {
            log = log.filter((e) => e !== obs);
            save();
            note.textContent = "Observation removed.";
          }
        };
      }
      el(bottom, "button", "Record another check").onclick = () => {
        fill(last || latest);
        form.scrollIntoView();
        $("askPrice").focus();
        $("askPrice").select();
      };
    }
  }
  for (const i of [...ids].sort((a, b) => label(a).localeCompare(label(b), "ca")))
    $("barri").add(option(i, label(i)));
  $("status").onchange = priceInput;
  form.onreset = (e) => {
    e.preventDefault();
    fill();
  };
  form.onsubmit = (e) => {
    e.preventDefault();
    const status = $("status").value;
    try {
      const before = log.length;
      merge([
        {
          url: $("ad").value,
          date: $("seenOn").value,
          id: +$("barri").value,
          status,
          price: priced(status) ? +$("askPrice").value : null,
          area: $("sqm").value ? +$("sqm").value : null,
          basis: $("surface").value,
        },
      ]);
      save();
      fill();
      note.textContent = before === log.length ? "Already recorded." : "Observation saved.";
    } catch (error) {
      note.textContent = error.message;
    }
  };
  $("importLog").onchange = async (e) => {
    try {
      const file = e.target.files[0];
      if (!file) return;
      const records = JSON.parse(await file.text());
      const before = log.length;
      merge(records);
      save();
      note.textContent = "Added " + (log.length - before) + " observations.";
    } catch (error) {
      note.textContent = error.message;
    } finally {
      e.target.value = "";
    }
  };
  $("exportLog").onclick = () => {
    const a = document.createElement("a");
    a.href = URL.createObjectURL(new Blob([JSON.stringify(log, null, 2)], { type: "application/json" }));
    a.download = "Barcelona-watchlist-" + today() + ".json";
    a.click();
    setTimeout(() => URL.revokeObjectURL(a.href), 1000);
  };
  fill();
  let stored;
  try {
    stored = localStorage.getItem(key);
    $("saveState").textContent = "Local to this browser · Export for backup";
  } catch {
    $("saveState").textContent = "Storage unavailable · Export before closing";
  }
  try {
    merge(stored === null || stored === undefined ? data.seed : JSON.parse(stored));
  } catch (error) {
    note.textContent = "Could not load watchlist. " + error.message;
  }
  render();
})();
