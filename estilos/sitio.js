// Buscador de productos y etiquetas de las gráficas
(function () {
  var datos = document.getElementById("datos");
  if (datos) {
    var P = JSON.parse(datos.textContent), N = 20, ver = N, $ = function (i) { return document.getElementById(i); };
    var plano = function (s) { return s.normalize("NFD").replace(/[\u0300-\u036f]/g, "").toLowerCase(); };
    P.forEach(function (p) { p.k = plano([p.titulo, p.autores, p.medio].join(" ")); });
    var el = function (t, c, x) { var e = document.createElement(t); if (c) e.className = c; if (x) e.textContent = x; return e; };
    var pintar = function () {
      var q = plano($("q").value.trim()).split(/\s+/), t = $("tipo").value, a = $("anio").value;
      var r = P.filter(function (p) { return (!t || p.tipo === t) && (!a || p.anio === a) && q.every(function (w) { return p.k.indexOf(w) >= 0; }); });
      $("conteo").textContent = r.length === 0 ? "No hay productos con esos filtros. Prueba con otra palabra o quita un filtro."
        : r.length === 1 ? "1 producto" : r.length.toLocaleString("es-CO") + " productos";
      $("lista").replaceChildren.apply($("lista"), r.slice(0, ver).map(function (p) {
        var li = el("li"), d = el("div"); li.append(el("span", "anio", p.anio || "s. f."), d);
        d.append(el("p", "tit", p.titulo), el("p", "meta", p.tipo + (p.medio ? " · " + p.medio : "")));
        if (p.autores) d.append(el("p", "aut", p.autores));
        if (p.doi) { var l = el("a", "doi", "Ver publicación"); l.href = "https://doi.org/" + p.doi; d.append(l); }
        return li;
      }));
      $("mas").hidden = r.length <= ver;
    };
    var filtrar = function () { ver = N; pintar(); };
    $("q").addEventListener("input", filtrar); $("tipo").addEventListener("change", filtrar); $("anio").addEventListener("change", filtrar);
    $("buscar").addEventListener("submit", function (e) { e.preventDefault(); });
    $("mas").addEventListener("click", function () { ver += N; pintar(); });
    document.querySelectorAll("[data-tipo]").forEach(function (a) {
      a.addEventListener("click", function (e) { e.preventDefault(); $("tipo").value = a.dataset.tipo; filtrar(); $("buscar").scrollIntoView(); });
    });
    var ini = new URLSearchParams(location.search).get("tipo"); if (ini) $("tipo").value = ini;
    if ($("tipo").selectedIndex < 0) $("tipo").value = "";
    pintar();
    if (ini) $("buscar").scrollIntoView();
  }
  var cols = document.querySelectorAll(".graficas .col");
  if (cols.length) {
    var g = document.createElement("div"); g.className = "globo"; g.hidden = true; document.body.append(g);
    cols.forEach(function (c) {
      var on = function () { var r = c.getBoundingClientRect(); g.textContent = c.dataset.t; g.hidden = false; g.style.left = r.left + r.width / 2 + scrollX + "px"; g.style.top = r.top + scrollY - 6 + "px"; };
      var off = function () { g.hidden = true; };
      c.addEventListener("pointerenter", on); c.addEventListener("focus", on); c.addEventListener("pointerleave", off); c.addEventListener("blur", off);
    });
  }
})();
