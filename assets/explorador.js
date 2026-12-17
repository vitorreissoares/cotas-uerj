// =================================================================
// Explorador por centro setorial, unidade acadêmica e curso
// -----------------------------------------------------------------
// Cada bloco <div class="explorador"> traz seus dados em um
// <script type="application/json">. O gráfico (Plotly) e os
// quadrinhos de resumo são redesenhados a cada seleção.
// =================================================================
(function () {
  var fmtInt = new Intl.NumberFormat("pt-BR", { maximumFractionDigits: 0 });
  var fmtPct = new Intl.NumberFormat("pt-BR", { maximumFractionDigits: 1, minimumFractionDigits: 1 });

  function soma(vetores, i) {
    var t = 0;
    vetores.forEach(function (v) { t += v[i] || 0; });
    return t;
  }

  function opcao(valor, texto) {
    var o = document.createElement("option");
    o.value = valor;
    o.textContent = texto;
    return o;
  }

  function quadro(titulo, valorHtml, detalhe, classe) {
    return '<div class="resumo-quadro ' + (classe || "") + '">' +
      '<div class="resumo-titulo">' + titulo + "</div>" +
      '<div class="resumo-valor">' + valorHtml + "</div>" +
      '<div class="resumo-detalhe">' + detalhe + "</div></div>";
  }

  var fmtMedia = new Intl.NumberFormat("pt-BR", { maximumFractionDigits: 1 });

  // Compara o ano de referência com o ano `anoIni` (quando anoIni = anoFim)
  // ou com a MÉDIA anual do período anoIni–anoFim.
  function variacao(cfg, serie, anoIni, anoFim, titulo) {
    var iRef = cfg.anos.indexOf(cfg.ano_ref);
    var iIni = cfg.anos.indexOf(anoIni), iFim = cfg.anos.indexOf(anoFim);
    if (iIni < 0 || iFim < 0) {
      return quadro(titulo, "—", "Sem dados para o período.", "neutro");
    }
    var periodo = serie.slice(iIni, iFim + 1);
    var base = periodo.reduce(function (a, b) { return a + b; }, 0) / periodo.length;
    var ref = serie[iRef];
    var textoBase = anoIni === anoFim
      ? fmtInt.format(base) + " em " + anoIni
      : "média de " + fmtMedia.format(base) + " por ano em " + anoIni + "–" + anoFim;
    var detalhe = textoBase + " → " + fmtInt.format(ref) + " em " + cfg.ano_ref;
    if (base === 0) {
      return quadro(titulo, "—", detalhe + "<br>Sem base para comparar (zero no período).", "neutro");
    }
    var v = (ref - base) / base;
    var seta, classe, palavra;
    if (Math.abs(v) < 0.0005) { seta = "="; classe = "neutro"; palavra = "estável"; }
    else if (v > 0) { seta = "▲"; classe = "sobe"; palavra = "aumento"; }
    else { seta = "▼"; classe = "desce"; palavra = "redução"; }
    var valor = '<span class="seta">' + seta + "</span> " +
      (v > 0 ? "+" : "") + fmtPct.format(v * 100) + "%";
    return quadro(titulo, valor, palavra + " · " + detalhe, classe);
  }

  function desenhar(box, cfg) {
    var nivel = box.querySelector(".exp-nivel").value;
    var entidade = box.querySelector(".exp-entidade").value;
    var dados = cfg.dados[nivel][entidade];
    var anos = cfg.anos;

    // ---- Séries -------------------------------------------------
    var cotas = cfg.modalidades.filter(function (m) { return m !== "Ampla concorrência" && dados[m]; });
    var totalCotas = anos.map(function (_, i) { return soma(cotas.map(function (m) { return dados[m]; }), i); });

    var traces = [];
    function linha(nome, y, cor, largura, tracejado) {
      traces.push({
        x: anos, y: y, name: nome, type: "scatter", mode: "lines+markers",
        line: { color: cor, width: largura, dash: tracejado ? "dash" : "solid" },
        marker: { color: cor, size: largura > 2.5 ? 7 : 6 },
        connectgaps: true,
        hovertemplate: nome + ": %{y:,.0f}<extra></extra>"
      });
    }
    if (dados["Ampla concorrência"]) {
      linha("Ampla concorrência", dados["Ampla concorrência"], cfg.cores["Ampla concorrência"], 3);
    }
    linha("Total de cotistas", totalCotas, cfg.cores["Total de cotistas"], 3);
    cotas.forEach(function (m) {
      if (dados[m].some(function (x) { return x > 0; })) linha(m, dados[m], cfg.cores[m], 2);
    });

    var layout = {
      separators: ",.",
      font: { family: "Inter, system-ui, -apple-system, Segoe UI, Roboto, sans-serif", size: 13, color: "#191919" },
      paper_bgcolor: "rgba(0,0,0,0)", plot_bgcolor: "rgba(0,0,0,0)",
      hovermode: "x unified",
      hoverlabel: { bgcolor: "white", bordercolor: "#d0d0d0" },
      margin: { l: 50, r: 10, t: 10, b: 10 },
      xaxis: { showgrid: false, zeroline: false, linecolor: "#c9c9c9", tickfont: { color: "#666666" },
               fixedrange: true, dtick: 2 },
      yaxis: { title: { text: cfg.rotulo_y, font: { color: "#666666", size: 12 } }, tickformat: ",d",
               gridcolor: "#ececec", zeroline: false, tickfont: { color: "#666666" },
               rangemode: "tozero", fixedrange: true },
      legend: { orientation: "h", x: 0, y: -0.12, yanchor: "top", traceorder: "normal" },
      shapes: [], annotations: []
    };
    if (cfg.andamento_inicio) {
      layout.shapes.push({ type: "rect", xref: "x", yref: "paper",
        x0: cfg.andamento_inicio - 0.5, x1: anos[anos.length - 1] + 0.5, y0: 0, y1: 1,
        fillcolor: "rgba(120,120,120,0.08)", line: { width: 0 }, layer: "below" });
      layout.annotations.push({ x: cfg.andamento_inicio - 0.4, y: 1, xref: "x", yref: "paper",
        text: "Turmas em andamento", showarrow: false, xanchor: "left", yanchor: "top",
        font: { size: 11, color: "#666666" } });
    }
    Plotly.react(box.querySelector(".exp-grafico"), traces, layout,
      { displaylogo: false, responsive: true,
        modeBarButtonsToRemove: ["select2d", "lasso2d", "zoom2d", "pan2d", "zoomIn2d", "zoomOut2d",
          "autoScale2d", "resetScale2d", "hoverClosestCartesian", "hoverCompareCartesian", "toggleSpikelines"] });

    // ---- Quadrinhos de resumo ----------------------------------
    var ref = cfg.ano_ref;
    var html = "";
    html += variacao(cfg, totalCotas, ref - 1, ref - 1, "Ano anterior");
    html += variacao(cfg, totalCotas, ref - 4, ref - 1, "Últimos 4 anos (média)");
    html += variacao(cfg, totalCotas, ref - 10, ref - 1, "Últimos 10 anos (média)");
    html += variacao(cfg, totalCotas, anos[0], ref - 1, "Série completa (média)");
    box.querySelector(".exp-resumo").innerHTML = html;
    box.querySelector(".exp-resumo-titulo").innerHTML =
      "Resumo — <strong>" + cfg.rotulo_resumo + "</strong> em <strong>" +
      box.querySelector(".exp-entidade").selectedOptions[0].textContent + "</strong>, " +
      cfg.texto_ref;
  }

  function preencherEntidades(box, cfg, inicial, filtro) {
    var nivel = box.querySelector(".exp-nivel").value;
    var sel = box.querySelector(".exp-entidade");
    var atual = inicial || sel.value;
    sel.innerHTML = "";
    var nomes = cfg.rotulos[nivel];
    var chaves = Object.keys(cfg.dados[nivel]).filter(function (k) { return !filtro || filtro(k); });
    chaves.sort(function (a, b) {
      return (nomes[a] || a).localeCompare(nomes[b] || b, "pt-BR");
    }).forEach(function (k) { sel.appendChild(opcao(k, nomes[k] || k)); });
    if (atual && chaves.indexOf(atual) >= 0) sel.value = atual;
    box.querySelector(".exp-entidade-rotulo").textContent = cfg.niveis[nivel];
  }

  // ---- Filtro em cascata: centro -> unidade -> curso -------------
  var grupos = {};

  function propagar(box) {
    var cfg = box._cfg, g = grupos[cfg.grupo];
    var nivel = cfg.inicial.nivel;
    var valor = box.querySelector(".exp-entidade").value;
    var texto = box.querySelector(".exp-entidade").selectedOptions[0].textContent;
    var filho = nivel === "centro" ? g.unidade : nivel === "unidade" ? g.curso : null;
    if (!filho) return;
    var fcfg = filho._cfg;
    preencherEntidades(filho, fcfg, null, function (k) {
      return fcfg.pais[k] && fcfg.pais[k][nivel] === valor;
    });
    var aviso = nivel === "centro"
      ? "Mostrando apenas as unidades do centro <strong>" + valor + "</strong>. Para ver outras, mude o centro setorial no bloco acima."
      : "Mostrando apenas os cursos da unidade <strong>" + valor + "</strong> (centro " +
        g.unidade._cfg.pais[valor].centro + "). Para ver outros, mude a unidade ou o centro setorial nos blocos acima.";
    filho.querySelector(".exp-aviso").innerHTML = aviso;
    desenhar(filho, fcfg);
    propagar(filho);
  }

  function iniciar(box) {
    var cfg = JSON.parse(box.querySelector("script[type='application/json']").textContent);
    box._cfg = cfg;
    (grupos[cfg.grupo] = grupos[cfg.grupo] || {})[cfg.inicial.nivel] = box;
    var selNivel = box.querySelector(".exp-nivel");
    Object.keys(cfg.niveis).forEach(function (k) { selNivel.appendChild(opcao(k, cfg.niveis[k])); });
    selNivel.value = cfg.inicial.nivel;
    // Com um único nível, o campo "Ver por" é desnecessário
    if (Object.keys(cfg.niveis).length === 1) selNivel.closest(".exp-campo").style.display = "none";
    preencherEntidades(box, cfg, cfg.inicial.entidade);
    box.querySelector(".exp-entidade").addEventListener("change", function () {
      desenhar(box, cfg);
      propagar(box);
    });
    desenhar(box, cfg);
  }

  function iniciarTodos() {
    document.querySelectorAll(".explorador").forEach(iniciar);
    Object.keys(grupos).forEach(function (k) {
      var g = grupos[k];
      if (g.centro) propagar(g.centro);
      else if (g.unidade) propagar(g.unidade);
    });
  }

  function tentar(n) {
    if (window.Plotly) {
      iniciarTodos();
    } else if (n > 0) {
      setTimeout(function () { tentar(n - 1); }, 100);
    }
  }
  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", function () { tentar(50); });
  } else {
    tentar(50);
  }
})();
