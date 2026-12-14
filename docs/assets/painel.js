// Seleciona um valor inicial nos filtros do crosstalk, para que os
// gráficos não comecem vazios nem somando todas as categorias.
(function () {
  function aplicar(tentativas) {
    var pendentes = 0;
    document.querySelectorAll(".filtro-painel[data-inicial]").forEach(function (box) {
      if (box.dataset.aplicado) return;
      var sel = box.querySelector("select");
      if (sel && sel.selectize) {
        sel.selectize.setValue(box.dataset.inicial, false);
        box.dataset.aplicado = "1";
      } else {
        pendentes++;
      }
    });
    if (pendentes && tentativas > 0) {
      setTimeout(function () { aplicar(tentativas - 1); }, 150);
    }
  }
  window.addEventListener("load", function () { aplicar(40); });
})();
