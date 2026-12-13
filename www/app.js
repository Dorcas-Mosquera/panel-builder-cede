/* Panel Builder — interacciones del lado del navegador.
   Un solo escuchador de clics atiende todos los botones con data-accion
   (tarjetas, carrito, chips y pasos), así el servidor no crea cientos de inputs. */
$(function () {

  // 1. Acciones de tarjetas, carrito, chips y stepper
  document.addEventListener('click', function (e) {
    var b = e.target.closest('[data-accion]');
    if (!b || b.disabled || !window.Shiny) return;
    Shiny.setInputValue('accion_var',
      { accion: b.dataset.accion, id: b.dataset.id, t: Date.now() },
      { priority: 'event' });
  });

  // 2. Tarjetas de categoría (paso 4): se marcan en el navegador y se informan al servidor
  function enviarCategorias() {
    var sel = Array.prototype.map.call(
      document.querySelectorAll('.cat-card.activa'), function (x) { return x.dataset.cat; });
    Shiny.setInputValue('categorias', sel);
  }
  document.addEventListener('click', function (e) {
    var c = e.target.closest('.cat-card');
    if (!c) return;
    var activa = c.classList.toggle('activa');
    c.setAttribute('aria-pressed', activa ? 'true' : 'false');
    enviarCategorias();
  });

  // 3. Habilitar / deshabilitar botones desde el servidor
  Shiny.addCustomMessageHandler('habilitar', function (m) {
    var el = document.getElementById(m.id);
    if (!el) return;
    el.disabled = !m.on;
    el.setAttribute('aria-disabled', m.on ? 'false' : 'true');
  });

  // 4. Al cambiar de paso: subir al inicio, recalcular tamaño del mapa y mover el foco al título
  $(document).on('shiny:value', function (e) {
    if (e.name !== 'paso') return;
    setTimeout(function () {
      window.scrollTo({ top: 0 });
      window.dispatchEvent(new Event('resize'));
      var t = document.querySelector('.paso[data-paso="' + e.value + '"] h1, .paso[data-paso="' + e.value + '"] h2');
      if (t) t.focus({ preventScroll: true });
    }, 120);
  });
});
