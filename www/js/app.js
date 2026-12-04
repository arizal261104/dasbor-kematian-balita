// Navigasi, kartu yang bisa dipilih, bagian terlipat, dan panel panduan
(function () {
  "use strict";
  // daftar halaman diambil dari tombol sidebar, jadi cukup diatur di ui.R
  function adaHalaman(h) { return !!document.querySelector('.navi-item[data-goto="' + h + '"]'); }

  function kirim(nama, nilai) {
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(nama, nilai, { priority: "event" });
  }

  function aktifkan(halaman) {
    if (!adaHalaman(halaman)) halaman = "home";
    document.querySelectorAll(".navi-item").forEach(function (el) {
      var aktif = el.getAttribute("data-goto") === halaman;
      el.classList.toggle("is-active", aktif);
      if (aktif) el.setAttribute("aria-current", "page"); else el.removeAttribute("aria-current");
    });
    kirim("nav", halaman);
    window.scrollTo({ top: 0 });
    try { history.replaceState(null, "", "#" + halaman); } catch (e) {}
    // plotly menghitung ulang lebar setelah tab tampil
    setTimeout(function () { window.dispatchEvent(new Event("resize")); }, 60);
  }

  function panduan(buka) {
    var p = document.querySelector(".panduan");
    if (!p) return;
    var terbuka = (buka === undefined) ? !p.classList.contains("is-open") : buka;
    p.classList.toggle("is-open", terbuka);
    p.setAttribute("aria-hidden", terbuka ? "false" : "true");
    if (terbuka) { var t = p.querySelector(".tutup"); if (t) t.focus(); }
    else { var g = document.querySelector(".gelembung"); if (g) g.focus(); }
  }

  document.addEventListener("click", function (e) {
    var ke = e.target.closest("[data-goto]");
    if (ke && ke.getAttribute("data-goto")) { e.preventDefault(); aktifkan(ke.getAttribute("data-goto")); return; }

    var pilih = e.target.closest("[data-pilih]");
    if (pilih) {
      var grup = pilih.parentElement;
      grup.querySelectorAll("[data-pilih]").forEach(function (el) { el.classList.toggle("is-pilih", el === pilih); });
      kirim(pilih.getAttribute("data-input"), pilih.getAttribute("data-pilih"));
      return;
    }

    var tombol = e.target.closest("[data-panduan]");
    if (tombol) { panduan(tombol.getAttribute("data-panduan") === "tutup" ? false : undefined); return; }

    var p = document.querySelector(".panduan.is-open");
    if (p && !p.contains(e.target)) panduan(false);
  });

  document.addEventListener("keydown", function (e) {
    if (e.key === "Escape") panduan(false);
  });

  // grafik di dalam <details> digambar saat tertutup (lebar 0): hitung ulang lebarnya ketika dibuka
  document.addEventListener("toggle", function (e) {
    if (e.target.tagName === "DETAILS" && e.target.open) window.dispatchEvent(new Event("resize"));
  }, true);

  $(document).on("shiny:connected", function () {
    aktifkan(location.hash.replace("#", "") || "home");
  });
})();
