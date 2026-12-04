// Navigasi, kartu yang bisa dipilih, dan panel panduan
(function () {
  "use strict";
  var HALAMAN = ["ringkasan", "data", "eksplorasi", "bentuk", "model", "simulator", "perbandingan", "pengaruh", "tentang"];

  function kirim(nama, nilai) {
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(nama, nilai, { priority: "event" });
  }

  function aktifkan(halaman) {
    if (HALAMAN.indexOf(halaman) < 0) halaman = "ringkasan";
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

  // kartu "laporan" berperan sebagai tombol: dukung Enter/Spasi
  document.addEventListener("keydown", function (e) {
    if (e.key === "Escape") panduan(false);
    if ((e.key === "Enter" || e.key === " ") && e.target.matches("[role='button'][data-goto]")) {
      e.preventDefault(); aktifkan(e.target.getAttribute("data-goto"));
    }
  });

  $(document).on("shiny:connected", function () {
    aktifkan(location.hash.replace("#", "") || "ringkasan");
  });
})();
