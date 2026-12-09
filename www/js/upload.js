(function () {
  "use strict";

  // 1. Seret dan lepas file ke area unggah
  function pasangSeretLepas() {
    var zona = document.querySelector(".dash-upload-zone");
    var input = document.getElementById("file_data");
    if (!zona || !input) { return; }

    ["dragenter", "dragover"].forEach(function (nama) {
      zona.addEventListener(nama, function (e) {
        e.preventDefault();
        zona.classList.add("aktif");
      });
    });

    ["dragleave", "dragend"].forEach(function (nama) {
      zona.addEventListener(nama, function () {
        zona.classList.remove("aktif");
      });
    });

    zona.addEventListener("drop", function (e) {
      e.preventDefault();
      zona.classList.remove("aktif");
      var berkas = e.dataTransfer && e.dataTransfer.files;
      if (!berkas || berkas.length === 0) { return; }
      input.files = berkas;
      input.dispatchEvent(new Event("change", { bubbles: true }));
    });

    // Cegah browser membuka file bila dilepas di luar area unggah
    ["dragover", "drop"].forEach(function (nama) {
      window.addEventListener(nama, function (e) {
        var sasaran = e.target && e.target.closest
          ? e.target.closest(".dash-upload-zone")
          : null;
        if (!sasaran) { e.preventDefault(); }
      });
    });
  }

  // 2. Tombol hapus pada daftar file
  document.addEventListener("click", function (e) {
    var tombol = e.target && e.target.closest
      ? e.target.closest(".dash-file-hapus")
      : null;
    if (!tombol || !window.Shiny) { return; }

    var input = document.getElementById("file_data");
    if (input) { input.value = ""; }

    window.Shiny.setInputValue(
      "hapus_berkas",
      tombol.getAttribute("data-nama"),
      { priority: "event" }
    );
  });

  // 3. Kosongkan pilihan file agar file yang sama bisa dipilih lagi
  if (window.Shiny && window.Shiny.addCustomMessageHandler) {
    window.Shiny.addCustomMessageHandler("reset_unggah", function (id) {
      var el = document.getElementById(id);
      if (el) { el.value = ""; }
    });
  }

  // 4. Kunci / buka pilihan tahun (dikirim dari server)
  if (window.Shiny && window.Shiny.addCustomMessageHandler) {
    window.Shiny.addCustomMessageHandler("kunci_tahun", function (kunci) {
      // Semua filter terkunci sampai ada data
      ["tahun_global", "tahun_dash", "dashboard-kategori", "dashboard-bulan"]
        .forEach(function (id) {
          var el = document.getElementById(id);
          if (el) { el.disabled = kunci; }
        });
    });
  }

  document.addEventListener("DOMContentLoaded", pasangSeretLepas);
})();