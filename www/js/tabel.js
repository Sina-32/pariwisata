/* ============================================================
   Kotak geser tabel DataTables
   Dipanggil dari initComplete (config.R) untuk setiap tabel.
   Tabel (header + isi) dibungkus satu kotak yang bisa digeser
   ke samping; info dan pagination berada di luar kotak itu.
   Tabel yang memakai scrollX bawaan DT (dashboard) dilewati.
   ============================================================ */
window.kjBungkusTabel = function (node) {
  var $ = window.jQuery;
  if (!$ || !node) return;

  var $t = $(node);
  if ($t.closest('.dt-scroll, .dataTables_scroll').length) return;
  if ($t.parent().hasClass('kj-tabel-scroll')) return;

  $t.wrap('<div class="kj-tabel-scroll"></div>');
};