(function () {
  "use strict";

  document.addEventListener("DOMContentLoaded", function () {
    document.querySelectorAll("a[data-external-url]").forEach(function (link) {
      link.setAttribute("rel", "noopener noreferrer");
      link.setAttribute("target", "_blank");

      link.addEventListener("click", function (event) {
        var url = link.getAttribute("data-external-url") || link.getAttribute("href");
        if (!url) return;
        try {
          var opened = window.open(url, "_blank", "noopener,noreferrer");
          if (!opened) window.location.href = url;
          event.preventDefault();
        } catch (error) {
          window.location.href = url;
          event.preventDefault();
        }
      });
    });
  });
})();
