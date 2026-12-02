"use strict";

const sampleSource = `* Validate incoming quantity before forwarding.
DATA gv_total TYPE i.
DATA gv_status TYPE string.
FORM calculate USING iv_base TYPE i CHANGING cv_total TYPE i.
  cv_total = iv_base + 1.
  IF cv_total > 10.
    gv_status = 'HIGH'. " alert route
  ELSE.
    gv_status = 'NORMAL'.
  ENDIF.
ENDFORM.
START-OF-SELECTION.
PERFORM calculate USING 9 CHANGING gv_total.
WRITE: / gv_status, gv_total.`;

window.addEventListener("load", () => {
  document.getElementById("inputText").value = sampleSource;
  window.AbapViewerRuntime.api.parseFromTextarea("field-console.abap");
}, { once: true });
