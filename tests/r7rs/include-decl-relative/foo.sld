;; Copyright © 2026 Vadym Kochan
;; SPDX-License-Identifier: EUPL-1.2+
(define-library (include-decl-relative foo)
  (include-library-declarations "decl.sld")

  (include "a.scm"))
