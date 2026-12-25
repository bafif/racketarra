#lang racket/base

(require rackunit
         racket/draw
         "../src/include/COLORS.rkt")

(check-equal? (contrast-ratio (make-color 0 0 0) (make-color 255 255 255)) 21.0)
(check-exn exn:fail:contract? (lambda () (get-theme 'sepia)))

(for ([name '(light dark print)])
  (define t (get-theme name))
  (test-case (format "everything written in the ~a theme can be read" name)
    (for ([role ROLES])
      (check >= (contrast-ratio (role-color t role) (role-text-color t role)) 4.5 (format "~a dot" role))
      (check >= (contrast-ratio (role-map-color t role) (role-glow t role)) 4.5 (format "~a map dot" role))
      (check >= (contrast-ratio (role-ink t role) (theme-background t)) 3.0 (format "~a ink" role))
      (check >= (contrast-ratio (role-ink t role) (theme-panel t)) 3.0 (format "~a ink on a panel" role)))
    (for ([background (list (theme-background t) (theme-panel t) (theme-field t))])
      (for ([text (list (theme-foreground t) (theme-secondary t) (theme-accent t) (theme-danger t))])
        (check >= (contrast-ratio text background) 4.5)))
    (check >= (contrast-ratio (theme-accent t) (theme-accent-text t)) 4.5)
    (check >= (contrast-ratio (theme-capo t) (theme-capo-text t)) 4.5))
  (test-case (format "dots stand out over the ~a wood, and more than those of the map" name)
    (for ([role ROLES])
      (define strong (contrast-ratio (role-color t role) (theme-neck t)))
      (define faint (contrast-ratio (role-map-color t role) (theme-neck t)))
      (check > strong 2.1)
      (check > strong (* 1.4 faint)))))

(test-case "a role nobody knows is painted as a foreign note"
  (define t (get-theme 'light))
  (check-equal? (role-color t #f) (role-color t 'foreign)))
