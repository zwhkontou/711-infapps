;;; Εντολή EMV: αριθμεί τις κορυφές κλειστής LWPOLYLINE και υπολογίζει εμβαδό και περίμετρο.
;;; Εκτέλεση: πληκτρολογήστε EMV και Enter και επιλέξτε κλειστή LWPOLYLINE.
;;; Διαβάζει τις κορυφές από το σχέδιο, τις αριθμεί και εμφανίζει τα αποτελέσματα.
(defun c:EMV ( / selection entity data flags vertices item n i j p q area-sum perimeter area label-point label-entity)
  ;; Ζητάει την επιλογή της πολυγραμμής.
  (setq selection (entsel "\nΕπιλέξτε κλειστή LWPOLYLINE: "))
  (if selection
    (progn
      ;; Διαβάζει τα δεδομένα του επιλεγμένου αντικειμένου.
      (setq entity (car selection))
      (setq data (entget entity))
      ;; Ελέγχει ότι το επιλεγμένο αντικείμενο είναι LWPOLYLINE.
      (if (= (cdr (assoc 0 data)) "LWPOLYLINE")
        (progn
          ;; Παίρνει τη σημαία και ελέγχει αν έχει οριστεί η κλειστή πολυγραμμή.
          (setq flags (cdr (assoc 70 data)))
          (if (and flags (= 1 (logand flags 1)))
            (progn
              ;; Συλλέγει όλα τα ζεύγη κορυφών με κωδικό 10.
              (setq vertices nil)
              (foreach item data
                (if (= (car item) 10)
                  (setq vertices (cons (cdr item) vertices))
                )
              )
              ;; Επαναφέρει τις κορυφές στη σειρά του σχεδίου.
              (setq vertices (reverse vertices))
              (setq n (length vertices))
              ;; Απαιτεί τουλάχιστον τρεις κορυφές για κλειστό γεωτεμάχιο.
              (if (>= n 3)
                (progn
                  ;; Αρχικοποιεί το διπλάσιο εμβαδό Gauss και την περίμετρο.
                  (setq i 0)
                  (setq area-sum 0.0)
                  (setq perimeter 0.0)
                  ;; Προσθέτει κάθε πλευρά, μαζί με την πλευρά από τελευταία σε πρώτη.
                  (repeat n
                    (setq j (rem (1+ i) n))
                    (setq p (nth i vertices))
                    (setq q (nth j vertices))
                    (setq area-sum
                      (+ area-sum
                        (- (* (car p) (cadr q))
                           (* (car q) (cadr p))
                        )
                      )
                    )
                    (setq perimeter (+ perimeter (distance p q)))
                    (setq i (1+ i))
                  )
                  ;; Υπολογίζει το εμβαδό ως το μισό της απόλυτης τιμής του αθροίσματος Gauss.
                  (setq area (/ (abs area-sum) 2.0))
                  ;; Επαναρχικοποιεί τον δείκτη για την αρίθμηση των κορυφών.
                  (setq i 0)
                  ;; Τοποθετεί αριθμό δίπλα σε κάθε κορυφή με ύψος κειμένου 1.5.
                  (repeat n
                    (setq p (nth i vertices))
                    (setq label-point (polar p 0.0 1.5))
                    (setq label-entity
                      (entmake
                        (list
                          '(0 . "TEXT")
                          (cons 8 (getvar "CLAYER"))
                          (cons 7 (getvar "TEXTSTYLE"))
                          (cons 10 label-point)
                          '(40 . 1.5)
                          (cons 1 (itoa (1+ i)))
                          '(50 . 0.0)
                          '(72 . 0)
                          '(73 . 0)
                        )
                      )
                    )
                    ;; Εμφανίζει σφάλμα αν δεν δημιουργήθηκε η ετικέτα της κορυφής.
                    (if (not label-entity)
                      (princ
                        (strcat
                          "\nΣφάλμα: δεν δημιουργήθηκε αριθμός για την κορυφή "
                          (itoa (1+ i)) "."
                        )
                      )
                    )
                    (setq i (1+ i))
                  )
                  ;; Εμφανίζει πλήθος κορυφών, περίμετρο και εμβαδό με δύο δεκαδικά.
                  (princ
                    (strcat
                      "\nΚορυφές: " (itoa n)
                      ", Περίμετρος = " (rtos perimeter 2 2) " m"
                      ", Ε = " (rtos area 2 2) " m2"
                    )
                  )
                )
                (princ "\nΗ LWPOLYLINE πρέπει να έχει τουλάχιστον τρεις κορυφές.")
              )
            )
            (princ "\nΗ επιλεγμένη LWPOLYLINE δεν είναι κλειστή.")
          )
        )
        (princ "\nΤο επιλεγμένο αντικείμενο δεν είναι LWPOLYLINE.")
      )
    )
    (princ "\nΔεν επιλέχθηκε αντικείμενο.")
  )
  ;; Αποτρέπει την εμφάνιση nil στη γραμμή εντολών.
  (princ)
)
