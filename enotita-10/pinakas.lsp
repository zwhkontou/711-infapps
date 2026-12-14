;;; Εντολή PINAKAS: εξάγει κορυφές, πλευρές, περίμετρο και εμβαδό σε αρχείο CSV.
;;; Εκτέλεση: πληκτρολογήστε PINAKAS και Enter και επιλέξτε κλειστή LWPOLYLINE.
;;; Ζητάει θέση και όνομα αρχείου και δημιουργεί CSV για άνοιγμα στο ελληνικό Excel.
;;; Οι στήλες χωρίζονται με ; και οι δεκαδικοί αριθμοί χρησιμοποιούν κόμμα.

;;; Αντικαθιστά δεκαδική τελεία με κόμμα, χωρίς Visual LISP.
(defun pinakas:decimal-comma (value / position)
  ;; Ψάχνει τη θέση της δεκαδικής τελείας.
  (setq position 1)
  (while
    (and
      (<= position (strlen value))
      (/= (substr value position 1) ".")
    )
    (setq position (1+ position))
  )
  ;; Αν υπάρχει τελεία, επιστρέφει το ίδιο κείμενο με κόμμα.
  (if (<= position (strlen value))
    (strcat
      (substr value 1 (1- position))
      ","
      (substr value (1+ position))
    )
    value
  )
)

(defun c:PINAKAS ( / selection entity data flags vertices item n file f i j p q d theta g area-sum perimeter area)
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
          ;; Παίρνει τη σημαία κλειστής πολυγραμμής.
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
              ;; Απαιτεί τουλάχιστον τρεις κορυφές για το γεωτεμάχιο.
              (if (>= n 3)
                (progn
                  ;; Ζητάει θέση και προτεινόμενο όνομα για το αρχείο CSV.
                  (setq file (getfiled "Αποθήκευση πίνακα γεωτεμαχίου" "pinakas.csv" "csv" 0))
                  ;; Το Enter/Ακύρωση τερματίζει χωρίς σφάλμα.
                  (if (and file (/= file ""))
                    (progn
                      ;; Ανοίγει το επιλεγμένο αρχείο για εγγραφή.
                      (setq f (open file "w"))
                      (if f
                        (progn
                          ;; Γράφει πρώτα τον πίνακα συντεταγμένων των κορυφών.
                          (write-line "Κορυφή;Χ;Υ" f)
                          (setq i 0)
                          (repeat n
                            (setq p (nth i vertices))
                            (write-line
                              (strcat
                                (itoa (1+ i)) ";"
                                (pinakas:decimal-comma (rtos (car p) 2 2)) ";"
                                (pinakas:decimal-comma (rtos (cadr p) 2 2))
                              )
                              f
                            )
                            (setq i (1+ i))
                          )
                          ;; Αφήνει κενή γραμμή και γράφει την επικεφαλίδα των πλευρών.
                          (write-line "" f)
                          (write-line "Από;Προς;Μήκος (m);G (grad)" f)
                          ;; Αρχικοποιεί άθροισμα Gauss και περίμετρο.
                          (setq i 0)
                          (setq area-sum 0.0)
                          (setq perimeter 0.0)
                          ;; Επεξεργάζεται όλες τις πλευρές, με την τελευταία να κλείνει στον πρώτο κόμβο.
                          (repeat n
                            (setq j (rem (1+ i) n))
                            (setq p (nth i vertices))
                            (setq q (nth j vertices))
                            (setq d (distance p q))
                            ;; Μετατρέπει τη γωνία AutoCAD σε διεύθυνση από τον Βορρά, σε grad.
                            (setq theta (angle p q))
                            (setq g (- 100.0 (/ (* theta 200.0) pi)))
                            (if (< g 0.0)
                              (setq g (+ g 400.0))
                            )
                            ;; Προσθέτει μήκος και όρο Gauss για την πλευρά.
                            (setq perimeter (+ perimeter d))
                            (setq area-sum
                              (+ area-sum
                                (- (* (car p) (cadr q))
                                   (* (car q) (cadr p))
                                )
                              )
                            )
                            ;; Γράφει αριθμούς πλευρών, μήκος και διεύθυνση με ελληνική υποδιαστολή.
                            (write-line
                              (strcat
                                (itoa (1+ i)) ";"
                                (itoa (1+ j)) ";"
                                (pinakas:decimal-comma (rtos d 2 2)) ";"
                                (pinakas:decimal-comma (rtos g 2 4))
                              )
                              f
                            )
                            (setq i (1+ i))
                          )
                          ;; Υπολογίζει το εμβαδό και γράφει τα συνολικά αποτελέσματα.
                          (setq area (/ (abs area-sum) 2.0))
                          (write-line "" f)
                          (write-line
                            (strcat "Περίμετρος;" (pinakas:decimal-comma (rtos perimeter 2 2)))
                            f
                          )
                          (write-line
                            (strcat "Εμβαδό;" (pinakas:decimal-comma (rtos area 2 2)))
                            f
                          )
                          ;; Κλείνει το αρχείο για να αποθηκευτούν όλα τα δεδομένα.
                          (close f)
                          ;; Επιβεβαιώνει τη διαδρομή του αρχείου που γράφτηκε.
                          (princ (strcat "\nΟ πίνακας γράφτηκε στο " file))
                        )
                        (princ "\nΣφάλμα: δεν ήταν δυνατό το άνοιγμα του αρχείου για εγγραφή.")
                      )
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
