;;make-vm, mem-get/mem-set, registres, drapeaux

;;prend un nom et une taille (avec une valeur par défaut, via &optional)
;;zones calculées à partir de la taille, dans les proportions du cours (exemple à 512 cases) :
;;  0 : pointeur nul, 1..20 : système, 21..BP-1 : données/tas,
;;  BP..MAX_STACK : pile, START_CODE..fin : code
;;cases système : 1 taille, 2 BP, 3 MAX_STACK, 4 début du tas libre, 5 fin du tas,
;;  6 START_CODE, 7 LAST_CODE
(defun make-vm(&optional (vm_name 'MY_VM) (memory_size 10000))
    (let* ((bp (floor memory_size 4))
           (start_code (floor (* memory_size 7) 8)))
        (setf (get vm_name :vm_name) vm_name)
        (setf (get vm_name :R0) 0)
        (setf (get vm_name :R1) 0)
        (setf (get vm_name :R2) 0)
        (setf (get vm_name :BP) bp)
        (setf (get vm_name :SP) bp)
        (setf (get vm_name :FP) bp)
        (setf (get vm_name :PC) start_code)
        (setf (get vm_name :DPP) 0)
        (setf (get vm_name :DE) 0)
        (setf (get vm_name :DPG) 0)
        (setf (get vm_name :MEMORY) (make-array memory_size :initial-element nil))
        (setf (get vm_name :exitVM) 0)
        (setf (get vm_name :LABELS) (make-hash-table :test 'equal))
        (mem-set vm_name 1 memory_size)
        (mem-set vm_name 2 bp)
        (mem-set vm_name 3 (- start_code 1))
        (mem-set vm_name 4 21)
        (mem-set vm_name 5 (- bp 1))
        (mem-set vm_name 6 start_code)
        (mem-set vm_name 7 start_code)
    )
    (format t "~%Initialisation de la VM : ~a~%" vm_name)
    vm_name
)

;;accesserus mémoires
;;à faire : tester les adresses négatives, le cas ou adr n est pas un nombre renvoyer une erreur
;;peut etre a modéliser par une methode check-adr car elle est redondante dans les deux fonctions
(defun mem-get(vm_name adr)
    (if (integerp adr)
        (if (>= adr (array-total-size (get vm_name :MEMORY)))
            (error "accès à l'addresse ~s hors de la memoire" adr)
            (if (null (aref (get vm_name :MEMORY) adr))
                0
                (aref (get vm_name :MEMORY) adr)
            )
        )
    )
)

(defun mem-set(vm_name adr val)
    (if (integerp adr)
        (if (>= adr (array-total-size (get vm_name :MEMORY)))
            (error "accès à l'addresse ~s hors de la memoire" adr)
            (setf (aref (get vm_name :MEMORY) adr) val)
        )
    )
)

;;accesseurs registres et drapeaux
;;ajouter des vérifications avec member sur la liste des noms valides
;;pour setflag vérifier que val vaut 0 ou 1
(defun get-reg(vm_name reg)
    (get vm_name reg)
)

(defun set-reg(vm_name reg val)
    (setf(get vm_name reg) val)
)

(defun get-flag(vm_name flag)
    (get vm_name flag)
)

(defun set-flag(vm_name flag val)
    (setf (get vm_name flag) val)
)

(defun check-adr(vm_name adr)
    (cond
        ((not (integerp adr))
            (error "adresse ~s invalide : ce n'est pas un entier" adr))
        ((or (< adr 0) (>= adr (array-total-size (get vm_name :MEMORY))))
            (error "accès à l'adresse ~s hors de la memoire" adr))
        )
)
