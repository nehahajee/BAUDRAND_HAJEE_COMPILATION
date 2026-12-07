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

;;accesseurs mémoires
(defparameter *registers* '(:R0 :R1 :R2 :SP :BP :FP :PC))
(defparameter *flags* '(:DPP :DE :DPG))

(defun mem-get(vm_name adr)
    (check-adr vm_name adr)
    (if (null (aref (get vm_name :MEMORY) adr))
        0
        (aref (get vm_name :MEMORY) adr)
    )
)

(defun mem-set(vm_name adr val)
    (check-adr vm_name adr)
    (setf (aref (get vm_name :MEMORY) adr) val)
)

;;accesseurs registres et drapeaux

(defun get-reg(vm_name reg)
    (if (member reg *registers*)
        (get vm_name reg)
        (error "registre ~s inconnu" reg)
    )
)

(defun set-reg(vm_name reg val)
    (if (member reg *registers*)
        (setf(get vm_name reg) val)
        (error "registre ~s inconnu" reg)
    )
)

(defun get-flag(vm_name flag)
    (if (member flag *flags*)
        (get vm_name flag)
        (error "Drapeau ~s inconnu" flag)
    )
)

(defun set-flag(vm_name flag val)
    (cond 
        ((not (member flag *flags*))
            (error "Drapeau ~s inconnu" flag))
        ((not (member val '(0 1)))
            (error "valeur ~s invalide pour le drapeau ~s (0 ou 1)" val flag))
        (t
            (setf (get vm_name flag) val))
    )
)


(defun check-adr(vm_name adr)
    (cond
        ((not (integerp adr))
            (error "adresse ~s invalide : ce n'est pas un entier" adr))
        ((or (< adr 0) (>= adr (array-total-size (get vm_name :MEMORY))))
            (error "accès à l'adresse ~s hors de la memoire" adr))
        )
)

(defun reset-flags(vm_name)
    (set-flag vm_name :DPP 0)
    (set-flag vm_name :DE 0)
    (set-flag vm_name :DPG 0)
)

;;pile montante -> SP pointe sur le dernier élément empilé, pile vide alors SP = BP
;;empiler : SP <- SP + 1, puis M[SP] <-val 
(defun stack-push(vm_name val)
    (let ((nouveau-sp (+ (get-reg vm_name :SP) 1)))
        (if (> nouveau-sp (mem-get vm_name 3))
            (error "debordement de la pile (SP = ~s)" nouveau-sp)
        )
        (set-reg vm_name :SP nouveau-sp)
        (mem-set vm_name nouveau-sp val)
    )
)

;;dépiler: val<- M[SP], puis SP <- SP - 1, et renvoyer val
(defun stack-pop(vm_name)
    (let ((sp (get-reg vm_name :SP)))
        (if (<= sp (get-reg vm_name :BP))
            (error "depilement sur une pile vide")
        )
        (let ((val (mem-get vm_name sp)))
            (set-reg vm_name :SP (- sp 1))
            val
        )
    )
)