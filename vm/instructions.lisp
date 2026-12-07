;;une fonction par instruction (exec-move, exec-push…)

;; lire la valeur d'une source 
(defun get-src(vm_name src)
    (cond
        ((and (consp src) (eq (first src) :CONST))
            (second src))
        ((member src *registers*)
            (get-reg vm_name src))
        (t
            (error "source ~s invalide" src))
    )
)

(defun exec-move(vm_name src dest)
    (set-reg vm_name dest (get-src vm_name src))
)

(defun get-adr(vm_name adr)
    (cond
        ((integerp adr)
            adr)
        ((and (consp adr) (eq(first adr) :IND))
            (+ (second adr) (get-reg vm_name (third adr))))
        (t
            (error "adresse ~s invalide" adr)
        )
    )
)

(defun exec-load(vm_name adr reg)
    (set-reg vm_name reg (mem-get vm_name (get-adr vm_name adr)))
)

(defun exec-store(vm_name reg adr)
    (mem-set vm_name (get-adr vm_name adr) (get-reg vm_name reg))    
)

(defun exec-add(vm_name src dest)
    (set-reg vm_name dest (+ (get-reg vm_name dest) (get-src vm_name src)))
)

(defun exec-sub(vm_name src dest)
    (set-reg vm_name dest (- (get-reg vm_name dest) (get-src vm_name src)))
)

(defun exec-mult(vm_name src dest)
    (set-reg vm_name dest (* (get-reg vm_name dest) (get-src vm_name src)))
)

(defun exec-div(vm_name src dest)
    (let ((v (get-src vm_name src)))
        (if (= v 0)
            (error "division par zero")
        )
        (set-reg vm_name dest (truncate (get-reg vm_name dest) v))
    )
)

(defun exec-incr(vm_name dest)
    (set-reg vm_name dest (+ (get-reg vm_name dest) 1))
)

(defun exec-decr(vm_name dest)
    (set-reg vm_name dest (- (get-reg vm_name dest) 1))
)

(defun exec-push(vm_name src)
    (stack-push vm_name (get-src vm_name src))
)

(defun exec-pop(vm_name dest)
    (set-reg vm_name dest (stack-pop vm_name))
)