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

(defun exec-cmp(vm_name src1 src2)
    (let ((v1 (get-src vm_name src1))
        (v2 (get-src vm_name src2)))
        (reset-flags vm_name)
        (cond
            ((< v1 v2) (set-flag vm_name :DPP 1))
            ((= v1 v2) (set-flag vm_name :DE 1))
            (t (set-flag vm_name :DPG 1))
        )
    )
)

;;la cible d'un saut est une adresse (entier) ou un registre (JMP R0, JSR R0)
(defun exec-jmp(vm_name adr)
    (set-reg vm_name :PC
        (if (member adr *registers*)
            (get-reg vm_name adr)
            adr
        )
    )
)

(defun exec-jl(vm_name adr)
    (if (= (get-flag vm_name :DPP) 1)
        (exec-jmp vm_name adr)
    )
)

(defun exec-jeq(vm_name adr)
    (if (= (get-flag vm_name :DE) 1)
        (exec-jmp vm_name adr)
    )
)

(defun exec-jg(vm_name adr)
    (if (= (get-flag vm_name :DPG) 1)
        (exec-jmp vm_name adr)
    )
)

(defun exec-jle(vm_name adr)
    (if (or (= (get-flag vm_name :DPP) 1)
            (= (get-flag vm_name :DE) 1))
        (exec-jmp vm_name adr)
    )
)

(defun exec-jge(vm_name adr)
    (if (or (= (get-flag vm_name :DE) 1)
            (= (get-flag vm_name :DPG) 1))
        (exec-jmp vm_name adr)
    )
)

(defun exec-jne(vm_name adr)
    (if (or (= (get-flag vm_name :DPP) 1)
            (= (get-flag vm_name :DPG) 1))
        (exec-jmp vm_name adr)
    )
)

(defun exec-jsr(vm_name adr)
    (stack-push vm_name (get-reg vm_name :PC))
    (exec-jmp vm_name adr)
)

(defun exec-rtn(vm_name)
    (set-reg vm_name :PC (stack-pop vm_name))
)

(defun exec-nop(vm_name)
    (declare (ignore vm_name))
    nil
)

(defun exec-halt(vm_name)
    (setf (get vm_name :exitVM) 1)
)