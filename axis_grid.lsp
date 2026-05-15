;;; axis_grid.lsp
;;; 根据封闭边界自动生成轴网：
;;; - 以边界中心向东/西/南/北扩散
;;; - 轴距手动输入
;;; - 轴网整体包裹边界，并在边界外额外扩展一格
;;; - 所有南北向轴线长度一致；所有东西向轴线长度一致

(vl-load-com)

(defun ag:is-closed-curve (ename / ed typ flag obj)
  (setq ed  (entget ename)
        typ (cdr (assoc 0 ed)))
  (cond
    ((= typ "LWPOLYLINE")
     (setq flag (cdr (assoc 70 ed)))
     (= 1 (logand 1 flag)))
    ((= typ "POLYLINE")
     (setq flag (cdr (assoc 70 ed)))
     (= 1 (logand 1 flag)))
    ((member typ '("CIRCLE" "ELLIPSE" "SPLINE" "REGION" "HATCH")) T)
    (T
     (if (vlax-method-applicable-p (vlax-ename->vla-object ename) 'getArea)
       T
       nil))))

(defun ag:get-bbox (ename / obj mn mx)
  (setq obj (vlax-ename->vla-object ename))
  (vla-getboundingbox obj 'mn 'mx)
  (list (vlax-safearray->list mn) (vlax-safearray->list mx)))

(defun ag:center2d (mn mx)
  (list (/ (+ (car mn) (car mx)) 2.0)
        (/ (+ (cadr mn) (cadr mx)) 2.0)
        0.0))

(defun ag:line (p1 p2)
  (entmakex
    (list
      '(0 . "LINE")
      (cons 10 p1)
      (cons 11 p2))))

(defun ag:ceil-to-spacing (val sp / q)
  ;; val向上取整到sp的整数倍
  (setq q (fix (/ val sp)))
  (if (< (* q sp) val)
    (setq q (1+ q)))
  (* q sp))


(defun ag:build-positions (c half sp / n i lst)
  ;; 从中心开始，两侧按轴距扩散到 half
  (setq n   (fix (/ half sp))
        i   (- n)
        lst '())
  (while (<= i n)
    (setq lst (cons (+ c (* i sp)) lst)
          i   (1+ i)))
  ;; 确保中心轴存在
  (if (not (vl-some '(lambda (v) (equal v c 1e-8)) lst))
    (setq lst (cons c lst)))
  (vl-sort lst '<))

(defun c:AXISGRID (/ ent sp bb mn mx ctr cx cy w h halfEW halfNS xList yList x y defaultSp)
  (princ "\n=== 自动轴网生成（封闭边界）===")
  (setq ent (car (entsel "\n请选择封闭边界对象: ")))
  (cond
    ((null ent)
     (princ "\n未选择对象，命令结束。"))
    ((not (ag:is-closed-curve ent))
     (princ "\n所选对象不是封闭边界，命令结束。"))
    (T
     (setq defaultSp 8400.0
           sp (getdist (strcat "\n请输入轴距(>0) <" (rtos defaultSp 2 0) ">: ")))
     (if (null sp) (setq sp defaultSp))
     (if (<= sp 0.0)
       (princ "\n轴距无效，命令结束。")
       (progn
         (setq bb  (ag:get-bbox ent)
               mn  (car bb)
               mx  (cadr bb)
               ctr (ag:center2d mn mx)
               cx  (car ctr)
               cy  (cadr ctr)
               w   (- (car mx) (car mn))
               h   (- (cadr mx) (cadr mn)))

         ;; 为确保包裹且在边界外，半长取：半尺寸向上取整到轴距，再外扩1格
         ;; 这里避免整除时多扩一格，防止“外延一格后最后一条线冗余”
         (setq halfEW (+ (ag:ceil-to-spacing (/ w 2.0) sp) sp)
               halfNS (+ (ag:ceil-to-spacing (/ h 2.0) sp) sp))

         (setq xList (ag:build-positions cx halfEW sp)
               yList (ag:build-positions cy halfNS sp))

         ;; 绘制南北向轴线（每条长度一致 = 2*halfNS）
         (foreach x xList
           (ag:line (list x (- cy halfNS) 0.0)
                    (list x (+ cy halfNS) 0.0)))

         ;; 绘制东西向轴线（每条长度一致 = 2*halfEW）
         (foreach y yList
           (ag:line (list (- cx halfEW) y 0.0)
                    (list (+ cx halfEW) y 0.0)))

         (princ
           (strcat
             "\n已生成轴网。中心: ("
             (rtos cx 2 3) ", " (rtos cy 2 3)
             ")，东西总长: " (rtos (* 2.0 halfEW) 2 3)
             "，南北总长: " (rtos (* 2.0 halfNS) 2 3) "."))))))
  (princ))

(princ "\n命令已加载：AXISGRID")
(princ)
