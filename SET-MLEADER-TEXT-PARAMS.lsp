;;; ============================================================
;;; SET-MLEADER-TEXT-PARAMS.lsp   —   версия 3.0
;;; Пакетное изменение параметров текста выносок MULTILEADER.
;;; Диалог с флажками: применяется только отмеченное.
;;; Команда: SMLTP
;;; AutoCAD 2007+ (ActiveX / Visual LISP)
;;; ============================================================

(vl-load-com)
(setq *SMLTP-VERSION* "5.0")

;;; ── Удалить ВСЕ вхождения кода (\W или \C) во всей строке ────
(defun smltp-strip-all (s code / pos semi)
  (while (setq pos (vl-string-search code s))
    (setq semi (vl-string-search ";" (substr s (1+ pos))))
    (if semi
      (setq s (strcat (substr s 1 pos) (substr s (+ pos semi 2))))
      (setq s (substr s 1 pos))))   ; нет ";" — режем до конца (защита от зацикливания)
  s)

;;; ── Вернуть ПОСЛЕДНИЙ токен кода целиком, напр. "\W0.8;" ─────
(defun smltp-last-token (s code / pos semi found start sub)
  (setq found nil start 0)
  (while (setq pos (vl-string-search code (substr s (1+ start))))
    (setq pos  (+ start pos)
          sub  (substr s (1+ pos))
          semi (vl-string-search ";" sub))
    (if semi
      (setq found (substr s (1+ pos) (1+ semi))
            start (1+ pos))
      (setq start (1+ pos))))
  found)

;;; ── Применить ширину/цвет через TextString (коды MTEXT) ─────
;;; set-x/set-c — флаги «менять ли»; x-val число; aci 1..255
;;; Неотмеченные параметры сохраняются (берётся последний токен).
(defun smltp-apply-format (obj set-x x-val set-c aci / cur clean wtok ctok)
  (setq cur (vla-get-TextString obj))
  (if (null cur) (setq cur ""))

  ;; Определяем итоговые токены
  (if set-x
    (setq wtok (strcat "\\W" (rtos x-val 2 4) ";"))
    (setq wtok (smltp-last-token cur "\\W")))

  (if set-c
    (if (and (> aci 0) (< aci 256))
      (setq ctok (strcat "\\C" (itoa aci) ";"))
      (setq ctok nil))                       ; 256/0 — без кода (наследование)
    (setq ctok (smltp-last-token cur "\\C")))

  ;; Чистим все старые коды и собираем заново
  (setq clean (smltp-strip-all (smltp-strip-all cur "\\W") "\\C"))
  (vla-put-TextString obj
    (strcat (if wtok wtok "") (if ctok ctok "") clean)))

;;; ── Применить к однострочному тексту (TEXT/ATTRIB/ATTDEF) ────
;;; Высота=DXF40, стиль=DXF7, цвет=DXF62, ширина=DXF41 (через entmod).
(defun smltp-apply-sline (ent sh hv ss sv sc cv sx xv / ed)
  (setq ed (entget ent))
  (if (and sh (assoc 40 ed))
    (setq ed (subst (cons 40 hv) (assoc 40 ed) ed)))
  (if (and ss (assoc 7 ed))
    (setq ed (subst (cons 7 sv) (assoc 7 ed) ed)))
  (if sc
    (if (assoc 62 ed)
      (setq ed (subst (cons 62 cv) (assoc 62 ed) ed))
      (setq ed (append ed (list (cons 62 cv))))))
  (if sx
    (if (assoc 41 ed)
      (setq ed (subst (cons 41 xv) (assoc 41 ed) ed))
      (setq ed (append ed (list (cons 41 xv))))))
  (entmod ed)
  (entupd ent))

;;; ── Диспетчер: применить параметры к одному объекту ─────────
(defun smltp-apply-one (ent sh hv ss sv sc cv sx xv / typ obj sub styp)
  (setq typ (cdr (assoc 0 (entget ent))))
  (cond

    ;; ── Мультивыноска ──────────────────────────────────────
    ((= typ "MULTILEADER")
     (setq obj (vlax-ename->vla-object ent))
     (if sh (vla-put-TextHeight    obj hv))
     (if ss (vla-put-TextStyleName obj sv))
     (if (or sc sx) (smltp-apply-format obj sx xv sc cv)))

    ;; ── Многострочный текст MTEXT ──────────────────────────
    ((= typ "MTEXT")
     (setq obj (vlax-ename->vla-object ent))
     (if sh (vla-put-Height    obj hv))
     (if ss (vla-put-StyleName obj sv))
     (if (or sc sx) (smltp-apply-format obj sx xv sc cv)))

    ;; ── Однострочный текст и определение атрибута ──────────
    ((or (= typ "TEXT") (= typ "ATTDEF") (= typ "ATTRIB"))
     (smltp-apply-sline ent sh hv ss sv sc cv sx xv))

    ;; ── Вставка блока: обрабатываем вложенные атрибуты ─────
    ((= typ "INSERT")
     (setq sub (entnext ent))
     (while (and sub
                 (setq styp (cdr (assoc 0 (entget sub))))
                 (/= styp "SEQEND"))
       (if (= styp "ATTRIB")
         (smltp-apply-sline sub sh hv ss sv sc cv sx xv))
       (setq sub (entnext sub))))
  ))

;;; ── Допустимые типы объектов ────────────────────────────────
(setq *SMLTP-TYPES* '("MULTILEADER" "MTEXT" "TEXT" "ATTDEF" "INSERT"))

;;; ── Фильтр набора: текстовые объекты и блоки с атрибутами ────
(defun smltp-filter (ss / i ent typ result)
  (setq result (ssadd) i 0)
  (if ss
    (while (< i (sslength ss))
      (setq ent (ssname ss i)
            typ (cdr (assoc 0 (entget ent))))
      (if (member typ *SMLTP-TYPES*)
        ;; INSERT берём только если у него есть атрибуты
        (if (= typ "INSERT")
          (if (= (cdr (assoc 66 (entget ent))) 1) (ssadd ent result))
          (ssadd ent result)))
      (setq i (1+ i))))
  (if (> (sslength result) 0) result nil))

;;; ── Список стилей текста в чертеже ──────────────────────────
(defun smltp-text-styles ( / lst e nm)
  (setq lst nil e (tblnext "STYLE" T))
  (while e
    (setq nm (cdr (assoc 2 e)))
    (if (and nm (/= nm ""))
      (setq lst (cons nm lst)))
    (setq e (tblnext "STYLE")))
  (if lst (reverse lst) (list "Standard")))

;;; ── Запись DCL-файла ────────────────────────────────────────
(defun smltp-write-dcl ( / path f)
  (setq path (vl-filename-mktemp "smltp.dcl"))
  (if (and path (setq f (open path "w")))
    (progn
      (write-line "smltp_dlg : dialog {" f)
      (write-line "  label = \"Параметры текста\";" f)
      (write-line "  : boxed_column {" f)
      (write-line "    label = \"Отметьте, что применять:\";" f)
      (write-line "    : row {" f)
      (write-line "      : toggle { key=\"ck_h\"; label=\"Высота текста\"; width=22; }" f)
      (write-line "      : edit_box { key=\"v_h\"; edit_width=12; }" f)
      (write-line "    }" f)
      (write-line "    : row {" f)
      (write-line "      : toggle { key=\"ck_s\"; label=\"Стиль текста\"; width=22; }" f)
      (write-line "      : popup_list { key=\"v_s\"; width=26; }" f)
      (write-line "    }" f)
      (write-line "    : row {" f)
      (write-line "      : toggle { key=\"ck_c\"; label=\"Цвет текста\"; width=22; }" f)
      (write-line "      : button { key=\"btn_c\"; label=\"Выбрать цвет...\"; }" f)
      (write-line "      : text { key=\"lbl_c\"; label=\"(не задан)\"; width=16; }" f)
      (write-line "    }" f)
      (write-line "    : row {" f)
      (write-line "      : toggle { key=\"ck_x\"; label=\"Сжатие (X-scale)\"; width=22; }" f)
      (write-line "      : edit_box { key=\"v_x\"; edit_width=12; }" f)
      (write-line "    }" f)
      (write-line "  }" f)
      (write-line "  spacer;" f)
      (write-line "  ok_cancel;" f)
      (write-line "}" f)
      (close f)
      path)
    nil))

;;; ── Диалог. Возвращает список (sh h ss s sc c sx x) или nil ──
(defun smltp-dialog ( / dcl-path dcl-id res def-idx)
  (setq *smltp-styles* (smltp-text-styles))
  ;; индекс "Standard" в списке (или 0)
  (setq def-idx (vl-position "Standard" *smltp-styles*))
  (if (null def-idx) (setq def-idx 0))

  (setq dcl-path (smltp-write-dcl))
  (if (null dcl-path)
    (progn (prompt "\nНе удалось создать DCL.") (setq res 0))
    (progn
      (setq dcl-id (load_dialog dcl-path))
      (if (or (null dcl-id) (< dcl-id 0))
        (progn (prompt "\nload_dialog не сработал.") (setq res 0))
        (if (not (new_dialog "smltp_dlg" dcl-id))
          (progn (prompt "\nnew_dialog не сработал.") (unload_dialog dcl-id) (setq res 0))
          (progn
            ;; Заполняем выпадающий список стилей
            (start_list "v_s")
            (mapcar 'add_list *smltp-styles*)
            (end_list)

            ;; Значения по умолчанию; флажки выключены
            (set_tile "ck_h" "0") (set_tile "v_h" "2.5")
            (set_tile "ck_s" "0") (set_tile "v_s" (itoa def-idx))
            (set_tile "ck_c" "0")
            (set_tile "ck_x" "0") (set_tile "v_x" "1.0")

            ;; Глобальные переменные сбора
            (setq *smltp-sh* nil *smltp-ss* nil
                  *smltp-sc* nil *smltp-sx* nil
                  *smltp-h* "2.5" *smltp-sidx* def-idx
                  *smltp-c* 1     *smltp-x* "1.0")

            ;; Кнопка выбора цвета — стандартная палитра AutoCAD
            (action_tile "btn_c"
              (strcat
                "(progn"
                " (setq *smltp-c* (acad_colordlg (if *smltp-c* *smltp-c* 1) nil))"
                " (if *smltp-c*"
                "   (progn"
                "     (set_tile \"lbl_c\" (strcat \"ACI \" (itoa *smltp-c*)))"
                "     (set_tile \"ck_c\" \"1\"))))"))

            ;; OK
            (action_tile "accept"
              (strcat
                "(progn"
                " (setq *smltp-sh* (= (get_tile \"ck_h\") \"1\"))"
                " (setq *smltp-ss* (= (get_tile \"ck_s\") \"1\"))"
                " (setq *smltp-sc* (= (get_tile \"ck_c\") \"1\"))"
                " (setq *smltp-sx* (= (get_tile \"ck_x\") \"1\"))"
                " (setq *smltp-h* (get_tile \"v_h\"))"
                " (setq *smltp-sidx* (atoi (get_tile \"v_s\")))"
                " (setq *smltp-x* (get_tile \"v_x\"))"
                " (done_dialog 1))"))
            (action_tile "cancel" "(done_dialog 0)")

            (setq res (start_dialog))
            (unload_dialog dcl-id))))))

  (if (= res 1)
    (list *smltp-sh*
          (if (and *smltp-h* (/= *smltp-h* "")) (atof *smltp-h*) 2.5)
          *smltp-ss*
          (nth *smltp-sidx* *smltp-styles*)
          *smltp-sc*
          (if *smltp-c* *smltp-c* 1)
          *smltp-sx*
          (if (and *smltp-x* (/= *smltp-x* "")) (atof *smltp-x*) 1.0))
    nil))

;;; ── Основная команда ────────────────────────────────────────
(defun C:SMLTP ( / ss pre-ss p
                   sh ss-f sc sx h-val s-val c-val x-val
                   i ent obj cnt r *error* old-err)

  ;; Тихий выход: подавляем стандартное "завершить/выйти прервать"
  (setq *error*
    (lambda (msg)
      (if (and msg (not (wcmatch (strcase msg) "*QUIT*,*EXIT*,*ПРЕРВАТЬ*")))
        (prompt (strcat "\nОшибка: " msg)))
      (princ)))

  (prompt (strcat "\n=== SMLTP v" *SMLTP-VERSION* " ==="))

  ;; 1. Выбор
  (setq pre-ss (smltp-filter (ssget "_I" '((-4 . "<OR")(0 . "MULTILEADER")(0 . "MTEXT")(0 . "TEXT")(0 . "ATTDEF")(0 . "INSERT")(-4 . "OR>")))))
  (if pre-ss
    (progn
      (setq ss pre-ss)
      (prompt (strcat "\nПредвыделено мультивыносок: " (itoa (sslength ss)))))
    (progn
      (prompt "\nВыберите текст/мультивыноски/блоки (клик/рамка), затем Enter:")
      (setq ss (smltp-filter (ssget '((-4 . "<OR")(0 . "MULTILEADER")(0 . "MTEXT")(0 . "TEXT")(0 . "ATTDEF")(0 . "INSERT")(-4 . "OR>")))))))

  (if (null ss)
    (progn (prompt "\nМультивыносок не выбрано. Выход.") (princ) (exit)))

  (setq cnt (sslength ss))
  (prompt (strcat "\nВыбрано мультивыносок: " (itoa cnt)))

  ;; 2. Диалог с флажками
  (setq p (smltp-dialog))
  (if (null p) (progn (prompt "\nОтменено.") (princ) (exit)))

  (setq sh    (nth 0 p) h-val (nth 1 p)
        ss-f  (nth 2 p) s-val (nth 3 p)
        sc    (nth 4 p) c-val (nth 5 p)
        sx    (nth 6 p) x-val (nth 7 p))

  (prompt (strcat "\nПрименяю:"
    (if sh   (strcat " H=" (rtos h-val 2 2)) "")
    (if ss-f (strcat " Style=" s-val) "")
    (if sc   (strcat " Color=" (itoa c-val)) "")
    (if sx   (strcat " Xscale=" (rtos x-val 2 2)) "")))
  (if (not (or sh ss-f sc sx))
    (progn (prompt "\nНичего не отмечено. Выход.") (princ) (exit)))

  ;; 3. Применение — диспетчер по типу объекта
  (setq i 0)
  (while (< i cnt)
    (setq ent (ssname ss i))
    (setq r (vl-catch-all-apply 'smltp-apply-one
              (list ent sh h-val ss-f s-val sc c-val sx x-val)))
    (if (vl-catch-all-error-p r)
      (prompt (strcat "\n[" (itoa i) "] ОШИБКА: "
                      (vl-catch-all-error-message r))))
    (setq i (1+ i)))

  (command "_.REGEN")
  (prompt (strcat "\nГотово. Обработано: " (itoa cnt) " шт."))
  (princ))

(prompt (strcat "\nSMLTP v" *SMLTP-VERSION* " загружена. Введите SMLTP."))
(princ)
