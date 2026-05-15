(vl-load-com)

;; --- [新增] 登錄檔路徑定義 ---
;; 將設定儲存在 HKEY_CURRENT_USER 下，這不需要管理員權限
(setq *TG_REG_PATH* "HKEY_CURRENT_USER\\Software\\MyLispTools\\AutoTag")

;; --- [修改] 初始化邏輯：優先從登錄檔讀取 ---
(if (not (setq *TG_OFS* (vl-registry-read *TG_REG_PATH* "Offset")))
  (setq *TG_OFS* 1) ; 如果登錄檔沒資料，則預設為 1
  (setq *TG_OFS* (atof *TG_OFS*)) ; 登錄檔讀出的是字串，轉回數字
)

;;; --- 設定指令: TG_SET (加入儲存功能) ---
(defun c:TG_SET (/ val4)
  (princ "\n--- Tag Insert 偏移參數設定 ---")
  (setq val4 (getdist (strcat "\n設定偏移距離 <目前: " (rtos *TG_OFS*) ">: ")))
  (if val4 
    (progn
      (setq *TG_OFS* val4)
      ;; --- [核心修改] 將新數值寫入登錄檔 ---
      (vl-registry-write *TG_REG_PATH* "Offset" (rtos *TG_OFS*))
      (princ (strcat "\n設定已儲存至系統：偏移量 = " (rtos *TG_OFS*)))
    )
    (princ "\n未變更設定。")
  )
  (princ)
)

;; --- 主指令: TG (保持不變) ---
(defun c:TG (/ *error* old_osmode ent1 data1 txt1 pt1 insPt dataDict result final_M00 final_PHNX final_222 newBlk obj vps flipVal subEnt subData tag realInsPt runLoop)
  
  (defun *error* (msg)
    (if old_osmode (setvar "OSMODE" old_osmode))
    (setvar "CMDECHO" 1)
    (if (not (member msg '("Function cancelled" "quit / exit abort")))
      (princ (strcat "\n[停止]: " msg))
    )
    (princ)
  )

  (setq old_osmode (getvar "OSMODE"))
  (setvar "CMDECHO" 0)
  (setvar "ATTDIA" 0)

  ;; 資料字典
  (setq dataDict '(
    ("HDMI"  "V00"  "HDMI" ""     )
    ("SDI"  "V00"  "BNC" ""     )
    ("BNC"  "V00"  "BNC" ""     )
    ("DP"  "V00"  "HDMI" ""     )
    ("VGA"  "V00"  "VGA" ""     )
    ("RGB"  "V00"  "VGA" ""     )
    ("RS"  "C00"  "PHNX" "22/2"     )
    ("IR"  "C00"  "PHNX" "22/2"     )
    ("REMOTE"  "C00"  "PHNX" "22/2"     )
    ("COM"  "C00"  "PHNX" "22/2"     )
    ("CONTROLL"  "C00"  "PHNX" "22/2"     )
    ("SP" "S00"  "PHNX" "18/2" )
    ("MIC" "M00"  "PHNX" "22/2" )
    ("LINE" "M00"  "PHNX" "22/2" )
    ("AUDIO" "A00"  "PHNX" "22/2" )
    ("XLR" "A00"  "XLR" "22/2" )
    ("RCA" "A00"  "RCA" "22/2" )
    ("USB" "U00"  "USB" "" )
    ("Dante"  "L00"  "RJ-45" "24/8")
    ("POE"  "L00"  "RJ-45" "24/8")
    ("LAN"  "L00"  "RJ-45" "24/8")
    ("LINK"  "L00"  "RJ-45" "24/8")
    ("ETHERNET"  "L00"  "RJ-45" "24/8")
    ("Ethernet"  "L00"  "RJ-45" "24/8")
    ("DTP" "D00"  "RJ-45" "CAT6-SH" )
    ("UTP" "D00"  "RJ-45" "CAT6-SH" )
    ("HDB" "D00"  "RJ-45" "CAT6-SH" )
    ("PAIR" "D00"  "RJ-45" "CAT6-SH" )
  ))

  (princ "\n>>> 進入連續標註模式 (按右鍵或 Enter 退出) <<<")
  
  (setq runLoop t)
  (while runLoop
    (setvar "OSMODE" old_osmode)
    (setq ent1 (nentselp "\n1. 請點選圖塊 A 文字 (按右鍵退出): "))
    
    (if (not ent1)
      (if (= (getvar "ERRNO") 52) 
        (setq runLoop nil)
        (princ "\n[提醒] 沒選到文字，請再試一次。")
      )
      (progn
        (setq data1 (entget (car ent1)))
        (if (member (cdr (assoc 0 data1)) '("TEXT" "MTEXT"))
          (progn
            (setq txt1 (strcase (cdr (assoc 1 data1))))
            (setq pt1 (cadr ent1)) 
            
            (setq result nil)
            (foreach item dataDict
              (if (wcmatch txt1 (strcat "*" (car item) "*")) (setq result item))
            )

            (if result
              (progn
                (setq final_M00  (nth 1 result)
                      final_PHNX (nth 2 result)
                      final_222  (nth 3 result))

                (setvar "OSMODE" 6)
                (setq insPt (getpoint pt1 "\n2. 請點選標註插入點: "))
                
                (if insPt
                  (progn
                    (if (> (car insPt) (car pt1))
                      (setq flipVal 1
                            realInsPt (list (+ (car insPt) *TG_OFS*) (cadr insPt) (caddr insPt)))
                      (setq flipVal 0
                            realInsPt insPt)
                    )

                    (setvar "OSMODE" 0) 
                    (command "_.INSERT" "00-LABEL - PRIME" realInsPt "1" "0" "0")
                    (while (> (getvar "CMDACTIVE") 0) (command "")) 
                    
                    (setq newBlk (entlast))
                    (setq obj (vlax-ename->vla-object newBlk))

                    (setq vps (vlax-safearray->list (vlax-variant-value (vla-GetDynamicBlockProperties obj))))
                    (foreach prop vps
                      (if (= (vla-get-PropertyName prop) "Flip state1")
                        (vla-put-Value prop (vlax-make-variant flipVal 2))
                      )
                    )

                    (setq subEnt (entnext newBlk))
                    (while (and subEnt (= (cdr (assoc 0 (entget subEnt))) "ATTRIB"))
                      (setq subData (entget subEnt))
                      (setq tag (strcase (cdr (assoc 2 subData))))
                      (cond
                        ((wcmatch tag "*M00*") (entmod (subst (cons 1 final_M00) (assoc 1 subData) subData)))
                        ((wcmatch tag "*PHNX*") (entmod (subst (cons 1 final_PHNX) (assoc 1 subData) subData)))
                        ((wcmatch tag "*22/2*") (entmod (subst (cons 1 final_222) (assoc 1 subData) subData)))
                      )
                      (setq subEnt (entnext subEnt))
                    )
                    (vla-update obj)
                  )
                  (princ "\n[取消] 未選取插入點，回到選取文字階段。")
                )
              )
              (princ "\n[錯誤] 文字內容未匹配字典。")
            )
          )
          (princ "\n[錯誤] 您選取的不是文字，請重新點選。")
        )
      )
    )
  )
  
  (setvar "OSMODE" old_osmode)
  (setvar "CMDECHO" 1)
  (princ "\n>>> 連續標註結束 <<<")
  (princ)
)