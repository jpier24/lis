;;; ==========================================================================
;;; App: JLC Urban v1.10
;;; Desarrollador: JLSystems
;;; Empresa: JLCorp
;;; Correo: contacto@jlc.pe | jeanpier.leiva@jlc.pe
;;; Telefono: +51982889251 | +51971877971
;;; ==========================================================================
 
(vl-load-com)

;; Variable global para escala (x2 por defecto)
(if (not *JLC_Scale*) (setq *JLC_Scale* 2.0))

;; Variable global para contador de lotes
(if (not *JLC_LoteCount*) (setq *JLC_LoteCount* 1))

;; Variables globales para opciones de UI (Persistencia)
(if (not *JLC_Opt_Vert*) (setq *JLC_Opt_Vert* "1")) ; 1 = Si
(if (not *JLC_Opt_Ang*)  (setq *JLC_Opt_Ang* "0"))  ; 0 = No
(if (not *JLC_Opt_Table*)(setq *JLC_Opt_Table* "0")); 0 = No
(if (not *JLC_Opt_Multi*)(setq *JLC_Opt_Multi* "1")); 1 = Si
(if (not *JLC_Opt_Close*)(setq *JLC_Opt_Close* "0")); 0 = No

;; Variable global para historial de deshacer
(setq *JLC_UndoStack* nil)

;; Variable global para almacenar datos tecnicos de todos los lotes
(if (not *JLC_LotesData*) (setq *JLC_LotesData* nil))

(defun JLC_LoteReset ()
  (setq *JLC_LoteCount* 1)
  (setq *JLC_UndoStack* nil) ; Limpiar historial para evitar inconsistencias
  (setq *JLC_LotesData* nil) ; Limpiar datos guardados
  (princ "\nContador de lotes reiniciado a 1. Historial y datos limpiados.")
  (princ)
)

(defun JLC_LoteUndo (/ last_action entities count i)
  (if *JLC_UndoStack*
    (progn
      (setq last_action (car *JLC_UndoStack*))
      (setq *JLC_UndoStack* (cdr *JLC_UndoStack*))
      
      ;; Verificar formato del historial (Compatibilidad con versiones anteriores)
      ;; Nuevo formato: (list entidades cantidad)
      (if (and (listp last_action) (listp (car last_action)))
        (progn (setq entities (car last_action)) (setq count (cadr last_action)))
        (progn (setq entities last_action) (setq count 1))
      )

      (foreach ent entities
        (if (entget ent) (entdel ent))
      )
      
      (setq i 0)
      (repeat count
        (setq *JLC_LotesData* (cdr *JLC_LotesData*)) ; Eliminar datos
        (setq i (1+ i))
      )
      (setq *JLC_LoteCount* (max 1 (- *JLC_LoteCount* count)))
      (princ (strcat "\nUltima accion deshecha (" (itoa count) " lotes). Contador regresado a " (itoa *JLC_LoteCount*) "."))
    )
    (princ "\nNo hay acciones recientes para deshacer.")
  )
  (princ)
)

;; ==========================================================================
;; FUNCIONES AUXILIARES DE DIBUJO
;; ==========================================================================

;; Helper: Dibujar Linea (Retorna entidad)
(defun JLC_Ent_Line (p1 p2 layer)
  (entmake (list '(0 . "LINE") (cons 8 layer) (cons 10 p1) (cons 11 p2)))
  (entlast)
)

;; Helper: Dibujar Texto MText (Retorna entidad)
(defun JLC_Ent_Text (pt txt h layer style)
  (entmake (list '(0 . "MTEXT") '(100 . "AcDbEntity") (cons 8 layer) '(100 . "AcDbMText")
                 (cons 10 pt) (cons 40 h) '(71 . 5) (cons 1 txt) (cons 7 style)))
  (entlast)
)

;; Función auxiliar: Radianes a Grados
(defun JLC_Rad2Deg (rad) (/ (* rad 180.0) pi))

;; Función auxiliar: Convertir Radianes a Grados Minutos Segundos
(defun JLC_Rad2DMS (rad / deg min sec d)
  (setq d (JLC_Rad2Deg rad))
  (setq deg (fix d))
  (setq min (fix (* (- d deg) 60)))
  (setq sec (* (- (* (- d deg) 60) min) 60))
  (strcat (itoa deg) "%%d" (if (< min 10) "0" "") (itoa min) "'" (if (< sec 10) "0" "") (rtos sec 2 0) "\"")
)

;; ==========================================================================
;; LOGICA PRINCIPAL (Separada de la interfaz)
;; ==========================================================================
(defun JLC_Exec_CrearLote (/ *error* p1 ent ent_last lista_ent vertices i p_ini p_fin dist ang pt_texto old_layer old_osmode obj area perim minpt maxpt pt_centro str_lote str_area str_perim ss_hide current_entities batch_entities lot_data_vertices pt_table table_ents p_prev ang_next ang_prev ang_int bisect_ang pt_ang pt_vert_txt str_vert_txt batch_data table_height rows_count gap lots_created_count keep_picking)
  
  ;; Manejador de errores local para restaurar variables si el usuario cancela
  (defun *error* (msg)
    (if (and ss_hide (> (sslength ss_hide) 0))
      (command "_.chprop" ss_hide "" "_layer" "JLC_Lotes" "")
    )
    (if old_osmode (setvar "osmode" old_osmode))
    (if old_layer (setvar "clayer" old_layer))
    (setvar "cmdecho" 1)
    (if (not (member msg '("Function cancelled" "quit / exit abort")))
      (princ (strcat "\nError JLC: " msg))
    )
    (princ)
  )

  (graphscr) ; Asegurar que se muestra el area de dibujo
  (setvar "cmdecho" 0)
  (setq old_layer (getvar "clayer")) ; Guardar capa actual
  (setq old_osmode (getvar "osmode")) ; Guardar referencia a objetos
  (setvar "osmode" 0) ; Desactivar osnap para evitar errores de dibujo

  ;; 1. Crear capas si no existen
  (command "_-layer" "m" "JLC_Lotes" "c" "7" "" "") ; Capa unica color 7 (Negro/Blanco)
  (command "_-layer" "n" "JLC_TEMP" "_off" "JLC_TEMP" "") ; Capa temporal oculta para calculos

  ;; 1.1 Crear Estilo de Texto JLC_Texto
  (if (not (tblsearch "STYLE" "JLC_Texto"))
    (command "_-style" "JLC_Texto" "Arial" "0.0" "1.0" "0.0" "N" "N")
  )
  (setvar "TEXTSTYLE" "JLC_Texto")

  ;; 1.2 Crear Estilo de Cota JLC_Cota
  (if (not (tblsearch "DIMSTYLE" "JLC_Cota"))
    (progn
      (setvar "DIMTXSTY" "JLC_Texto") ; Asignar estilo de texto
      (setvar "DIMTXT" 0.20)          ; Altura de texto de cota
      (setvar "DIMASZ" 0.15)          ; Tamano de flecha
      (setvar "DIMDEC" 2)             ; Decimales
      (command "_-dimstyle" "_S" "JLC_Cota")
    )
  )

  ;; Inicializar listas para el lote por lotes (Batch)
  (setq batch_entities nil) ; Todas las entidades de esta sesion (para Undo)
  (setq batch_data nil)     ; Datos para generar tablas al final
  (setq lots_created_count 0)
  (setq keep_picking T)

  ;; 2. Bucle de Seleccion Multiple
  (while (and keep_picking (setq p1 (getpoint "\n[jlc_Lote] Seleccione punto interno (o Enter para terminar): ")))
    (progn
      (setq ent_last (entlast)) ; Guardar ultima entidad para verificar creacion
      
      ;; 3. Generar Polígono (Boundary)
      ;; Estrategia: Mover temporalmente elementos que estorban (Circulos, Textos, Hatch) a capa apagada
      ;; Seleccionamos solo lo que esta en JLC_Lotes y en el espacio actual (CTAB)
      (setq ss_hide (ssget "_X" (list '(0 . "CIRCLE,MTEXT,HATCH") '(8 . "JLC_Lotes") (cons 410 (getvar "CTAB")))))
      
      (if ss_hide (command "_.chprop" ss_hide "" "_layer" "JLC_TEMP" ""))

      (setvar "clayer" "JLC_Lotes")
      (command "-boundary" p1 "")
      
      ;; Restaurar elementos inmediatamente a su capa original
      (if ss_hide (command "_.chprop" ss_hide "" "_layer" "JLC_Lotes" ""))

      (setq ent (entlast))
      
      (if (and ent (not (equal ent ent_last)) (setq lista_ent (entget ent)))
        (progn

          (setq current_entities (list ent)) ; Iniciar lista de entidades con el poligono

          ;; 4. Extraer vértices (Código DXF 10)
          (setq vertices (mapcar 'cdr 
            (vl-remove-if-not '(lambda (x) (= (car x) 10)) lista_ent)))
          
          (setq lot_data_vertices nil) ; Lista temporal para datos del lote actual
          (setq i 0)
          (repeat (length vertices)
            (setq p_ini (nth i vertices))
            (setq p_fin (if (= i (1- (length vertices))) 
                          (nth 0 vertices) 
                          (nth (1+ i) vertices)))
            
            ;; 5. Dibujar Círculo en Vértice (SIEMPRE)
            (command "_circle" p_ini (* 0.10 *JLC_Scale*)) 
            (setq current_entities (cons (entlast) current_entities))
            (command "_-hatch" "_P" "SOLID" "_S" (entlast) "" "")
            (setq current_entities (cons (entlast) current_entities))
            
            ;; 6. Calcular datos para la Cota
            (setq dist (distance p_ini p_fin))
            (setq ang (angle p_ini p_fin))
            
            ;; Calculos de Angulos (Necesario para texto vertice, angulo interno y tabla)
            (setq p_prev (if (= i 0) (last vertices) (nth (1- i) vertices)))
            (setq ang_next (angle p_ini p_fin))
            (setq ang_prev (angle p_ini p_prev))
            (setq ang_int (- ang_prev ang_next))
            (if (< ang_int 0) (setq ang_int (+ ang_int (* 2 pi))))
            (setq bisect_ang (+ ang_next (/ ang_int 2.0)))

            ;; Guardar datos para la tabla (Vertice, Coordenadas, Distancia, Angulo Real)
            (setq lot_data_vertices (cons (list 
                                            (itoa (1+ i))           ; Numero Vertice
                                            p_ini                   ; Coordenada
                                            dist                    ; Distancia
                                            ang_int                 ; Angulo (Interno)
                                          ) lot_data_vertices))

            ;; 5.1 Dibujar Texto de Vertice (L{Lote}-{Vertice})
            (if (= *JLC_Opt_Vert* "1")
              (progn
                (setq str_vert_txt (strcat "L" (itoa *JLC_LoteCount*) "." (itoa (1+ i))))
                ;; Posicion: Bisectriz externa (bisectriz interna + 180 grados)
                (setq pt_vert_txt (polar p_ini (+ bisect_ang pi) (* 0.35 *JLC_Scale*)))
                
                (entmake
                  (list
                    '(0 . "MTEXT") '(100 . "AcDbEntity") '(8 . "JLC_Lotes") '(100 . "AcDbMText")
                    (cons 10 (list (car pt_vert_txt) (cadr pt_vert_txt) 0.0))
                    (cons 40 (* 0.15 *JLC_Scale*))
                    '(71 . 5) ; Middle Center
                    (cons 1 str_vert_txt)
                    '(7 . "JLC_Texto")
                    '(90 . 3) '(45 . 1.15)
                  )
                )
                (setq current_entities (cons (entlast) current_entities))
              )
            )

            ;; Calcular y dibujar angulo interno si se solicita
            (if (= *JLC_Opt_Ang* "1")
              (progn
                (setq pt_ang (polar p_ini bisect_ang (* 0.5 *JLC_Scale*)))

                (entmake
                  (list
                    '(0 . "MTEXT")
                    '(100 . "AcDbEntity")
                    '(8 . "JLC_Lotes")
                    '(100 . "AcDbMText")
                    (cons 10 (list (car pt_ang) (cadr pt_ang) 0.0))
                    (cons 40 (* 0.15 *JLC_Scale*))
                    '(71 . 5) ; Middle Center
                    (cons 1 (JLC_Rad2DMS ang_int))
                    '(7 . "JLC_Texto")
                    '(90 . 3)
                    '(45 . 1.15)
                  )
                )
                (setq current_entities (cons (entlast) current_entities))
              )
            )

            ;; Ajuste de ángulo para que el texto sea legible (0° a 180°)
            (if (and (> ang (/ pi 2)) (<= ang (* pi 1.5)))
              (setq ang (+ ang pi))
            )

            ;; Punto medio exacto (sin offset perpendicular)
            (setq pt_texto (polar p_ini (angle p_ini p_fin) (/ dist 2.0)))
            
            ;; 7. Escribir Distancia (MTEXT con Mascara)
            (entmake
              (list
                '(0 . "MTEXT")
                '(100 . "AcDbEntity")
                '(8 . "JLC_Lotes")
                '(100 . "AcDbMText")
                (cons 10 (list (car pt_texto) (cadr pt_texto) 0.0)) ; Insercion 3D
                (cons 40 (* 0.20 *JLC_Scale*)) ; Altura escalada
                (cons 50 ang)               ; Rotacion (radianes)
                '(71 . 5)                   ; Justificacion: 5 = Middle Center
                (cons 1 (rtos dist 2 2))    ; Texto
                '(7 . "JLC_Texto")          ; Estilo
                '(90 . 3)                   ; Mascara: 1=On + 2=Color Fondo = 3
                '(45 . 1.15)                ; Factor Borde (1.15x)
              )
            )
            (setq current_entities (cons (entlast) current_entities))
            
            (setq i (1+ i))
          )
          (setq lot_data_vertices (reverse lot_data_vertices)) ; Ordenar lista
          (princ (strcat "\nLote generado con " (itoa (length vertices)) " vértices."))

          ;; 8. Calcular Area, Perimetro y Centro
          (setq obj (vlax-ename->vla-object ent))
          (setq area (vla-get-Area obj))
          (setq perim (vla-get-Length obj))
          
          (vla-GetBoundingBox obj 'minpt 'maxpt)
          (setq minpt (vlax-safearray->list minpt))
          (setq maxpt (vlax-safearray->list maxpt))
          (setq pt_centro (mapcar '(lambda (a b) (/ (+ a b) 2.0)) minpt maxpt))
          
          ;; 9. Texto del Lote (Nombre, Area, Perimetro)
          (setq str_lote (strcat "LOTE " (if (< *JLC_LoteCount* 10) "0" "") (itoa *JLC_LoteCount*)))
          (setq str_area (strcat "A: " (rtos area 2 2) " m2"))
          (setq str_perim (strcat "P: " (rtos perim 2 2) " ml"))
          
          (entmake
            (list
              '(0 . "MTEXT")
              '(100 . "AcDbEntity")
              '(8 . "JLC_Lotes")
              '(100 . "AcDbMText")
              (cons 10 pt_centro)
              (cons 40 (* 0.25 *JLC_Scale*)) ; Un poco mas grande que las cotas
              '(71 . 5) ; Middle Center
              (cons 1 (strcat "{\\L" str_lote "}\\P" str_area "\\P" str_perim))
              '(7 . "JLC_Texto")
              '(90 . 3)
              '(45 . 1.15)
            )
          )
          (setq current_entities (cons (entlast) current_entities))
          
          ;; Guardar datos para procesar tablas despues del bucle
          ;; Estructura: (Titulo Area Perimetro DatosVertices)
          (setq batch_data (cons (list str_lote area perim lot_data_vertices) batch_data))
          
          ;; Acumular entidades para el Undo global de esta sesion
          (setq batch_entities (append current_entities batch_entities))

          ;; 12. Guardar Datos Globales y Actualizar Estado
          (setq *JLC_LotesData* (cons (list str_lote area perim lot_data_vertices) *JLC_LotesData*))
          (setq *JLC_LoteCount* (1+ *JLC_LoteCount*))
          (setq lots_created_count (1+ lots_created_count))
          
          ;; Verificar opcion de seleccion multiple
          (if (= *JLC_Opt_Multi* "0") (setq keep_picking nil))
        )
        (princ "\nError: El área no está cerrada o no se encontró contorno.")
      )
    )
  ) ;; Fin del While

  ;; 11. Procesar Tablas Apiladas (Fuera del bucle de seleccion)
  (if (and batch_data (= *JLC_Opt_Table* "1"))
    (progn
      (initget 0)
      (setq pt_table (vl-catch-all-apply 'getpoint (list "\nSeleccione punto inicial para insertar Tablas Apiladas (o Enter para omitir): ")))
      
      (if (and (not (vl-catch-all-error-p pt_table)) pt_table (listp pt_table))
        (progn
          (setq batch_data (reverse batch_data)) ; Procesar en orden de creacion
          (setq gap (* 0.5 *JLC_Scale*)) ; Espacio entre tablas
          
          (foreach data batch_data
            ;; Extraer datos
            (setq str_lote (nth 0 data))
            (setq area (nth 1 data))
            (setq perim (nth 2 data))
            (setq lot_data_vertices (nth 3 data))
            
            ;; Dibujar tabla
            (setq table_ents (JLC_DrawTableLines pt_table str_lote area perim lot_data_vertices))
            (if table_ents
              (progn
                (setq batch_entities (append table_ents batch_entities))
                
                ;; Calcular altura de la tabla para la siguiente posicion
                ;; Altura = Titulo(1.0) + Header(0.5) + (Rows * 0.4)
                (setq rows_count (length lot_data_vertices))
                (setq table_height (* *JLC_Scale* (+ 1.0 0.5 (* rows_count 0.4))))
                
                ;; Actualizar punto para la siguiente tabla (hacia abajo)
                (setq pt_table (list (car pt_table) (- (cadr pt_table) (+ table_height gap)) 0.0))
              )
            )
          )
          (princ "\nTablas generadas y apiladas correctamente.")
        )
      )
    )
  )

  ;; Guardar todo el lote de entidades en el historial de deshacer
  (if batch_entities
    (setq *JLC_UndoStack* (cons (list batch_entities lots_created_count) *JLC_UndoStack*))
  )
  
  (setvar "osmode" old_osmode) ; Restaurar referencia a objetos
  (setvar "clayer" old_layer) ; Restaurar capa original
  (setvar "cmdecho" 1)
  (princ)
)

;; Función para dibujar la tabla usando LINEAS y TEXTO (entmake)
(defun JLC_DrawTableLines (pt title area perim data / ents w_cols h_title h_header h_row total_w x y p1 p2 p3 p4 row_cnt col_cnt headers current_y next_y vert vert_disp next_vert side dist ang east north row_data str_info)
  (setq ents nil)
  
  ;; Dimensiones
  (setq w_cols (list (* 1.8 *JLC_Scale*) (* 2.2 *JLC_Scale*) (* 1.5 *JLC_Scale*) (* 2.2 *JLC_Scale*) (* 2.2 *JLC_Scale*) (* 2.2 *JLC_Scale*)))
  (setq h_title (* 1.0 *JLC_Scale*))
  (setq h_header (* 0.5 *JLC_Scale*))
  (setq h_row (* 0.4 *JLC_Scale*)) ;; Altura reducida (una sola linea)
  (setq total_w (apply '+ w_cols))
  
  ;; 1. Titulo
  (setq p1 pt)
  (setq p2 (polar p1 0.0 total_w))
  (setq p3 (polar p2 (* 1.5 pi) h_title))
  (setq p4 (polar p1 (* 1.5 pi) h_title))
  
  (setq ents (cons (JLC_Ent_Line p1 p2 "JLC_Lotes") ents))
  (setq ents (cons (JLC_Ent_Line p2 p3 "JLC_Lotes") ents))
  (setq ents (cons (JLC_Ent_Line p3 p4 "JLC_Lotes") ents))
  (setq ents (cons (JLC_Ent_Line p4 p1 "JLC_Lotes") ents))
  
  (setq str_info (strcat "AREA: " (rtos area 2 2) " m2   |   PERIMETRO: " (rtos perim 2 2) " ml"))
  
  ;; Titulo y Datos separados para diferenciar tamaños
  (setq ents (cons (JLC_Ent_Text (list (car (mapcar '(lambda (a b) (/ (+ a b) 2.0)) p1 p3)) (+ (cadr p4) (* 0.65 h_title)) 0.0) (strcat "CUADRO DE DATOS TECNICOS - " title) (* 0.25 *JLC_Scale*) "JLC_Lotes" "JLC_Texto") ents))
  (setq ents (cons (JLC_Ent_Text (list (car (mapcar '(lambda (a b) (/ (+ a b) 2.0)) p1 p3)) (+ (cadr p4) (* 0.30 h_title)) 0.0) str_info (* 0.18 *JLC_Scale*) "JLC_Lotes" "JLC_Texto") ents))
  
  ;; 2. Cabeceras
  (setq y (- (cadr p4) h_header))
  (setq x (car pt))
  (setq col_cnt 0)
  (setq headers '("VERTICE" "LADO" "DIST." "ANGULO" "ESTE (X)" "NORTE (Y)"))
  
  (setq ents (cons (JLC_Ent_Line (list x y 0.0) (list (+ x total_w) y 0.0) "JLC_Lotes") ents)) ;; Linea inferior cabecera
  
  (foreach w w_cols
    (setq ents (cons (JLC_Ent_Line (list x (cadr p4) 0.0) (list x y 0.0) "JLC_Lotes") ents)) ;; Vertical izquierda
    (setq ents (cons (JLC_Ent_Text (list (+ x (/ w 2.0)) (+ y (/ h_header 2.0)) 0.0) (nth col_cnt headers) (* 0.18 *JLC_Scale*) "JLC_Lotes" "JLC_Texto") ents))
    (setq x (+ x w))
    (setq col_cnt (1+ col_cnt))
  )
  (setq ents (cons (JLC_Ent_Line (list x (cadr p4) 0.0) (list x y 0.0) "JLC_Lotes") ents)) ;; Vertical final derecha
  
  ;; 3. Datos
  (setq current_y y)
  (setq row_cnt 1)
  (foreach item data
    (setq next_y (- current_y h_row))
    (setq ents (cons (JLC_Ent_Line (list (car pt) next_y 0.0) (list (+ (car pt) total_w) next_y 0.0) "JLC_Lotes") ents)) ;; Linea inferior fila
    
    (setq x (car pt))
    (setq col_cnt 0)
    
    ;; Preparar Datos
    (setq vert (nth 0 item))
    (setq vert_disp (strcat "L" (itoa *JLC_LoteCount*) "." vert))
    (setq next_vert (if (= row_cnt (length data)) "1" (itoa (1+ row_cnt))))
    (setq side (strcat "L" (itoa *JLC_LoteCount*) "." vert "-L" (itoa *JLC_LoteCount*) "." next_vert))
    (setq dist (rtos (nth 2 item) 2 2))
    (setq ang (JLC_Rad2DMS (nth 3 item)))
    (setq east (rtos (car (nth 1 item)) 2 2))
    (setq north (rtos (cadr (nth 1 item)) 2 2))
    
    (setq row_data (list vert_disp side dist ang east north))
    
    (foreach w w_cols
      (setq ents (cons (JLC_Ent_Line (list x current_y 0.0) (list x next_y 0.0) "JLC_Lotes") ents)) ;; Vertical izquierda
      (setq ents (cons (JLC_Ent_Text (list (+ x (/ w 2.0)) (+ next_y (/ h_row 2.0)) 0.0) (nth col_cnt row_data) (* 0.18 *JLC_Scale*) "JLC_Lotes" "JLC_Texto") ents))
      (setq x (+ x w))
      (setq col_cnt (1+ col_cnt))
    )
    (setq ents (cons (JLC_Ent_Line (list x current_y 0.0) (list x next_y 0.0) "JLC_Lotes") ents)) ;; Vertical final derecha
    
    (setq current_y next_y)
    (setq row_cnt (1+ row_cnt))
  )
  
  ents
)

;; ==========================================================================
;; INTERFAZ GRAFICA (DCL DINAMICO)
;; ==========================================================================

(defun c:JLC_Urban (/ dcl_id fname f dcl_status)
  ;; 1. Crear archivo DCL temporal
  ;; NOTA: Se han eliminado tildes en el DCL para evitar errores de codificacion
  (setq fname (vl-filename-mktemp "jlc_main.dcl"))
  (setq f (open fname "w"))
  (write-line "jlc_main : dialog {" f)
  (write-line "  label = \"JLC Urban v1.10\";" f)
  (write-line "  : row {" f)
  (write-line "    : boxed_column {" f)
  (write-line "      label = \"Configuracion\";" f)
  (write-line "      : row {" f)
  (write-line "        : text { label = \"Escala Global:\"; }" f)
  (write-line "        : edit_box { key = \"txt_scale\"; edit_width = 6; }" f)
  (write-line "      }" f)
  (write-line "      : toggle { label = \"Etiquetar Vertices\"; key = \"tgl_vert\"; }" f)
  (write-line "      : toggle { label = \"Dibujar Angulos\"; key = \"tgl_ang\"; }" f)
  (write-line "      : toggle { label = \"Insertar Tabla Auto\"; key = \"tgl_table\"; }" f)
  (write-line "      : toggle { label = \"Seleccion Multiple\"; key = \"tgl_multi\"; }" f)
  (write-line "      : toggle { label = \"Cerrar al Ejecutar\"; key = \"tgl_close\"; }" f)
  (write-line "    }" f)
  (write-line "    : boxed_column {" f)
  (write-line "      label = \"Estado\";" f)
  (write-line "      width = 20;" f)
  (write-line "      fixed_width = true;" f)
  (write-line "      : text { label = \"Lote Actual:\"; alignment = centered; }" f)
  (write-line "      : text { key = \"lbl_count\"; height = 2; alignment = centered; }" f)
  (write-line "      : button { label = \"Resetear\"; key = \"btn_reset\"; width = 10; }" f)
  (write-line "    }" f)
  (write-line "  }" f)
  (write-line "  : spacer { height = 0.0; }" f)
  (write-line "  : row {" f)
  (write-line "    : button { label = \"CREAR LOTES\"; key = \"btn_create\"; height = 2; is_default = true; fixed_width = true; width = 25; }" f)
  (write-line "    : button { label = \"Deshacer Ultimo\"; key = \"btn_undo\"; height = 2; }" f)
  (write-line "    : button { label = \"Info\"; key = \"btn_info\"; height = 2; }" f)
  (write-line "    : button { label = \"Salir\"; key = \"cancel\"; is_cancel = true; height = 2; }" f)
  (write-line "  }" f)
  (write-line "  : text { label = \"=====   JLSystems | JLCorp | www.jlc.pe   =====\"; alignment = centered; }" f)
  (write-line "}" f)
  (close f)

  ;; 2. Bucle de Dialogo (Para permitir ocultar y volver a mostrar)
  (setq dcl_status 2) ;; Iniciar loop
  
  (while (> dcl_status 1)
    (setq dcl_id (load_dialog fname))
    (if (not (new_dialog "jlc_main" dcl_id)) (exit))

    ;; Inicializar valores en el DCL
    (set_tile "txt_scale" (rtos *JLC_Scale* 2 2))
    (set_tile "tgl_vert" *JLC_Opt_Vert*)
    (set_tile "tgl_ang" *JLC_Opt_Ang*)
    (set_tile "tgl_table" *JLC_Opt_Table*)
    (set_tile "tgl_multi" *JLC_Opt_Multi*)
    (set_tile "tgl_close" *JLC_Opt_Close*)
    (set_tile "lbl_count" (strcat "LOTE " (itoa *JLC_LoteCount*)))

    ;; Definir Acciones
    (action_tile "txt_scale" "(setq *JLC_Scale* (atof $value))")
    (action_tile "tgl_vert" "(setq *JLC_Opt_Vert* $value)")
    (action_tile "tgl_ang" "(setq *JLC_Opt_Ang* $value)")
    (action_tile "tgl_table" "(setq *JLC_Opt_Table* $value)")
    (action_tile "tgl_multi" "(setq *JLC_Opt_Multi* $value)")
    (action_tile "tgl_close" "(setq *JLC_Opt_Close* $value)")
    
    (action_tile "btn_create" "(done_dialog 2)") ; Codigo 2 = Crear
    (action_tile "btn_undo" "(done_dialog 3)")   ; Codigo 3 = Undo
    (action_tile "btn_info" "(done_dialog 5)")   ; Codigo 5 = Info
    (action_tile "btn_reset" "(done_dialog 4)")  ; Codigo 4 = Reset
    (action_tile "cancel" "(done_dialog 0)")     ; Codigo 0 = Salir

    (setq dcl_status (start_dialog))
    (unload_dialog dcl_id)

    ;; Ejecutar logica segun boton presionado
    (cond
      ((= dcl_status 2) 
       (JLC_Exec_CrearLote) ; Ejecuta la logica de dibujo (oculta el DCL)
       (if (= *JLC_Opt_Close* "1") (setq dcl_status 0)) ; Cerrar si se solicita
      )
      ((= dcl_status 3) 
       (JLC_LoteUndo)
      )
      ((= dcl_status 4) 
       (JLC_LoteReset)
      )
      ((= dcl_status 5) 
       (JLC_WelcomeAlert)
      )
    )
  )
  (vl-file-delete fname)
  (princ)
)

(princ "\nComando JLC_Urban cargado. Desarrollado por JLSystems (JLCorp).")

;; Función para mostrar alerta de bienvenida con DCL
(defun JLC_WelcomeAlert ( / dcl_id fname f)
  (setq fname (vl-filename-mktemp "jlc_welcome.dcl"))
  (setq f (open fname "w"))
  (write-line "jlc_welcome : dialog {" f)
  (write-line "  label = \"JLC Urban | Bienvenido... \";" f)
  (write-line "  : column {" f)
  (write-line "    alignment = centered;" f)
  (write-line "    width = 50;" f)
  (write-line "    fixed_width = true;" f)
  (write-line "    : spacer { height = 1; }" f)
  (write-line "    : text { label = \"====   JLC URBAN v1.10   ====\"; alignment = centered; }" f) 
  (write-line "    : text { label = \"Sistema de Implementacion de Data Urbana\"; alignment = centered; }" f)
  (write-line "    : spacer { height = 0.5; }" f)
  (write-line "    : boxed_column {" f)
  (write-line "      label = \"Informacion\";" f)
  (write-line "      : text { label = \"App cargada correctamente.\"; alignment = centered; }" f)
  (write-line "      : text { label = \"Para iniciar, ejecute el comando:\"; alignment = centered; }" f)
  (write-line "      : text { label = \">>>   JLC_URBAN   <<<\"; alignment = centered; }" f)
  (write-line "      : spacer { height = 0.5; }" f)
  (write-line "    }" f)
  (write-line "    : spacer { height = 0.5; }" f)
  (write-line "    : row {" f)
  (write-line "      : text { label = \"Desarrollado por:\"; }" f)
  (write-line "      : text { label = \"Jeanpier Leiva - JLSystems\"; width = 15; }" f)
  (write-line "    }" f)
  (write-line "    : button { label = \"---> www.jlc.pe <---\"; key = \"btn_web\"; }" f)
  (write-line "    : text { label = \"contacto@jlc.pe | +51982889251 | +51971877971\"; alignment = centered; }" f)
  (write-line "    : spacer { height = 1; }" f)
  (write-line "  }" f)
  (write-line "  ok_only;" f)
  (write-line "}" f)
  (close f)
  (setq dcl_id (load_dialog fname))
  (if (not (new_dialog "jlc_welcome" dcl_id)) (exit))
  (action_tile "btn_web" "(startapp \"explorer\" \"http://www.jlc.pe\")")
  (start_dialog)
  (unload_dialog dcl_id)
  (vl-file-delete fname)
  (princ)
)
(JLC_WelcomeAlert)
(princ)
