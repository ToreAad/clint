(defmethod render-item ((value string))
  (render (finalize (normalize (trim value)))))

(defmethod render-item ((value integer))
  (render (finalize (normalize (trim value)))))
