(defun markup-page (user items)
  (with-html-string
    (:html
     (:head (:title "Orders"))
     (:body
      (:div.page
       (:header (:nav (:ul (:li (:a :href "/" "Home")))))
       (:main
        (:section.orders
         (:table
          (:tbody
           (dolist (item items)
             (:tr (:td (:span.name (item-name item)))))))))
       (:footer (:p "Signed in as " (user-name user))))))))
