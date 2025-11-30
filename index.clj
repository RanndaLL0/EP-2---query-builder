(defn buildSelect [tabela colunas] (
    str (reduce
        (fn [acc,x]
            (if (= acc "SELECT\n\t")
                (str acc x)
                (str acc ", " x))
        )
    "SELECT\n\t"
    colunas)
    "\nFROM\n\t"
    tabela
))

(defn condicionais [condicional]
  (case (:tipo condicional)
    "igual"       (str (:campo condicional) " = " (:valor condicional))
    "diferente"   (str (:campo condicional) " != " (:valor condicional))
    "maior"       (str (:campo condicional) " > " (:valor condicional))
    "menor"       (str (:campo condicional) " < " (:valor condicional))
    "maior_igual" (str (:campo condicional) " >= " (:valor condicional))
    "menor_igual" (str (:campo condicional) " <= " (:valor condicional))
    "em" (str (:campo condicional) " IN " (:valor condicional))
  )
)

(defn buildCondicional [valores conectivo]
  (reduce (fn [acc x]
            ( if (empty? acc)
                  (condicionais x)
                  (str acc conectivo (condicionais x))
            )
          )
          ""
          valores
  )
)

(defn filtros [conectivos]
  (reduce (fn [acc x]
            (let [c 
                    (case 
                      (:conectivo x)
                          "e_s" " AND "
                          "o_r" " OR "
                    )
                 ]
              (if (empty? acc)
                (str (buildCondicional (:valores x) c) "\n")
                (str acc c "(" (buildCondicional (:valores x) c) ")\n")
              )
            )
          )
          ""
          conectivos
    )
)


(defn buildQuery [tabela]
  (fn [colunas]
    (fn [conectivos]
      (str (buildSelect (:tabela tabela) (:colunas colunas))
           (if (seq conectivos)
                 (str "\nWHERE \n " (filtros conectivos))
            "")
      )
     )
  )
)


(println (((
     buildQuery 
            
     {:tabela "usuario"})
     {:colunas ["nome" "cpf" "idade"]})
          
     [{
       :conectivo "e_s"
           :valores 
                    [
                     {:tipo "igual" :campo "Nome" :valor "Jose"}
                     {:tipo "maior" :campo "Idade" :valor 20}
                     {:tipo "em" :campo "id" :valor ["10" "20" "30"]}
                     {:tipo "igual" :campo "status" :valor "true"}
                   ]
     }
     {
       :conectivo "o_r"
           :valores 
                    [
                     {:tipo "igual" :campo "Camiseta" :valor "Azul"}
                     {:tipo "igual" :campo "Camiseta" :valor "Verde"}
                   ]
     }
    ]
 )
)




