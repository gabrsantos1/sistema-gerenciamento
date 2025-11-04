(ns atividade.integrador)

(defn cadastrar-alunos []
  (loop [alunos []]
    (println "Digite o nome do aluno ou pressione enter para encerrar")
    (let [nome (read-line)]
      (if (empty? nome)
        alunos
        (do
          (println "Digite a nota do aluno")
          (let [nota (Double/parseDouble (read-line))
                aluno {:nome nome :nota nota}]
            (recur (conj alunos aluno))))))))

(defn relatorio-notas [alunos]
  (let [alunos-status (map #(assoc % :status (if (>= (:nota %) 6) "Aprovado" "Reprovado")) alunos)
        aprovados (filter #(= (:status %) "Aprovado") alunos-status)
        reprovados (filter #(= (:status %) "Reprovado") alunos-status)
        media (/ (reduce + (map :nota alunos)) (count alunos))]
    (println "\n=== RELATORIO DE NOTAS ===")
    (doseq [a aprovados]
      (println (:nome a) "- Nota:" (:nota a) "- Status:" (:status a)))
    (doseq [a reprovados]
      (println (:nome a) "- Nota:" (:nota a) "- Status:" (:status a)))
    (println "Media geral da turma:" media)
    alunos-status))

(defn estatisticas-gerais [alunos]
  (let [notas (map :nota alunos)
        total (count alunos)
        aprovados (count (filter #(>= (:nota %) 6) alunos))
        reprovados (count (filter #(< (:nota %) 6) alunos))
        maior (apply max notas)
        menor (apply min notas)
        media (/ (reduce + notas) total)]
    (println "\n=== ESTATISTICAS ===")
    (println "Total de alunos:" total)
    (println "Aprovados:" aprovados)
    (println "Reprovados:" reprovados)
    (println "Maior nota:" maior)
    (println "Menor nota:" menor)
    (println "Media geral:" media)))

(defn buscar-aluno [alunos]
  (println "Digite o nome do aluno para buscar")
  (let [nome (read-line)
        aluno (first (filter #(= (:nome %) nome) alunos))]
    (if aluno
      (println "Aluno:" (:nome aluno) "- Nota:" (:nota aluno)
               "- Status:" (if (>= (:nota aluno) 6) "Aprovado" "Reprovado"))
      (println "Aluno não encontrado."))))

(defn -main []
  (loop [alunos []]
    (println "\n=== MENU PRINCIPAL ===")
    (println "1 - Cadastrar Alunos")
    (println "2 - Relatorio de Notas")
    (println "3 - Estatisticas Gerais")
    (println "4 - Buscar Aluno")
    (println "0 - Sair")
    (print "Escolha uma opcao: ") (flush)
    (let [opcao (read-line)]
      (cond
        (= opcao "1") (recur (cadastrar-alunos))
        (= opcao "2") (do (relatorio-notas alunos) (recur alunos))
        (= opcao "3") (do (estatisticas-gerais alunos) (recur alunos))
        (= opcao "4") (do (buscar-aluno alunos) (recur alunos))
        (= opcao "0") (println "Saindo do sistema...")
        :else (do (println "Opcao invalida") (recur alunos))))))