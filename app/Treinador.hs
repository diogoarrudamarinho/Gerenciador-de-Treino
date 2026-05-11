module Treinador where

import Tipos

-- Avalia o percentual de gordura p/ recomendar tempo de cardio
avaliarCardio :: Usuario -> String
avaliarCardio user
  | percGordura user >= 20.0 = "Recomendação: Fazer 30 a 40 min de cardio após o treino"
  | percGordura user >= 15.0 = "Recomendação: Fazer 15 a 20 min de cardio leve após o treino"
  | otherwise                = "Recomendação: Foco total em hipertrofia; Cardio de 5 a 15 min após o treino"

-- Define a intensidade do Treino (Mult de Peso, Séries, Repetições)
definirIntensidade :: NivelExperiencia -> (Double, Int, Int)
definirIntensidade Iniciante     = (1.0, 3, 12) 
definirIntensidade Intermediario = (1.5, 4, 10) 
definirIntensidade Avancado      = (2.0, 4, 8)  

-- Monta o Exercício com base no Nível de experiência e no catalogo
montarExercicio :: NivelExperiencia -> ExercicioCatalogo -> Exercicio
montarExercicio experiencia catalogo = 
  let (multPeso, qtdSeries, qtdReps) = definirIntensidade experiencia
      pesoCalculado = pesoBase catalogo * multPeso
  in Exercicio 
    { nomeExercicio = nomeExercicioCatalogo catalogo
       , grupoMuscular = grupoMuscularCatalogo catalogo
       , series        = qtdSeries
       , repeticoes    = qtdReps
       , carga         = pesoCalculado
    }

-- Exercícios possíveis
bancoDeExercicios :: [ExercicioCatalogo]
bancoDeExercicios = 
  [   -- Peito
    ExercicioCatalogo "Supino Reto" Peito 10.0
    , ExercicioCatalogo "Crucifixo Maquina" Peito 15.0
    , ExercicioCatalogo "Crossover" Peito 10.0
      -- Costas
    , ExercicioCatalogo "Puxada Frontal" Costas 15.0
    , ExercicioCatalogo "Remada Curvada" Costas 15.0
    , ExercicioCatalogo "Pulldown" Costas 20.0
      -- Perna
    , ExercicioCatalogo "Leg Press 45" Perna 40.0
    , ExercicioCatalogo "Agachamento Livre" Perna 20.0
    , ExercicioCatalogo "Cadeira Extensora" Perna 15.0
      -- Ombro
    , ExercicioCatalogo "Desenvolvimento" Ombro 10.0
    , ExercicioCatalogo "Elevacao Lateral" Ombro 4.0
    , ExercicioCatalogo "Crucifixo Inverso" Ombro 5.0
      -- Braço 
    , ExercicioCatalogo "Rosca Direta" Braco 8.0
    , ExercicioCatalogo "Triceps Polia" Braco 15.0
    , ExercicioCatalogo "Rosca Martelo" Braco 10.0
  ]

dividirTreino :: Int -> [[GrupoMuscular]]
dividirTreino qtdDias
  | qtdDias == 3 =  [    [Peito, Ombro]   
                        ,[Costas, Braco]  
                        ,[Perna]
                    ] -- Treino ABC        
  | qtdDias == 4 =  [    [Peito, Ombro]   
                        ,[Costas, Braco] 
                        ,[Perna]          
                        ,[Peito, Costas] 
                    ] -- Treino ABCD
  | qtdDias >= 5 =  [    [Peito, Braco] 
                        ,[Costas, Braco] 
                        ,[Perna, Ombro] 
                        ,[Peito, Braco] 
                        ,[Costas, Braco] 
                    ] -- Treino ABCAB
  | otherwise    =  [ 
                        [Peito, Costas, Perna, Ombro, Braco] 
                    ] -- Fullbody

buscarExercicios :: Int -> NivelExperiencia -> GrupoMuscular -> [Exercicio]
buscarExercicios qtdParaPegar nivelExp procurado = 
  let 
      -- 1. Filtramos apenas os que batem com o grupo muscular
      exerciciosFiltrados = filter (\cat -> grupoMuscularCatalogo cat == procurado) bancoDeExercicios
      
      -- 2. NOVA REGRA: Pegamos apenas a quantidade limite estipulada
      exerciciosLimitados = take qtdParaPegar exerciciosFiltrados

      -- 3. Montamos o exercício final
      exerciciosMontados = map (montarExercicio nivelExp) exerciciosLimitados
  in 
      exerciciosMontados

-- Gera o Treino
gerarPlano :: Usuario -> PlanoDeTreino
gerarPlano user = 
  let
      dias = diasDisponiveis user
      qtdDias = length dias
      divisao = dividirTreino qtdDias
      
      -- A atualização entra aqui dentro!
      montarDia :: DiaDaSemana -> [GrupoMuscular] -> TreinoDiario
      montarDia diaDaSemana focos = 
          let 
              qtdFocos = length focos
              -- O div faz divisão inteira
              qtdPorGrupo = if qtdFocos > 0 then 6 `div` qtdFocos else 0
              
              -- Agora passamos esse número para a nossa função buscarExercicios
              exerciciosDoDia = concatMap (buscarExercicios qtdPorGrupo (nivel user)) focos
          in TreinoDiario diaDaSemana focos exerciciosDoDia

      rotinaPronta = zipWith montarDia dias divisao
      textoCardio = avaliarCardio user

  in PlanoDeTreino rotinaPronta textoCardio

-- Formata um único exercício
formatarExercicio :: Exercicio -> String
formatarExercicio ex = 
  "  - " ++ nomeExercicio ex ++ " (" ++ show (grupoMuscular ex) ++ "): "
  ++ show (series ex) ++ " séries de " ++ show (repeticoes ex) ++ " reps com "
  ++ show (carga ex) ++ "kg"

-- Formata um dia inteiro de treino
formatarTreinoDiario :: TreinoDiario -> String
formatarTreinoDiario treino = 
  "\n--- " ++ show (diaDaSemana treino) ++ " --- Foco: " ++ show (focosDoDia treino) ++ "\n"
  -- O unlinesele pega uma lista de Strings e junta tudo pulando linha
  ++ unlines (map formatarExercicio (exercicios treino))

-- Formata o plano completo
formatarPlanoDeTreino :: PlanoDeTreino -> String
formatarPlanoDeTreino plano = 
  "->" ++ recomendacaoExtra plano ++ "\n"
  ++ "=================================================\n"
  ++ "ROTINA DA SEMANA:\n"
  ++ unlines (map formatarTreinoDiario (rotinaSemanal plano))