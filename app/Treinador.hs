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
  [ -- Peito
    ExercicioCatalogo "Supino Reto" Peito 10.0
  , ExercicioCatalogo "Crucifixo Maquina" Peito 15.0
  , ExercicioCatalogo "Crossover" Peito 10.0
  , ExercicioCatalogo "Supino Inclinado com Halteres" Peito 12.0
  , ExercicioCatalogo "Voador" Peito 15.0
  , ExercicioCatalogo "Flexao de Braco" Peito 0.0
  , ExercicioCatalogo "Pullover" Peito 12.0

    -- Costas
  , ExercicioCatalogo "Puxada Frontal" Costas 15.0
  , ExercicioCatalogo "Remada Curvada" Costas 15.0
  , ExercicioCatalogo "Pulldown" Costas 20.0
  , ExercicioCatalogo "Remada Baixa" Costas 20.0
  , ExercicioCatalogo "Barra Fixa" Costas 0.0
  , ExercicioCatalogo "Remada Unilateral (Serrote)" Costas 14.0
  , ExercicioCatalogo "Crucifixo Inverso" Costas 8.0

    -- Perna
  , ExercicioCatalogo "Leg Press 45" Perna 40.0
  , ExercicioCatalogo "Agachamento Livre" Perna 20.0
  , ExercicioCatalogo "Cadeira Extensora" Perna 15.0
  , ExercicioCatalogo "Cadeira Flexora" Perna 15.0
  , ExercicioCatalogo "Mesa Flexora" Perna 15.0
  , ExercicioCatalogo "Stiff" Perna 15.0
  , ExercicioCatalogo "Elevacao Pelvica" Perna 20.0
  , ExercicioCatalogo "Panturrilha no Leg" Perna 30.0

    -- Ombro
  , ExercicioCatalogo "Desenvolvimento" Ombro 10.0
  , ExercicioCatalogo "Elevacao Lateral" Ombro 4.0
  , ExercicioCatalogo "Crucifixo Inverso Maquina" Ombro 5.0
  , ExercicioCatalogo "Desenvolvimento com Halteres" Ombro 8.0
  , ExercicioCatalogo "Elevacao Frontal" Ombro 5.0
  , ExercicioCatalogo "Remada Alta" Ombro 10.0
  , ExercicioCatalogo "Face Pull" Ombro 15.0

    -- Braco
  , ExercicioCatalogo "Rosca Direta" Braco 8.0
  , ExercicioCatalogo "Triceps Polia" Braco 15.0
  , ExercicioCatalogo "Rosca Martelo" Braco 10.0
  , ExercicioCatalogo "Triceps Testa" Braco 8.0
  , ExercicioCatalogo "Triceps Corda" Braco 12.0
  , ExercicioCatalogo "Rosca Scott" Braco 10.0
  , ExercicioCatalogo "Rosca Concentrada" Braco 6.0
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

buscarExercicios :: Int -> NivelExperiencia -> GrupoMuscular -> [ExercicioCatalogo] -> [Exercicio]
buscarExercicios qtdParaPegar nivelExp procurado catalogo =
  let
      -- Agora ele filtra a partir do catálogo que foi passado por parâmetro
      exerciciosFiltrados = filter (\cat -> grupoMuscularCatalogo cat == procurado) catalogo

      exerciciosLimitados = take qtdParaPegar exerciciosFiltrados

      exerciciosMontados = map (montarExercicio nivelExp) exerciciosLimitados
  in
      exerciciosMontados

-- Gera o Treino
gerarPlano :: Usuario -> [ExercicioCatalogo] -> PlanoDeTreino
gerarPlano user catalogo =
  let
      dias = diasDisponiveis user
      qtdDias = length dias
      divisao = dividirTreino qtdDias

      montarDia :: DiaDaSemana -> [GrupoMuscular] -> TreinoDiario
      montarDia diaDaSemana focos =
          let
              qtdFocos = length focos
              qtdPorGrupo = if qtdFocos > 0 then 6 `div` qtdFocos else 0

              exerciciosDoDia = concatMap (\foco -> buscarExercicios qtdPorGrupo (nivel user) foco catalogo) focos
          in TreinoDiario diaDaSemana focos exerciciosDoDia

      rotinaPronta = zipWith montarDia dias divisao

      textoCardio = avaliarCardio user

  in PlanoDeTreino rotinaPronta textoCardio

-- Formata um único exercício
formatarExercicio :: Exercicio -> String
formatarExercicio ex =
  " - " ++ nomeExercicio ex ++ " (" ++ show (grupoMuscular ex) ++ "): "
  ++ show (series ex) ++ " séries de " ++ show (repeticoes ex) ++ " reps com "
  ++ show (carga ex) ++ "kg"

-- Formata um dia inteiro de treino
formatarTreinoDiario :: TreinoDiario -> String
formatarTreinoDiario treino =
  "\n--- " ++ show (diaDaSemana treino) ++ " --- Foco: " ++ show (focosDoDia treino) ++ "\n"
  -- O unlines pega uma lista de Strings e junta tudo pulando linha
  ++ unlines (map formatarExercicio (exercicios treino))

-- Formata o plano completo
formatarPlanoDeTreino :: PlanoDeTreino -> String
formatarPlanoDeTreino plano =
  "->" ++ recomendacaoExtra plano ++ "\n"
  ++ "=================================================\n"
  ++ "ROTINA DA SEMANA:\n"
  ++ unlines (map formatarTreinoDiario (rotinaSemanal plano))
  ++ "\nOBS: Mantenha essa rotina por 4 semanas"

analisarFisico :: Usuario -> AvaliacaoQuadrimestral -> EvolucaoFisica
analisarFisico usuario avaliacao
  | fatDiff > 0.5                     = GanhoDeGordura
  | pesoDiff > 0.0  && fatDiff <= 0.0 = Hipertrofia
  | pesoDiff < 0.0  && fatDiff < 0.0  = Emagrecimento
  | otherwise                         = Manutencao
  where
    pesoDiff = pesoFinal avaliacao - peso usuario
    fatDiff  = gorduraFinal avaliacao - percGordura usuario

analisarForca :: RegistroQuadrimestral -> EvolucaoTreino
analisarForca [mes1, _, _, mes4] =
  let calcVolume list = sum [cargaAtual r * fromIntegral (repsAtual r) | r <- list]
      vol1 = calcVolume mes1
      vol4 = calcVolume mes4
  in if vol4 > vol1 * 1.05 then ForcaAumentou
     else if vol4 < vol1 * 0.95 then ForcaCaiu
     else Manteve
-- Tratamento de erro caso a lista não tenha exatamente 4 meses
analisarForca _ = Manteve

promoverNivel :: NivelExperiencia -> EvolucaoFisica -> EvolucaoTreino -> NivelExperiencia
promoverNivel nivelAtual fisico treino
  | treino == ForcaAumentou && fisico `elem` [Hipertrofia, Emagrecimento] = subirNivel nivelAtual
  | otherwise = nivelAtual
  where
    subirNivel Iniciante     = Intermediario
    subirNivel Intermediario = Avancado
    subirNivel Avancado      = Avancado -- Avançado é o teto

atualizarUsuario :: Usuario -> AvaliacaoQuadrimestral -> EvolucaoFisica -> EvolucaoTreino -> Usuario
atualizarUsuario usuario avaliacao fisico treino =
  let novoNivel = promoverNivel (nivel usuario) fisico treino
  in usuario { peso        = pesoFinal avaliacao
             , percGordura = gorduraFinal avaliacao
             , nivel       = novoNivel
             }

reavaliar :: Usuario -> AvaliacaoQuadrimestral -> ResultadoReavaliacao
reavaliar usuario avaliacao =
  let
      fisico = analisarFisico usuario avaliacao
      treino = analisarForca (historico avaliacao)

      novoUsuario = atualizarUsuario usuario avaliacao fisico treino

      treinoAtualizado = gerarPlano novoUsuario bancoDeExercicios

  in ResultadoReavaliacao novoUsuario fisico treino treinoAtualizado

formatarResultadoReavaliacao :: Usuario -> ResultadoReavaliacao -> String
formatarResultadoReavaliacao usuarioAntigo resultado =
  let usuarioNovo = usuarioAtualizado resultado
      -- Extraímos o novo plano e o formatamos usando a função que você já tem
      planoFormatado = formatarPlanoDeTreino (novoPlano resultado)
  in unlines
      [ "================================================="
      , "         RESULTADO DA REAVALIAÇÃO"
      , "================================================="
      , ""
      , "Evolução Física : " ++ show (statusFisico resultado)
      , "Evolução Treino : " ++ show (statusTreino resultado)
      , ""
      , "Nível Anterior  : " ++ show (nivel usuarioAntigo)
      , "Novo Nível      : " ++ show (nivel usuarioNovo)
      , ""
      , "Peso Anterior   : " ++ show (peso usuarioAntigo) ++ "kg"
      , "Peso Atual      : " ++ show (peso usuarioNovo) ++ "kg"
      , ""
      , "Gordura Antes   : " ++ show (percGordura usuarioAntigo) ++ "%"
      , "Gordura Atual   : " ++ show (percGordura usuarioNovo) ++ "%"
      , ""
      , "================================================="
      , " Novo treino gerado com sucesso!"
      , "================================================="
      , ""
      , planoFormatado -- Aqui o novo plano é exibido!
      ]