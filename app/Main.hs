module Main where

import Tipos
import Treinador
import Control.Concurrent (threadDelay)
import Data.List (sortOn)
import System.Random (randomRIO)

embaralharCatalogo :: [ExercicioCatalogo] -> IO [ExercicioCatalogo]
embaralharCatalogo catalogo = do
    catalogoComPesos <- mapM (\ex -> do 
                                pesoAleatorio <- randomRIO (1 :: Int, 1000)
                                return (pesoAleatorio, ex)
                             ) catalogo
    return $ map snd $ sortOn fst catalogoComPesos

main :: IO ()
main = do
      putStrLn "================================================="
      putStrLn " BEM-VINDO AO TREINADOR AUTOMÁTICO "
      putStrLn "=================================================\n"

      -- Mock de Usuário
      let usuarioTeste = Usuario 
            { nome = "Jair Inácio"
            , idade = 22
            , peso = 75.0
            , altura = 1.78
            , percGordura = 18.5
            , nivel = Intermediario
            , diasDisponiveis = [Segunda, Quarta, Sexta]
            }

      putStrLn $ "Analisando perfil de: " ++ nome usuarioTeste
      putStrLn "Gerando treino personalizado...\n"

      catalogoMisturado <- embaralharCatalogo bancoDeExercicios

      let planoGerado = gerarPlano usuarioTeste catalogoMisturado


      putStrLn (formatarPlanoDeTreino planoGerado)

      putStrLn "\n================================================="
      putStrLn "Treino gerado com sucesso!"

      -- Pausa de 7s antes de analisar o treino
      threadDelay 7000000
      
      putStrLn "================================================="
      putStrLn "    INICIANDO ANÁLISE DE DADOS QUADRIMESTRAL     "
      putStrLn "=================================================\n"

      -- Mock dos registros mensais (Evolução de carga e repetições)
      let mes1 = [ RegistroTreino "Supino Reto" 20.0 10
                 , RegistroTreino "Agachamento Livre" 40.0 10 ]

      let mes2 = [ RegistroTreino "Supino Reto" 22.0 10
                 , RegistroTreino "Agachamento Livre" 45.0 10 ]

      let mes3 = [ RegistroTreino "Supino Reto" 25.0 10
                 , RegistroTreino "Agachamento Livre" 48.0 10 ]

      let mes4 = [ RegistroTreino "Supino Reto" 25.0 12
                 , RegistroTreino "Agachamento Livre" 50.0 10 ]

      -- Mock da Avaliação Final enviada pelo usuário após 4 meses
      let avaliacaoTeste = AvaliacaoQuadrimestral
            { historico = [mes1, mes2, mes3, mes4]
            , pesoFinal = 72.5       
            , gorduraFinal = 15.0   
            }

      putStrLn "Processando dados do quadrimestre...\n"
      
      let resultado = reavaliar usuarioTeste avaliacaoTeste 
      
      putStrLn (formatarResultadoReavaliacao usuarioTeste resultado)