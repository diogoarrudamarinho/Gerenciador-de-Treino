module Main where

import Tipos
import Treinador

main :: IO ()
main = do
    putStrLn "================================================="
    putStrLn " BEM-VINDO AO TREINADOR AUTOMÁTICO EM HASKELL "
    putStrLn "=================================================\n"

    -- Mock de Usuário
    let usuarioTeste = Usuario 
          { nome = "Jair Inácio"
          , idade = 22
          , peso = 75.0
          , altura = 1.78
          , percGordura = 18.5
          , nivel = Intermediario
          , diasDisponiveis = [Segunda, Quarta, Sexta] -- 3 dias na semana
          }

    putStrLn $ "Analisando perfil de: " ++ nome usuarioTeste
    putStrLn "Gerando treino personalizado...\n"

    -- Chamamos a função principal do sistema
    let planoGerado = gerarPlano usuarioTeste

    putStrLn (formatarPlanoDeTreino planoGerado)

    putStrLn "\n================================================="
    putStrLn "Treino gerado com sucesso!"
