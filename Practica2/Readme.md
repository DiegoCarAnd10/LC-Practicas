# Integrantes

Cardenas Galicia Diego
Héctor Alonso Castro Cázares.

-----

# Proyecto de Lógica Proposicional en Haskell

Este proyecto implementa compuertas lógicas y la evaluación de fórmulas proposicionales en Haskell.

-----

## Requisitos

Necesitas tener **GHC (Glasgow Haskell Compiler)** y **Cabal** instalados.

-----

## Cómo Ejecutar

Para trabajar con el código, la forma más sencilla es usar el intérprete interactivo de Haskell, **GHCi**:

1.  Abre una terminal en la carpeta del proyecto.

2.  Carga los archivos con el siguiente comando:

    ```sh
    ghci Formulas.hs Bools.hs
    ```

3.  Una vez dentro de GHCi, puedes llamar a las funciones para probarlas, por ejemplo:

    ```haskell
    > numCon e
    5
    > interpreta ["P", "Q"] (Conj (Var "P") (Var "Q"))
    #t
    ```