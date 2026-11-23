```mermaid


flowchart TD
    A[Inicio: programa] --> B[evalProgram]
    B --> C[validateProgram]
    C --> C1[findDuplicates]
    C --> C2[validateAsigs]
    C2 --> C3[validateAsigType]
    C --> C4[validateAsigVars]
    C --> C5[validateCommWithTypeMap]

    C5 --> C6{Tipo de comando?}
    C6 -->|Let| C7[validateDoubleExp]
    C6 -->|Each| C8[validateEachVariables + validateEachAsigns]
    C6 -->|Seq| C9[validar c1 y luego c2]
    C6 -->|Cond| C10[validar condición y ramas]
    C6 -->|Repeat| C11[validar cuerpo y condición]
    C6 -->|Connect| C12[validateConnect]

    C12 --> C13[validateRamas]
    C13 --> C14[validateRama]
    C12 --> C15[validatePerchaLevelConsistency]
    C15 --> C16[validateLevelWithPercha]

    B --> D[evalAsigs]
    D --> D1[evalAsig]
    D1 --> D2[evalTipo]
    D2 --> D3[evalIntExp]

    B --> E[evalCommWithTypeMap]
    E --> E1{Comando}
    E1 -->|Let| E2[update variable]
    E1 -->|Each| E3[evalEach]
    E3 --> E4[update var con evalTipo]
    E1 -->|Seq| E5[evalCommWithTypeMap c1 ; evalCommWithTypeMap c2]
    E1 -->|Cond| E6[evalBoolExp]
    E1 -->|Repeat| E7[evalBoolExp + recursión]
    E1 -->|Connect| E8[renderGraphWithTypeMap]
    E8 --> E9[collectEdges + treeLayout]
    E9 --> E10[renderVertex + renderEdge]
    E8 --> E11[writeFile izaje.tex]

    E2 --> F[Estado final]
    E4 --> F
    E5 --> F
    E6 --> F
    E7 --> F
    E11 --> F

```