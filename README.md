# LogicFusion

Intérprete del lenguaje de programación **LogicFusion**, desarrollado en Racket (`#lang eopl`) utilizando la librería **SLLGEN** para el análisis léxico y sintáctico.

---

## Integrantes del Grupo

* **Integrante 1:** Ignacio Henao Henao - 2438110
* **Integrante 2:** Juan Fernando Marmolejo Valencia - 2437661
* **Integrante 3:** Samuel  Saldaña  Giraldo - 2437631
* **Integrante 3:** Alejandro Cardona Arellano - 2439107

---

## Estructura del Repositorio

* `LogicFusion.rkt`: Código fuente completo del intérprete (especificación léxica, gramática SLLGEN, ambientes, referencias, evaluador, sistema de tipos, estructuras de datos, módulo SAT, bucle REPL y grupo de pruebas con `scan&parse` y `eval-program`).
* `README.md`: Documentación general del lenguaje, sintaxis y semántica.

---

## Características Principales del Lenguaje

### 1. Estructura de un Programa
Todo programa en **LogicFusion** se divide en dos bloques principales:
* `GLOBALS { ... }`: Declaraciones globales de variables mutables, constantes inmutables y procedimientos recursivos.
* `PROGRAM { proc main() { return <expresion> } }`: Punto de entrada y ejecución principal del programa.

### 2. Valores y Sistema de Tipos
* **Valores expresados:** enteros, flotantes, cadenas de caracteres, booleanos (`True`, `False`), procedimientos (clausuras), listas, vectores, diccionarios e instancias `sat`.
* **Valores denotados:** Referencias a valores expresados (`Ref(val)`), permitiendo mutabilidad controlada en memoria.
* **Validación parcial de tipos:**
  * Se verifica la compatibilidad de tipos al declarar una variable o constante (`int`, `float`, `string`, `bool`, `sat`, `list<T>`, `vector<T>`, `dict<K,V>`) y al reasignar su valor con `->`.
  * Los valores enteros asignados a variables `float` se convierten automáticamente a punto flotante.
  * El tipo `void` omite restricciones de tipo, permitiendo almacenar y mutar valores de cualquier tipo dinámicamente.
  * El modificador `const` impide cualquier mutación posterior sobre la variable o estructura de datos.

---

## Especificación Gramatical (BNF)

```bnf
<program>       ::= GLOBALS { {<expression> ;}* } PROGRAM { proc main() { return <expression> } }
                    <a-program (globals body)>

<expression>    ::= <number>
                    <lit-exp (datum)>
                ::= <text>
                    <text-exp (txt)>
                ::= True
                    <true-exp ()>
                ::= False
                    <false-exp ()>
                ::= empty
                    <empty-exp ()>
                ::= ' ( {<expression>}*(,) )
                    <list-exp (exps)>
                ::= [ {<expression>}*(,) ]
                    <vector-exp (exps)>
                ::= { {<expression> : <expression>}*(,) }
                    <dict-exp (keys vals)>
                ::= <fun-primitive> ( {<expression>}*(,) )
                    <primfun-exp (prim args)>
                ::= <identifier> <var-prim>
                    <var-exp (id v-prim)>
                ::= <type-exp> <identifier> = <expression>
                    <var-mut (type id exp)>
                ::= const <type-exp> <identifier> = <expression>
                    <var-inmut (type id exp)>
                ::= ( <expression> <primitive> <expression> )
                    <primapp-exp (exp1 prim exp2)>
                ::= proc <identifier> = lambda ( {<type-exp> <identifier>}*(,) ) { return <expression> }
                    <proc-exp (id types ids body)>
                ::= BLOCK { {<expression> ;}* }
                    <block-exp (exps)>
                ::= LOCALS { {<expression> ;}* } { {<expression> ;}* }
                    <locals-exp (decls exps)>
                ::= for ( <expression> ; <expression> ; <expression> ) { {<expression> ;}* }
                    <for-exp (init-exp cond-exp update-exp body)>
                ::= while ( <expression> ) { {<expression> ;}* }
                    <while-exp (cond-exp body)>
                ::= if ( <expression> ) { <expression> } else { <expression> }
                    <if-exp (test-exp true-exp false-exp)>
                ::= switch <identifier> { {case <expression> : { <expression> }}* default : { <expression> } }
                    <switch-exp (id cases-exps results-exps default-exp)>
                ::= <sat-instance>
                    <sat-exp (inst)>

<sat-instance>  ::= FNC <number> ( <sat-closure> {and <sat-closure>}* )
                    <sat-fnc (n cl1 cls)>
<sat-closure>   ::= ( <sat-literal> {or <sat-literal>}* )
                    <sat-and (lit1 lits)>
<sat-literal>   ::= <number>
                    <sat-or (n)>

<primitive>     ::= + | - | * | / | == | != | > | < | >= | <= | -> | % | and | or

<fun-primitive> ::= longitud | concatenar | print
                ::= empty? | list? | make-list | head | tail | append | ref-list | length
                ::= create-dict | dict? | ref-dict | set-dict | keys | values
                ::= vector? | make-vector | ref-vector | set-vector | append-vector | delete-val-vector | insert-val-vector
                ::= solve | not

<type-exp>      ::= int | float | string | bool | void | sat
                ::= list < <type-exp> >
                ::= vector < <type-exp> >
                ::= dict < <type-exp> , <type-exp> >

<var-prim>      ::= <empty>
                    <simple-var ()>
                ::= ( {<expression>}*(,) )
                    <app-exp (vals)>