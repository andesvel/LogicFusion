# LogicFusion

Intérprete del lenguaje LogicFusion, implementado con SLLGEN en DrRacket. Es el proyecto final de Fundamentos de Lenguajes de Programación (Universidad del Valle, 2026-II, profesor Robinson Duque).

LogicFusion combina los paradigmas funcional e imperativo. Tiene variables y constantes con validación parcial de tipos, listas, vectores, diccionarios, procedimientos recursivos, estructuras de control y soporte para resolver instancias SAT en forma normal conjuntiva (FNC) por búsqueda exhaustiva.

## Integrantes

| Integrante | Rol | GitHub |
|---|---|---|
| Hugart Andrés Estrada Velasco | Líder, Persona 1 | [andesvel](https://github.com/andesvel) |
| Andrés Felipe Narváez Bolaños | *Frente por asignar* | [Andres042](https://github.com/Andres042) |
| Martín Stivensson Álvarez Quintero | *Frente por asignar* | [MartinAlvarez99](https://github.com/MartinAlvarez99) |
| Andrés Mauricio Ramírez Rengifo | *Frente por asignar* | *Por completar* |

## Distribución

### Fase 0: base común (a cargo del líder)

- Repositorio y README.
- Especificación léxica y esqueleto de la gramática: `GLOBALS { ... } PROGRAM { proc main() { ... } }`.
- Ambientes con referencias.
- `value-of-program` básico, aritmética y relacionales, que todos necesitan para probar.

### Frentes

| Persona | Frente | Alcance |
|---|---|---|
| 1 | Variables y tipos | Declaraciones tipadas y `const`, validación al crear y al asignar con `->`, `LOCALS`, `BLOCK`, `print`, `longitud`, `concatenar` |
| 2 | Procedimientos y control | `proc`/`lambda`, clausuras, paso por valor, recursión, `if`/`else`, `switch`, `while`, `for` |
| 3 | Estructuras de datos | Listas, vectores, diccionarios y validación de sus elementos (adendos 5, 6 y 7) |
| 4 | SAT y pruebas | `FNC`, validaciones, `solve`, ejemplos `scan&parse` de cada producción y pruebas de integración |

La sustentación es individual y multiplica la nota: cada integrante debe entender el intérprete completo, no solo su frente.

## Convenciones del lenguaje

El enunciado permite adaptar levemente la sintaxis. Estas decisiones aplican a todo el proyecto y también sirven como justificación en la sustentación.

### Léxico

| Elemento | Convención |
|---|---|
| Identificador | Letra seguida de letras, dígitos, `_` o `?`. No admite `-`, para que `n-1` e `i->1` funcionen. |
| Números | Enteros y flotantes sin signo. El negativo se resuelve en la gramática con `-` unario. |
| Comentarios | `%` y `#` hasta el final de la línea. |
| Strings | Comillas dobles, sin escapes. El token conserva las comillas, así que se quitan al evaluar. |
| Palabras reservadas | Los literales de la gramática (`make-list`, `empty?`, `main`...) no sirven como nombres de variable. |

### Gramática

- **Precedencia, de menor a mayor:** `->`, relacionales, `+ -`, `* /`, `-` unario. Todo asocia a la izquierda, menos `->`.
- **Asignación:** la gramática acepta `expr -> expr`, y el intérprete da error si la izquierda no es un identificador.
- **Paréntesis:** `(e)` agrupa y `(e1, e2, ...)` es una lista. Una lista de un elemento se crea con `make-list(1, empty)`.
- **Secuencias:** `;` separa expresiones y es opcional antes de `}`.
- **Sin `;` después de `}`:** `while`, `for` y las declaraciones `proc`.
- **Con `;` después de `}`:** un `if` o `switch` seguido de otra expresión.
- **Solo a nivel de secuencia:** `return`, `while` y `for`, que no se pueden usar como valor.
- **Mínimos:** `LOCALS` exige al menos una declaración y `BLOCK` al menos una expresión.

### Ambientes

- Cada binding guarda `nombre`, `tipo`, `const?` y `ref`.
- Cada frame se crea primero y se llena en orden, lo que permite recursión y recursión mutua.
- Usar una variable antes de inicializarla da error.
- La búsqueda va del `LOCALS` actual hacia afuera, hasta `GLOBALS`.

### Valores

| Valor | Representación | Se imprime |
|---|---|---|
| `int`, `float`, `string`, `bool` | Valores nativos de Racket | `10`, `3.14`, `hola`, `True` |
| Lista | Lista de Racket | `(1 2 3)` |
| Vector | Dato propio: tipo de elemento y contenido mutable | `[1, 2]` |
| Diccionario | Dato propio: tipos y lista de pares mutable, en orden de inserción | `{a: 1}` |
| Procedimiento | Clausura: parámetros tipados, cuerpo y ambiente | `<proc>` |
| Instancia SAT | Dato propio: `n` y cláusulas | `<sat n>` |
| Sin valor (`print`, `while`, `for`) | Valor interno, sin tipo en el lenguaje | Nada |

- **Tipo dentro del valor:** vectores y diccionarios lo guardan para validar operaciones aunque lleguen como parámetro. Un literal nace sin tipo y lo recibe al declararse.
- **Paso por valor:** los escalares se copian. Vectores y diccionarios comparten el objeto, porque el adendo 7 indica que sus operaciones modifican directamente el vector recibido.
- **Validación de tipos:** al declarar, al asignar y al recibir parámetros. El retorno no se valida y `void` queda exento.

### Decisiones sobre inconsistencias del enunciado

| Caso | Decisión |
|---|---|
| Condiciones de `if`, `while` y `for` | `False` y `0` son falsos. Otro número o `True` es verdadero. Otro tipo da error. |
| `float x = 20` | Se convierte a float. Asignar un float a un `int` da error. |
| `int / int` | Trunca. Con algún float da float. Dividir por 0 da error. |
| `empty?([1,2,3])` | `True` solo con lista vacía y `False` con cualquier otro valor. |
| `nums = make-list(...)` | Se escribe `nums -> make-list(...)`: cambia la variable, no la lista. `=` solo declara. |
| Nombres distintos entre secciones | Se aceptan los dos nombres para que funcionen los ejemplos de ambas partes: `make-dict` = `create-dict`, `append-dict` = `set-dict`, `keys-dict` = `keys`, `values-dict` = `values`. Los diccionarios con valores iniciales se crean con el literal `{k: v}`. |
| Corchetes en operaciones de vector | `delete-val-vector` e `insert-val-vector` aceptan `[...]` y `(...)`. El orden de los argumentos es siempre el del adendo 7: `(v, pos)` y `(v, pos, val)`. |
| `list<void>` | Se permite, como indica el adendo 5. |
| `==` entre tipos | `int` con `float` sí. `bool` con número da error. `switch` también compara strings. |
| `return` dentro de `if` o de un ciclo | Sale del procedimiento. Sin `return`, se retorna la última expresión. |
| Resultado de `solve` | Lista `("satisfactible" (...))` o `("insatisfactible" ())`. |
| Orden de búsqueda de `solve` | `False` primero, con la variable 1 como la más significativa. Puede dar una solución distinta a la del PDF, así que las pruebas verifican que la asignación satisface la fórmula. |

### Pendiente de validar

- Implementar `return` con una continuación de escape (`let/ec`). Todos deben poder justificarla en la sustentación.
- Repartir entre módulos los tipos generados por `sllgen:make-define-datatypes`. Si no funciona, la gramática y `valores.rkt` quedan en un solo archivo.

## Convenciones del repositorio

### Estructura

```text
src/       lexico.rkt, gramatica.rkt, valores.rkt, ambiente.rkt, tipos.rkt, primitivas.rkt, interprete.rkt
tests/     pruebas con raco test
ejemplos/  programas en LogicFusion
```

### Flujo de trabajo

- **Ramas:** `feat/<característica>` o `fix/<problema>` → `dev` → `main`. Nadie trabaja directo en `dev` ni en `main`.
- **Después del merge:** la rama se borra, local y remota.
- **CI:** `raco test tests/` en cada PR.
- **Commits:** en español y atómicos, con un mensaje que explique el porqué. Cada integrante sube su propio trabajo, porque el proyecto exige que la participación sea rastreable.
- **Gramática:** PRs pequeños y frecuentes, con una sección comentada por frente.

### Pruebas

El enunciado solo exige ejemplos `scan&parse` de cada producción. Además, se mantiene un conjunto pequeño de pruebas porque cuatro personas modifican la misma gramática y el mismo intérprete, y un cambio puede romper otro frente sin que se note.

- **Organización:** un archivo por frente en `tests/`, con `rackunit` y programas cortos de LogicFusion como string.
- **Alcance:** 2 o 3 casos normales y 1 o 2 de error por característica, usando `check-exn` en lo que el enunciado exige que falle.
- **Integración:** los ejemplos del enunciado se ejecutan como pruebas, a cargo de la Persona 4.
- **SAT:** se verifica que la asignación satisface la fórmula, sin compararla con la del enunciado.
- **Fuera de alcance:** medir cobertura y probar cada función interna.

## Uso de IA

Las decisiones de diseño y la lógica del intérprete son del equipo. La IA se usa como apoyo para discutir decisiones, entender conceptos e interpretar errores, porque el enunciado sanciona un interpretador generado completamente con IA y cada integrante debe poder defender el código.

## Licencia

© 2026 Integrantes del grupo LogicFusion. Todos los derechos reservados.
