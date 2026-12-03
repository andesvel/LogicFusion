# LogicFusion

Intérprete del lenguaje LogicFusion, implementado con SLLGEN en DrRacket. Es el proyecto final de Fundamentos de Lenguajes de Programación (Universidad del Valle, 2026-II, profesor Robinson Duque).

LogicFusion combina los paradigmas funcional e imperativo. Tiene variables y constantes con validación parcial de tipos, listas, vectores, diccionarios, procedimientos recursivos, estructuras de control y soporte para resolver instancias SAT en forma normal conjuntiva (FNC) por búsqueda exhaustiva.

## Integrantes

| Integrante | Código | Rol | GitHub |
|---|---|---|---|
| Hugart Andrés Estrada Velasco | 2610126 | Líder, variables y tipos | [andesvel](https://github.com/andesvel) |
| Andrés Felipe Narváez Bolaños | 2227685 | Procedimientos y control | [Andres042](https://github.com/Andres042) |
| Martín Stivensson Álvarez Quintero | 2372233 | Estructuras de datos | [MartinAlvarez99](https://github.com/MartinAlvarez99) |
| Andrés Mauricio Ramírez Rengifo | 1926987 | SAT y pruebas | [AndresRami01](https://github.com/AndresRami01) |

## Distribución

### Fase 0: base común (a cargo del líder)

- Repositorio y README.
- Especificación léxica y esqueleto de la gramática: `GLOBALS { ... } PROGRAM { proc main() { ... } }`.
- Ambientes con referencias.
- `value-of-program` básico, aritmética y relacionales, que todos necesitan para probar.

### Frentes

| Integrante | Frente | Alcance |
|---|---|---|
| Andrés Estrada | Variables y tipos | Declaraciones tipadas y `const`, validación al crear y al asignar con `->`, `LOCALS`, `BLOCK`, `print`, `longitud`, `concatenar` |
| Andrés Narváez | Procedimientos y control | `proc`/`lambda`, clausuras, paso por valor, recursión, `if`/`else`, `switch`, `while`, `for` |
| Martín Álvarez | Estructuras de datos | Listas, vectores, diccionarios y validación de sus elementos (adendos 5, 6 y 7) |
| Andrés Ramírez | SAT y pruebas | `FNC`, validaciones, `solve`, ejemplos `scan&parse` de cada producción y pruebas de integración |

La sustentación es individual y multiplica la nota: cada integrante debe entender el intérprete completo, no solo su frente.

## Convenciones del lenguaje

El enunciado permite adaptar levemente la sintaxis. Estas decisiones aplican a todo el proyecto y también sirven como justificación en la sustentación.

### Léxico

| Elemento | Convención |
|---|---|
| Identificador | Letra seguida de letras, dígitos, `_` o `?`. No admite `-`, para que `i->1` funcione. |
| Números | Enteros y flotantes, con el signo negativo en el léxico (`-5`, `-2.5`), como en los intérpretes del curso. Por eso la resta lleva espacios: `(n - 1)`. Sin ellos, `(n -1)` da error de sintaxis. |
| Comentarios | `%` y `#` hasta el final de la línea. |
| Strings | Comillas dobles, sin escapes. El token conserva las comillas, así que se quitan al evaluar. |
| Palabras reservadas | Los literales de la gramática (`make-list`, `empty?`, `main`...) no sirven como nombres de variable. |

### Gramática

La gramática sigue la plantilla de los intérpretes del curso.

- **Operaciones binarias:** siempre entre paréntesis, `(e1 op e2)`, como `primitiva-binaria` en clase. No hay precedencia: `((base * height) / 2)`.
- **Módulo y lógicas:** el módulo es `(a mod b)`, porque `%` marca comentarios. `<>` es un alias de `!=`. `and` y `or` son binarias, `(p and q)`, y cortocircuitan: el segundo operando solo se evalúa si hace falta. `not(p)` es una función. Las tres solo aceptan booleanos.
- **`print`:** `print(e1, e2, ...)` muestra los argumentos en una línea y retorna `void`.
- **Paréntesis:** `(e)` agrupa, `(e1 op e2)` es una operación y `(e1, e2, ...)` es una lista. Una lista de un elemento se crea con `make-list(1, empty)`.
- **Condiciones:** `if` y `while` reciben una expresión, así que `if (edad >= 18) { ... }` y `while (count <= max_num) { ... }` se escriben igual que en el enunciado. En `for`, la condición lleva sus propios paréntesis: `for (i -> 1; (i <= num); i -> (i + 1)) { ... }`.
- **Argumentos:** una operación usada como argumento lleva sus paréntesis: `factorial((n - 1))`.
- **Asignación:** `identificador -> expresion`.
- **Secuencias:** toda expresión de un cuerpo termina en `;`, incluidas las que cierran con `}`, como `if`, `while`, `for`, `BLOCK` y `LOCALS`. Todas las declaraciones también terminan en `;`, incluidas las `proc`.
- **`return`:** solo como última expresión de un cuerpo o de una rama de `if`, como en todos los ejemplos del enunciado. Devuelve el valor de su expresión y no hace salida temprana.
- **Mínimos:** la gramática exige al menos una declaración en `LOCALS` y al menos una expresión en `BLOCK`.
- **Interfaz:** se usan los nombres de la plantilla del curso: `scan&parse`, `just-scan` e `interpretador`, este último con `sllgen:make-rep-loop`.

Diferencias con los ejemplos del enunciado, todas por las operaciones entre paréntesis o por el `;` obligatorio:

| Enunciado | LogicFusion |
|---|---|
| `return x * x;` | `return (x * x);` |
| `area -> base * height / 2;` | `area -> ((base * height) / 2);` |
| `for (i -> 1; i <= num; i -> i + 1) { ... }` | `for (i -> 1; (i <= num); i -> (i + 1)) { ... };` |
| `proc square = lambda (int x) { ... }` | `proc square = lambda (int x) { ... };` |

### Ambientes

- Cada binding guarda `nombre`, `tipo`, `const?` y `ref`.
- Cada ambiente extendido se crea primero y se llena en orden, lo que permite recursión y recursión mutua.
- Usar una variable antes de inicializarla da error.
- La búsqueda va del `LOCALS` actual hacia afuera, hasta `GLOBALS`.

### Valores

| Valor | Representación | Se imprime |
|---|---|---|
| `int`, `float`, `string`, `bool` | Valores nativos de Racket | `10`, `3.14`, `"hola"`, `True` |
| Lista | Lista de Racket | `(1 2 3)` |
| Vector | Dato propio: tipo de elemento y contenido mutable | `[1, 2]` |
| Diccionario | Dato propio: tipos y lista de pares mutable, en orden de inserción | `{a: 1}` |
| Procedimiento | Clausura: parámetros tipados, cuerpo y ambiente | `<proc>` |
| Instancia SAT | Dato propio: `n` y cláusulas | `FNC 2 ((1 or 2) and (-1 or -2))` |
| Sin valor (`->`, `print`, `while`, `for`, `main` vacío) | Símbolo interno `void`, sin tipo en el lenguaje | `void` |

La tabla muestra el resultado de un programa. Con `print`, los textos salen sin comillas y las listas con comas: `hola`, `(1, 2, 3)`.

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
| `==` entre tipos | `int` con `float` sí: `(1 == 1.0)` es `True`. Entre tipos distintos, como `bool` y número, da `False` sin error. `switch` sí da error al comparar `bool` con número, y también compara strings. |
| `>`, `<`, `>=`, `<=` con `bool` | Dan error: solo comparan números (`int` y `float`). Los `bool` se comparan con `==` y `!=`. |
| `return` dentro de `if` | Solo como última expresión de cada rama, como en el factorial del enunciado. Sin `return`, se retorna la última expresión. |
| Resultado de `solve` | Lista `(satisfactible (False True ...))` o `(insatisfactible ())`, como en el enunciado. |
| Orden de búsqueda de `solve` | `False` primero, con la variable 1 como la más significativa. Puede dar una solución distinta a la del PDF, así que las pruebas verifican que la asignación satisface la fórmula. |

## Convenciones del repositorio

### Estructura

```text
interpretador.rkt  intérprete completo en un solo archivo, como en el curso, con una sección por frente
tests/             pruebas con raco test
```

`interpretador.rkt` no llama a `(interpretador)` al cargarse, para que las pruebas puedan requerirlo. El bucle se inicia desde el REPL de DrRacket.

### Flujo de trabajo

- **Ramas:** `feat/<característica>` o `fix/<problema>` → `dev` → `main`. Nadie trabaja directo en `dev` ni en `main`.
- **Después del merge:** la rama se borra, local y remota.
- **CI:** `raco test tests/` en cada PR.
- **Commits:** en español y atómicos, con un mensaje que explique el porqué. Cada integrante sube su propio trabajo, porque el proyecto exige que la participación sea rastreable.
- **Archivo único:** cada frente trabaja en su sección de `interpretador.rkt`, con PRs pequeños y frecuentes para evitar conflictos.

### Pruebas

El enunciado solo exige ejemplos `scan&parse` de cada producción. Además, se mantiene un conjunto pequeño de pruebas porque cuatro personas modifican la misma gramática y el mismo intérprete, y un cambio puede romper otro frente sin que se note.

- **Organización:** un archivo por frente en `tests/`, con `rackunit` y programas cortos de LogicFusion como string.
- **Alcance:** 2 o 3 casos normales y 1 o 2 de error por característica, usando `check-exn` en lo que el enunciado exige que falle.
- **Integración:** los programas de ejemplo del enunciado se ejecutan como pruebas en `tests/enunciado-test.rkt`.
- **SAT:** se verifica que la asignación satisface la fórmula, sin compararla con la del enunciado.
- **Fuera de alcance:** medir cobertura y probar cada función interna.

## Uso de IA

Las decisiones de diseño son del equipo y cada integrante debe poder defender el código, porque el enunciado sanciona un interpretador generado completamente con IA. La IA se usó para discutir decisiones, entender conceptos, interpretar errores y revisar el avance. También escribió partes puntuales a pedido del equipo: los ejemplos `scan&parse`, las pruebas de `tests/` y algunas primitivas. El detalle está en la declaración de uso de IA al inicio de `interpretador.rkt`.

## Licencia

© 2026 Integrantes del grupo LogicFusion. Todos los derechos reservados.
