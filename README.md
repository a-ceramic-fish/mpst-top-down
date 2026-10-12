# Abstract

This artifact contains four programs based on the companion paper:

> *What is a Good Projection?*
> *Correctness and Separation Results of End-Point Projections*
> Jake Masters and Nobuko Yoshida

The four programs are as follows:

1. `balanced` - Scala program that checks global types for the properties balanced, weak balanced, send balanced and receive balanced, according to Thm. 3.22.

2. `global-language` - Scala program deciding if a word is in the trace of a global type in linear space w.r.t. the word, according to Thm. 2.19.

3. `projection` - Scala program deciding typing judgement instances between sessions and directed mixed choice global types with the plain inductive projection, full induction projection, plain coinductive projection and full coinductive projection, according to Rem. 5.1.

4. `serialisation.hs` - Haskell program implementing the serialisation algorithm from Thm. 4.19 that removes parallel composition from global types.

The artifact is archived on Zenodo at
[doi:10.5281/zenodo.23232673](https://doi.org/10.5281/zenodo.23232673)
(version 1.0.0).

The artifact is MIT-licensed (see the [License section](#license)).

# List of Claims

| Claim | Artifact component | Evaluated by |
|---|---|---|
|For all global types $G$, $\text{Tr}(G)$ is context-sensitive (Thm. 3.22)| `global-lanugage` | This is a deterministic linear space decision procedure for $\text{Tr}(G)$. |
|Balanced, weak balanced, $p$-send/receive balanced can be decided efficiently| `balanced` | This checks each of the balanced properties with time complexity on global type graphs as indicated in Thm. 3.22 |
| Plain inductive projection has time complexity $O(\|G\|\text{log}\|G\|)$ (Fig. 5.a) | `projection` | The implementation of the plain inductive projection has the specified complexity. |
| Plain coinductive projection has time complexity $O({\|G\|}^2)$ (Fig. 5.a) | `projection` | The implementation of the plain coinductive projection has the specified complexity. |
| Full inductive projection has time complexity $O(\|G\|\text{log}^2\|G\|)$ (Fig. 5.a) | `projection` | The implementation of the full inductive projection has the specified complexity. |
| Full coinductive projection has time complexity $O(\|G\|2^{\|G\|})$ (Fig. 5.a) | `projection` | The implementation of the full coinductive projection has the specified complexity. |
|There is an algorithm taking a projectable (w.r.t. a coinductive projection) global type that returns a bisimilar global type without parallel composition constructors that has the same projections (Thm. 4.19) | `serialisation.hs` | The function `serial` implements this algorithm. |
| The use of directed mixed choice global types adds no further complexity over standard global types (Rem. 5.1) | `projection` | The projections are implemented for directed mixed choice global types. |
|Type judgement for the standard projections is decidable (Section 7) | `projection` | This program implements type judgement checking. |

# Download and Installation

We recommend using the VirtualBox virtual machine provided.

- Username : `ubuntu`
- Password : `ubuntu`

There are known issues with VirtualBox on Macs;
if using a Mac, we recommend a [native installation](#native-installation).

## Software Requirements

- **VirtualBox** : Version 7.1 is recommended.

If using native installation instead, then:

- **Java Development Kit (JDK)** : Version 17 is known to work.

- **Simple Build Tool (SBT)** : Version 1.13.0 is known to work.

- **Glasgow Haskell Compiler (GHC)** : Version 9.0.1 is known to work.

## Native Installation

Assuming that the JDK and SBT have been installed:

`balanced` is built by navigating to the folder `balanced/` and running the command

```
> sbt stage
```

The executable binary file will be found in `balanced/target/universal/stage/bin/balanced`

`global-language` is built by navigating to the folder `global-language/` and running the command

```
> sbt stage
```

The executable binary file will be found in `global-language/target/universal/stage/bin/global-language`

`projection` is built by navigating to the folder `projection/` and running the command

```
> sbt stage
```

The executable binary file will be found in `projection/target/universal/stage/bin/projection`

## Virtual Machine Directory Layout

```
balanced/                                      balanced sbt project
|-- src/main/scala/
    |-- balanced.scala                         global types and algorithms for balanced checking
    |-- Main.scala                             the command-line interface
    |-- parser.scala                           parser
|-- target/universal/stage/bin/balanced        executable binary file
|-- examples/
    |-- map-reduce-5                           global type file
    |-- mp-workers-5                           global type file
    |-- recursive-two-buyers                   global type file
|-- build.sbt                                  configurations for Simple Build Tool
global-language/                               global-language sbt project
|-- src/main/scala/
    |-- global-language.scala                  global types and algorithms for deciding their languages
    |-- Main.scala                             the command-line interface
    |-- parser.scala                           parser
|-- target/universal/stage/bin/global-language executable binary file
|-- examples/
    |-- g1                                     global type file
    |-- g2                                     global type file
    |-- g3                                     global type file
|-- build.sbt                                  configurations for Simple Build Tool
projection/                                    projection sbt project
|-- src/main/scala/
    |-- projection.scala                       global types, local types, processes, projections and type checking
    |-- Main.scala                             the command-line interface
    |-- parser.scala                           parser
|-- target/universal/stage/bin/balanced        executable binary file
|-- examples/
    |-- CoinductiveRecursiveMapReduce2.global  global type file
    |-- IndependentMultipartyWorkers2.global   global type file
    |-- IndependentMultipartyWorkers2.session  session file
    |-- IndependentMultipartyWorkers3.global   global type file
    |-- IndependentMultipartyWorkers3.session  session file
    |-- OAuth2.global                          global type file
    |-- OAuth2.session                         session file
    |-- RecursiveMapReduce2.global             global type file
    |-- RecursiveMapReduce2.session            session file
    |-- RecursiveMapReduce3.global             global type file
    |-- RecursiveMapReduce3.session            session file
    |-- RecursiveTwo-Buyers.global             global type file
    |-- RecursiveTwo-Buyers.session            session file
    |-- RecursiveTwo-BuyersAlt.session         session file
    |-- SendBalancedOddEven.global             global type file
    |-- SendBalancedOddEven.session            session file
    |-- Timeout.global                         global type file
    |-- Timeout.session                        session file
    |-- TwoClients.global                      global type file
    |-- TwoClients.session                     session file
|-- build.sbt                                  configurations for Simple Build Tool
serialisation.hs                               Haskell file containing data type for global types and serialisation algorithm
LICENSE.md                                     MIT license
README.md                                      this file
```

The executable binary files are on the system path of the provided virtual machine.
This is not be the case for a native installation.

# Balanced

## Usage

On the virtual machine, this program can be called via the command `balanced` as follows:

```
> balanced <global-type>
```
where `global-type` is a well-formed and closed global type with the syntax in [Syntax](#syntax-1).

Alternatively, `balanced` can read global types from files as follows:

```
> balanced -f <global-type-file-name>
```

On a native installation, the program can be called from the `balanced/` directory by

```
> target/universal/stage/bin/balanced <global-type>
```

Alternatively,

```
> target/universal/stage/bin/balanced -f <global-type-file-name>
```

### Syntax

Identifiers are given by the regex `[a-z0-9_'<>]+`.
Roles (`ROLE`) and message labels (`LAB`) are parsed as identifiers.
Note that message `m` with payload of type `S` can be written as `m<S>`.

The grammar for global types is as follows:

$$
\begin{array}{rcl}
G & ::= & END | RECVAR | REC | PAR | COMM
\\
END & ::= & end
\\
RECVAR & ::= & t[a-z0-9\_']*
\\
REC & ::= & mu\ RECVAR\ .\ G
\\
PAR & ::= & (\ G\ ||\ G\ )
\\
COMM & ::= & @\ ROLE\ \to\ ROLE\ :\ \{\ LAB\ .\ G,\ \dots,\ LAB\ .\ G\ \}
\end{array}
$$

## Examples

### Virtual Machine

Navigate to `balanced/examples`.

```
> balanced -f map-reduce-5
```

Expected Output:

```
Balanced:
true
Weak Balanced:
true
Send Balanced
true
Receive Balanced
true
```

```
> balanced -f mp-workers-5
```

Expected Output:

```
Balanced:
true
Weak Balanced:
true
Send Balanced
true
Receive Balanced
true
```

```
balanced -f recursive-two-buyers
```

Expected Output:

```
Balanced:
false
Weak Balanced:
true
Send Balanced
true
Receive Balanced
false
p_0-Receive Balanced
true
p_2-Receive Balanced
false
p_1-Receive Balanced
true
```

### Native Installation

Navigate to `balanced/`.

```
> target/universal/stage/bin/balanced -f examples/map-reduce-5
```

Expected Output:

```
Balanced:
true
Weak Balanced:
true
Send Balanced
true
Receive Balanced
true
```

```
> target/universal/stage/bin/balanced -f examples/mp-workers-5
```

Expected Output:

```
Balanced:
true
Weak Balanced:
true
Send Balanced
true
Receive Balanced
true
```

```
target/universal/stage/bin/balanced -f examples/recursive-two-buyers
```

Expected Output:

```
Balanced:
false
Weak Balanced:
true
Send Balanced
true
Receive Balanced
false
p_0-Receive Balanced
true
p_2-Receive Balanced
false
p_1-Receive Balanced
true
```

## What errors look like

If there are no parameters or no parameters following the file flag `-f`,
then the following message will display:

```
Illegal command line: more arguments expected
```

If the file flag `-f` is followed by an invalid path, then the following message will display:

```
Invalid path
```

If the provided global type string cannot be parsed, then the following message will display:

```
Type cannot be parsed
```

If the provided global type is not closed or is not well-formed, then the following message will display:

```
Type is not closed or not well-formed
```

# Global Language

## Usage

On the virtual machine, this program can be called via the command `global-language` as follows:

```
> global-language <global-type> [message...]
```
where `global-type` is a well-formed and closed global type
and `[message..]` is a sequence of transition labels,
both with the syntax in [Syntax](#syntax-2).

Alternatively, `global-language` can read global types from files as follows:

```
> global-language -f <global-type-file-name> [message...]
```

On a native installation, the program can be called from the `global-language/` directory by

```
> target/universal/stage/bin/global-language <global-type> [message...]
```

Alternatively,

```
> target/universal/stage/bin/global-language -f <global-type-file-name> [message...]
```

### Syntax

Identifiers are given by the regex `[a-z0-9_'<>]+`.
Roles (`ROLE`) and message labels (`LAB`) are parsed as identifiers.
Note that message `m` with payload of type `S` can be written as `m<S>`.

The grammar for global types is as follows:

$$
\begin{array}{rcl}
G & ::= & END | RECVAR | REC | PAR | COMM
\\
END & ::= & end
\\
RECVAR & ::= & t[a-z0-9\_']*
\\
REC & ::= & mu\ RECVAR\ .\ G
\\
PAR & ::= & (\ G\ ||\ G\ )
\\
COMM & ::= & @\ ROLE\ \to\ ROLE\ :\ \{\ LAB\ .\ G,\ \dots,\ LAB\ .\ G\ \}
\end{array}
$$

The grammar for transition labels is as follows:

$$
\begin{array}{rcl}
\alpha & ::= & ROLE\ \to\ ROLE\ :\ LAB
\end{array}
$$

## Examples

### Virtual Machine

Navigate to `global-language/examples`.

The file `g1` denotes the global type:
$$
\mu\,t\,.\,p\to q\,:\left\{
\begin{array}{l}
m\,.\,r\to s\,:\{m''\,.\,t\},
\\
m'\,.\,r\to s\,:\{m''\,.\,t\}
\end{array}
\right\}
$$

The file `g2` denotes the global type:
$$
\mu\,t\,.\,p\to q\,:\left\{
\begin{array}{l}
m\,.\,t,
\\
m'\,.\,t
\end{array}
\right\}\,
||\,
\mu\,t\,.\,r\to s\,:\{m''\,.\,t\}
$$

Both `g1` and `g2` share the trace language given by the regular expression:
$$
(p\to q\,:\,m\ +\ p\to q\,:\,m'\ +\ r\to s\ :\ m'')*
$$

The file `g3` denotes the global type:
$$
\mu\,t\,.\,p\to q\,:\left\{
\begin{array}{l}
m\,.\,r\to s\,:\{m''\,.\,t\},
\\
m'\,.\,r\to s\,:\{m''\,.\,t,\,m'''\,.\,t\}
\end{array}
\right\}\,||\,
\mu\,t\,.\,p'\to q'\,:\left\{
\begin{array}{l}
m\,.\,r'\to s'\,:\{m''\,.\,t\},
\\
m'\,.\,r'\to s'\,:\{m''\,.\,t,\,m'''\,.\,t\}
\end{array}
\right\}
$$

`g3` has trace language
in the alphabet
$\{p\to q\,:\,m\ ,p\to q\,:\,m'\ ,p'\to q'\,:\,m\ ,p'\to q'\,:\,m'\ ,
r\to s\,:\,m''\ ,r\to s\,:\,m''\ ,r'\to s'\,:\,m''\ ,r'\to s'\,:\,m'''\ ,
\}$
with all words $w$ such that:
for all prefixes $w'(r\to s\,:\,m'')$ of $w$,
let $n$ be the number of occurrences of $p\to q\,:\,m$
or $p\to q\,:\,m'$
in $w'$ and
let $n'$ be the number of occurrences of $r\to s\,:\,m''$
or $r\to s\,:\,m''$
in $w'$, then
$n' < n$ and the occurrence of $p\to q\,:\,m$
or $p\to q\,:\,m'$ with index $n'$ (starting from $0$)
is $p\to q\,:\,m'$;
for all prefixes $w'(r'\to s'\,:\,m'')$ of $w$,
let $n$ be the number of occurrences of $p'\to q'\,:\,m$
or $p'\to q'\,:\,m'$
in $w'$ and
let $n'$ be the number of occurrences of $r'\to s'\,:\,m''$
or $r'\to s'\,:\,m''$
in $w'$, then
$n' < n$ and the occurrence of $p'\to q'\,:\,m$
or $p'\to q'\,:\,m'$ with index $n'$ (starting from $0$)
is $p'\to q'\,:\,m'$.

This language is not context-free, as proven in Thm. 2.19.

```
> global-language -f g1
```

Expected Output:

```
G = mu t . @ p -> q :{
    m . @ r -> s :{ m'' . t },
    m' . @ r -> s :{ m'' . t }
}
w =
w is in Tr(G)
```

```
> global-language -f g1 "p -> q : m" "r -> s : m''"
```

Expected Output:

```
G = mu t . @ p -> q :{
    m . @ r -> s :{ m'' . t },
    m' . @ r -> s :{ m'' . t }
}
w = ( p -> q : m )( r -> s : m'' )
w is in Tr(G)
```

```
> global-language -f g1 "p -> q : m''"
```

Expected Output:

```
G = mu t . @ p -> q :{
    m . @ r -> s :{ m'' . t },
    m' . @ r -> s :{ m'' . t }
}
w = ( p -> q : m'' )
w is not in Tr(G)
```

```
> global-language -f g1 "r -> s : m''" "r -> s : m''" "r -> s : m''" "r -> s : m''" "r -> s : m''" "r -> s : m''"
```

Expected Output:

```
G = mu t . @ p -> q :{
    m . @ r -> s :{ m'' . t },
    m' . @ r -> s :{ m'' . t }
}
w = ( r -> s : m'' )( r -> s : m'' )( r -> s : m'' )( r -> s : m'' )( r -> s : m'' )( r -> s : m'' )
w is in Tr(G)
```

Note that the time to run the above example scales exponentially with the number of `"r -> s : m''"` in the word,
although the space scales linearly.

This is not the case below, where the time also scales linearly.

```
> global-language -f g2 "r -> s : m''" "r -> s : m''" "r -> s : m''" "r -> s : m''" "r -> s : m''" "r -> s : m''"
```

Expected Output:

```
G = (
    mu t . @ p -> q :{
        m . t,
        m' . t
    }
    ||
    mu t . @ r -> s :{ m'' . t }
)
w = ( r -> s : m'' )( r -> s : m'' )( r -> s : m'' )( r -> s : m'' )( r -> s : m'' )( r -> s : m'' )
w is in Tr(G)
```

### Native Installation

Navigate to `global-language/`.

The file `examples/g1` denotes the global type:
$$
\mu\,t\,.\,p\to q\,:\left\{
\begin{array}{l}
m\,.\,r\to s\,:\{m''\,.\,t\},
\\
m'\,.\,r\to s\,:\{m''\,.\,t\}
\end{array}
\right\}
$$

The file `examples/g2` denotes the global type:
$$
\mu\,t\,.\,p\to q\,:\left\{
\begin{array}{l}
m\,.\,t,
\\
m'\,.\,t
\end{array}
\right\}\,
||\,
\mu\,t\,.\,r\to s\,:\{m''\,.\,t\}
$$

Both `examples/g1` and `examples/g2` share the trace language given by the regular expression:
$$
(p\to q\,:\,m\ +\ p\to q\,:\,m'\ +\ r\to s\ :\ m'')*
$$

The file `examples/g3` denotes the global type:
$$
\mu\,t\,.\,p\to q\,:\left\{
\begin{array}{l}
m\,.\,r\to s\,:\{m''\,.\,t\},
\\
m'\,.\,r\to s\,:\{m''\,.\,t,\,m'''\,.\,t\}
\end{array}
\right\}\,||\,
\mu\,t\,.\,p'\to q'\,:\left\{
\begin{array}{l}
m\,.\,r'\to s'\,:\{m''\,.\,t\},
\\
m'\,.\,r'\to s'\,:\{m''\,.\,t,\,m'''\,.\,t\}
\end{array}
\right\}
$$

`examples/g3` has trace language
in the alphabet
$\{p\to q\,:\,m\ ,p\to q\,:\,m'\ ,p'\to q'\,:\,m\ ,p'\to q'\,:\,m'\ ,
r\to s\,:\,m''\ ,r\to s\,:\,m''\ ,r'\to s'\,:\,m''\ ,r'\to s'\,:\,m'''\ ,
\}$
with all words $w$ such that:
for all prefixes $w'(r\to s\,:\,m'')$ of $w$,
let $n$ be the number of occurrences of $p\to q\,:\,m$
or $p\to q\,:\,m'$
in $w'$ and
let $n'$ be the number of occurrences of $r\to s\,:\,m''$
or $r\to s\,:\,m''$
in $w'$, then
$n' < n$ and the occurrence of $p\to q\,:\,m$
or $p\to q\,:\,m'$ with index $n'$ (starting from $0$)
is $p\to q\,:\,m'$;
for all prefixes $w'(r'\to s'\,:\,m'')$ of $w$,
let $n$ be the number of occurrences of $p'\to q'\,:\,m$
or $p'\to q'\,:\,m'$
in $w'$ and
let $n'$ be the number of occurrences of $r'\to s'\,:\,m''$
or $r'\to s'\,:\,m''$
in $w'$, then
$n' < n$ and the occurrence of $p'\to q'\,:\,m$
or $p'\to q'\,:\,m'$ with index $n'$ (starting from $0$)
is $p'\to q'\,:\,m'$.

This language is not context-free, as proven in Thm. 2.19.

```
> target/universal/stage/bin/global-language -f examples/g1
```

Expected Output:

```
G = mu t . @ p -> q :{
    m . @ r -> s :{ m'' . t },
    m' . @ r -> s :{ m'' . t }
}
w =
w is in Tr(G)
```

```
> target/universal/stage/bin/global-language -f examples/g1 "p -> q : m" "r -> s : m''"
```

Expected Output:

```
G = mu t . @ p -> q :{
    m . @ r -> s :{ m'' . t },
    m' . @ r -> s :{ m'' . t }
}
w = ( p -> q : m )( r -> s : m'' )
w is in Tr(G)
```

```
> target/universal/stage/bin/global-language -f examples/g1 "p -> q : m''"
```

Expected Output:

```
G = mu t . @ p -> q :{
    m . @ r -> s :{ m'' . t },
    m' . @ r -> s :{ m'' . t }
}
w = ( p -> q : m'' )
w is not in Tr(G)
```

```
> target/universal/stage/bin/global-language -f examples/g1 "r -> s : m''" "r -> s : m''" "r -> s : m''" "r -> s : m''" "r -> s : m''" "r -> s : m''"
```

Expected Output:

```
G = mu t . @ p -> q :{
    m . @ r -> s :{ m'' . t },
    m' . @ r -> s :{ m'' . t }
}
w = ( r -> s : m'' )( r -> s : m'' )( r -> s : m'' )( r -> s : m'' )( r -> s : m'' )( r -> s : m'' )
w is in Tr(G)
```

Note that the time to run the above example scales exponentially with the number of `"r -> s : m''"` in the word,
although the space scales linearly.

This is not the case below, where the time also scales linearly.

```
> target/universal/stage/bin/global-language -f examples/g2 "r -> s : m''" "r -> s : m''" "r -> s : m''" "r -> s : m''" "r -> s : m''" "r -> s : m''"
```

Expected Output:

```
G = (
    mu t . @ p -> q :{
        m . t,
        m' . t
    }
    ||
    mu t . @ r -> s :{ m'' . t }
)
w = ( r -> s : m'' )( r -> s : m'' )( r -> s : m'' )( r -> s : m'' )( r -> s : m'' )( r -> s : m'' )
w is in Tr(G)
```

## What errors look like

If there are no parameters or no parameters following the file flag `-f`,
then the following message will display:

```
Illegal command line: more arguments expected
```

If the file flag `-f` is followed by an invalid path, then the following message will display:

```
Invalid path
```

If the provided global type string cannot be parsed, then the following message will display:

```
Type cannot be parsed
```

If the provided global type is not closed or is not well-formed, then the following message will display:

```
Type is not closed or not well-formed
```

If the provided word cannot be parsed, the the following message will display:

```
Word cannot be parsed
```

# Projection

## Usage

On the virtual machine, this program can be called via the command `global-language` as follows:

```
> projection <global-type> <session>
```
where `global-type` is a well-formed and closed directed mixed choice global type
and `session` is a directed mixed choice session,
both with the syntax in [Syntax](#syntax-3).

Alternatively, `projection` can read global types from files as follows:

```
> projection -f <global-type-file-name> <session>
```

```
> projection <global-type> -f <session-file-name>
```

```
> projection -f <global-type-file-name> -f <session-file-name>
```

On a native installation, the program can be called from the `projection/` directory by

```
> target/universal/stage/bin/projection <global-type> <session>
```

Alternatively,

```
> target/universal/stage/bin/projection -f <global-type-file-name> <session>
```

```
> target/universal/stage/bin/projection <global-type> -f <session-file-name>
```

```
> target/universal/stage/bin/projection -f <global-type-file-name> -f <session-file-name>
```

### Syntax

Identifiers are given by the regex `[a-z0-9_']+`.
Roles (`ROLE`) and message labels (`LAB`) are parsed as identifiers.
Basic types/sorts are either `Int`, `Bool`, `String` or `Unit`.
Label `m` with payload type `S` (`MESS`) is written `m<S>`
or, if `S` is `Unit`, simply `m`.

The grammar for global types is as follows:

$$
\begin{array}{rcl}
G & ::= & END | RECVAR | REC | PAR | COMM
\\
END & ::= & end
\\
RECVAR & ::= & t[a-z0-9\_']*
\\
REC & ::= & mu\ RECVAR\ .\ G
\\
PAR & ::= & (\ G\ ||\ G\ )
\\
COMM & ::= & Sum\ \{\ ROLE\ \to\ ROLE\ :\ MESS\ .\ G,\ \dots,\ ROLE\ \to\ ROLE\ :\ MESS\ .\ G\ \}
\end{array}
$$

The grammar for expressions is as follows:

$$
\begin{array}{rcl}
EXPR &::=& EXPRVAR | VALUE | ADD | SUB | EQ | INEQ | NEG
\\
EXPRVAR &::=& x[a-z0-9\_']*
\\
VALUE&::=& true|false|n|'[a-z0-9\_]+'|()
\\
ADD&::=&(\ EXPR\ +\ EXPR\ )
\\
SUB&::=&(\ EXPR\ -\ EXPR\ )
\\
EQ&::=&(\ EXPR\ =\ EXPR\ )
\\
INEQ&::=&(\ EXPR\ <\ EXPR\ )
\\
NEG&::=&neg\ EXPR
\end{array}
$$

The grammar for processes is as follows:

$$
\begin{array}{rcl}
PROC &::=& NIL | PROCVAR | PROCREC | COND | SUM
\\
NIL &::=& 0
\\
PROCVAR &::=& X[a-z0-9\_']*
\\
PROCREC &::=& mu\ PROCVAR\ .\ PROC
\\
COND &::=& if\ EXPR\ then\ PROC\ else\ PROC
\\
PREFIX &::=& ROLE!<EXPR> | ROLE?(EXPRVAR)
\\
SUM &::=& (\ PREFIX\ .\ PROC\ +\ \dots\ +\ PREFIX\ .\ PROC\ )
\end{array}
$$

The grammar for sessions is as follows:

$$
\begin{array}{rcl}
SESS &::=& ROLE\ :\ PROC,\ \dots,\ ROLE\ :\ PROC
\end{array}
$$

## Examples

### Virtual Machine

Navigate to `projection/examples` or append the file path as necessary.

The example global type and session files are listed in [Virtual Machine Directory Layout](#virtual-machine-directory-layout).

```
> projection -f OAuth2.global -f OAuth2.session
```

Expected output:

```
Projection : plain coinductive
Failure
Projection : full coinductive
Success
Projection : plain inductive
Failure
Projection : full inductive
Success
```

We present a table stating which example global types are projectable with each projection:

||Plain Inductive|Full Inductive|Plain Coinductive|Full Coinductive|
|---|---|---|---|---|
|`CoinductiveRecursiveMapReduce2.global`|No|No|No|Yes
|`IndependentMultipartyWorkers2.global`|No|Yes|No|Yes
|`IndependentMultipartyWorkers3.global`|No|Yes|No|Yes
|`OAuth2.global`|No|Yes|No|Yes
|`RecursiveMapReduce2.global`|No|Yes|No|Yes
|`RecursiveMapReduce3.global`|No|Yes|No|Yes
|`RecursiveTwo-Buyers.global`|No|No|No|Yes
|`SendBalancedOddEven.global`|No|No|No|Yes
|`Timeout.global`|No|Yes|No|Yes
|`TwoClients.global`|Yes|Yes|Yes|Yes

We present a table stating which global types can type each session (assuming projectability):

|Session|Global types|
|---|---|
|`IndependentMultipartyWorkers2.session`|`IndependentMultipartyWorkers2.global`|
|`IndependentMultipartyWorkers3.session`|`IndependentMultipartyWorkers3.global`|
|`OAuth2.session`|`OAuth2.global`|
|`RecursiveMapReduce2.session`|`RecursiveMapReduce2.global` and `CoinductiveRecursiveMapReduce2.global`|
|`RecursiveMapReduce3.session`|`RecursiveMapReduce3.global`|
|`RecursiveTwo-Buyers.session`|`RecursiveTwo-Buyers.global`|
|`RecursiveTwo-BuyersAlt.session`|`RecursiveTwo-Buyers.global`|
|`SendBalancedOddEven.session`|`SendBalancedOddEven.global`|
|`Timeout.session`|`Timeout.global`|
|`TwoClients.session`|`TwoClients.global`|

### Native Installation

Navigate to `projection/`.

The example global type and session files are listed in [Virtual Machine Directory Layout](#virtual-machine-directory-layout).

```
> target/universal/stage/bin/projection -f examples/OAuth2.global -f examples/OAuth2.session
```

Expected output:

```
Projection : plain coinductive
Failure
Projection : full coinductive
Success
Projection : plain inductive
Failure
Projection : full inductive
Success
```

We present a table stating which example global types are projectable with each projection:

||Plain Inductive|Full Inductive|Plain Coinductive|Full Coinductive|
|---|---|---|---|---|
|`examples/CoinductiveRecursiveMapReduce2.global`|No|No|No|Yes
|`examples/IndependentMultipartyWorkers2.global`|No|Yes|No|Yes
|`examples/IndependentMultipartyWorkers3.global`|No|Yes|No|Yes
|`examples/OAuth2.global`|No|Yes|No|Yes
|`examples/RecursiveMapReduce2.global`|No|Yes|No|Yes
|`examples/RecursiveMapReduce3.global`|No|Yes|No|Yes
|`examples/RecursiveTwo-Buyers.global`|No|No|No|Yes
|`examples/SendBalancedOddEven.global`|No|No|No|Yes
|`examples/Timeout.global`|No|Yes|No|Yes
|`examples/TwoClients.global`|Yes|Yes|Yes|Yes

We present a table stating which global types can type each session (assuming projectability):

|Session|Global types|
|---|---|
|`examples/IndependentMultipartyWorkers2.session`|`examples/IndependentMultipartyWorkers2.global`|
|`examples/IndependentMultipartyWorkers3.session`|`examples/IndependentMultipartyWorkers3.global`|
|`examples/OAuth2.session`|`examples/OAuth2.global`|
|`examples/RecursiveMapReduce2.session`|`examples/RecursiveMapReduce2.global` and `examples/CoinductiveRecursiveMapReduce2.global`|
|`examples/RecursiveMapReduce3.session`|`examples/RecursiveMapReduce3.global`|
|`examples/RecursiveTwo-Buyers.session`|`examples/RecursiveTwo-Buyers.global`|
|`examples/RecursiveTwo-BuyersAlt.session`|`examples/RecursiveTwo-Buyers.global`|
|`examples/SendBalancedOddEven.session`|`examples/SendBalancedOddEven.global`|
|`examples/Timeout.session`|`examples/Timeout.global`|
|`examples/TwoClients.session`|`examples/TwoClients.global`|

## What errors look like

If a global type has not been provided
or a session has not been provided
or no parameters follow the file flag `-f`,
then the following message will display:

```
Illegal command line: more arguments expected
```

If the file flag `-f` is followed by an invalid path, then the following message will display:

```
Invalid path
```

If the provided global type string cannot be parsed, then the following message will display:

```
Global type cannot be parsed
```

If the provided global type is not closed, then the following message will display:

```
Global type is not closed
```

If the provided global type is not guarded, then the following message will display:

```
Global type is not guarded
```

If the provided global type is not directed mixed choice, then the following message will display:

```
Global type is not directed
```

If the provided global type contains a parallel composition with components that are not closed, then the following message will display:

```
Global type contains a parallel composition with components that are not closed
```

If the provided global type contains a parallel composition with components that share a participant, then the following message will display:

```
Global type contains a parallel composition with components that share a participant
```

If the provided global type contains a communication constructor with two occurrences of the same action e.g. two occurrences of $p\to q:m$ in the same constructor, then the following message will display:

```
Global type has a communication with indistinct actions
```

If the provided session string cannot be parsed, then the following message will display:

```
Session cannot be parsed
```

If the provided session contains a process that is not guarded, then the following message will display:

```
Process is not guarded
```

If the provided session contains a process that is not directed mixed choice, then the following message will display:

```
Process is not directed
```

If the provided session contains a process that contains a sum constructor with two occurrences of the same action e.g. two occurrences of $p\dagger m$ in the same constructor, then the following message will display:

```
Process has a communication with indistinct actions
```

If the provided session repeats a participant, then the following message will display:

```
Participant is repeated in session
```


# Serialisation

## Usage

Ensure that the file `serialisation.hs` is in the current working directory.
This should be the case upon starting the virtual machine.

Run the following command to start the Haskell interactive environment:

```
> ghci serialisation.hs
```

The function `serial` performs the serialisation algorithm on global types.

### Syntax

Global types are given by the data structure
`Global varType roleType labelType`,
where `varType` is the type of identifiers for recursive variables,
`roleType` is the type of identifiers for participants and
`labelType` is the type of identifiers for labels.
These should be instances of `Ord`.
For simplicity, `String` or `Int` should be used.

The Haskell constructors correspond to the global type constructors as follows:

- $end$ - `End`
- $t_{id}$ - `RecVar id`
- $\mu t_{id} . G $ - `Rec id G`
- $p \to q : \{ m_i . G_i \}_{0\leq i \leq n}$ - `Comm p q [(i,G_i) | i <- [0..n]]`
- $G || G'$ - `Par G G'`

Ensure that user provided global types are well-formed and closed.

## Examples

The file contains some example global types to test:

`basicG n` is $\mu t . p_{n} \to q_{n} : \{ \text{loop} . t,\, \text{stop} \}$


```
> serial (basicG 0)
```

Expected output:

```
Rec 0 (Comm 0 1 [(loop,RecVar 0),(stop,End)])
```

Serialisation is trivial since there is no parallel composition to remove.

`interBad p q b n` is $\mu t . p \to q : \{ m_{i, n} . \dots p\to q :\{ m_{i,1} . t \}_{1\leq i \leq b}\dots \}_{1\leq i \leq b}$

```
> serial (interBad "p" "q" 2 2)
```

Expected output:

```
Rec 0 (Comm "p" "q" [((1,2),Comm "p" "q" [((1,1),RecVar 0),((2,1),RecVar 0)]),((2,2),Comm "p" "q" [((1,1),RecVar 0),((2,1),RecVar 0)])])
```

# License

This artifact is released under the MIT license (see `LICENSE`).