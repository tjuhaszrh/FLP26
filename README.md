# SOL26 Testing Tool - FLP 2025/26

Repo URL: https://github.com/tjuhaszrh/FLP26

## problemy a riesenia

Kratka selekcia problemou a rieseni

#### v `Report.hs`

Povodne mala premenna `defMap` definovanu v `let`, ale pouzivanu v `where` klauzule, co sposobilo compiler error.
Presunul som definiciu `defMap` do `where` bloku.

#### zlozite SOLtest subory

Format `.test` suborov umoznuje lubovolne poradie metadat riadkov a opakovane hodnoty (napr. viac tagov, viac povolenych navratovych kodov).
Na to sluzi `parseHeaderLine` s pattern matching na prve 3 znaky riadku a akumulovanie hodnot do zoznamov. Prazdny riadok sluzi ako separator medzi metadatami a zdrojovym kodom.

#### typy testu

Typ testu (parse-only, interpret-only, full pipeline) nie je explicitne uvedeny, musi sa rozpoznat z pritomnosti ocakavanych navratovych kodov a suborov.
`determineTestType` rozhoduje:

- Pritomnost `!C!` kodov → vyzaduje parser
- Pritomnost `!I!` kodov → vyzaduje interpreter
- Pritomnost `.in`/`.out` suborov → vyzaduje full pipeline

#### spustanie externych procesov

Externe programy (parser, interpreter) mozu zlyhavat ak neexistuju, nie su spustitelne, spadnu pocas behu.
Preto `checkExecutable` pre predbeznu kontrolu a detailny error handling v `executeCombined` s kategorizaciou chyb (`CannotExecute`, `WrongExitCode`).

#### Diff output handling

GNU diff produkuje rozne vystupy v zavislosti na rozdieloch medzi subormi a jeho navratovy kod urcuje uspech/neuspech.
implementovany `runDiffOnOutput` zachycuje ako stdout rozdiely, tak exit code, pricom kod 0 = zhoda, kod 1 = rozdiely, ostatne = chyba.
