# Datensatz
- Patienten mit min. 4 Tagen ICU Aufenthalt
- nur Patienten, die beatmet wurden
- siehe Meeting Notes 15.05.


# Research Questions
- welche Rolle spielt Länge der Beatmung für Ergebnis _Tod_? Binsenweisheit: je länger ein Patient beatmet wurde, desto höher ist dessen Risiko, zu sterben.
- Sensitivitätsanalyse
  - bis wann ist der Tod der initialen Verfassung des Patienten zuzuweisen, ab wann ist den Verletzungen durch künstliche Beatmung?
  - palliative Extubation: welchen Einfluss hat der Threshold der Zeitspanne zwischen Extubation und Tod?


# Datenaufbereitung


## Data Cleansing / Removal
- ```mv_discontinued_date < icu_admission``` nicht möglich, Datensatz muss falsch sein, __aussortiert__, siehe Email Wolfgang 18.06.
- falls irgendein Datum ```> death_date```: __aussortiert__, siehe Meeting Notes 08.08.
- ```apache_score > 71``` nicht möglich, 71 ist max, __aussortiert__, siehe Email Wolfang 18.06.
- Datensätze aus dem Jahr 2010 __aussortiert__, da bei diesen das Protokoll zur Datenerfassung nicht befolgt wurde / es ein anderes Problem gab, siehe Emails Andi 24.06. + Wolfgang 28.06.
- ```hospital_discharge_date <= icu_discharge_date + 48h```, __Aussortierung to be confirmed im Code__, siehe Email Wolfang 18.06.
- Events ```hospital_admission_date``` und ```hospital_discharge_date``` werden (__to be confirmed__) aussortiert, da nicht relevant für Analyse (nur ICU ist relevant), siehe Study Protocoll Seite 17


## Data Manipulation
- ```mv_start_yn```
  - Interpretation: Patient wurde unmittelbar vor ICU Admission beatmet, e.g. im Rahmen einer OP, bei der nicht extubiert werden konnte + Patient dann auf ICU admitted werden musste, siehe Email Wolfgang 28.06.
  - Die Fälle mit ```mv_start_yn == TRUE``` und ```mv_start_date``` nicht ```NA``` haben alle ~relativ unmittelbar vor ICU Admission ihr ```mv_start_date```, daher setzen wir bei den ```mv_start_date``` ```NA``` Fällen mit ```mv_start_yn == TRUE``` das ```mv_start_date = icu_admission_date``` __to be confirmed__
- Übergang ```mv_yes -> death```
  - Aktuell nicht in Daten, da ```icu_discharge``` Event dazwischen
  - __to be decided__: entscheiden ob ```icu_discharge_date``` gleich ```NA``` oder gleich ```death_date``` setzen
- Übergang ```alive -> mv_yes```
  - Aktuell nicht in unserem Datenformat (vermutlich da ```icu_admission``` Event dazwischen)
  - aber legaler Übergang und vermutlich auch in Originaldaten, da ```mv_start_yn``` Variable existiert
  - __to do__: implementieren
- wenn mehrere Übergänge zur gleichen Zeit stattfinden: addiere 0.04 (~1h) zu allen Folge-Event-Times, siehe Meeting Notes 08.08. __to be confirmed__: aktuell nur in Philipps Logik implementiert?
- illegale Transitions
  - e.g. ```icu_mv_yes -> icu_discharge```, kommt vor, aber sollte laut State-Diagramm noch ```icu_mv_no``` dazwischen haben
  - __to be determined__


## Censoring
- alle Patienten mit ICU Aufenthalt > 60 Tagen werden zensiert
- siehe Study Protocoll, Seiten 7f, 10