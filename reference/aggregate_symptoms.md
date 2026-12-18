# Aggregate symptoms in symptom table to work out ILI etc.

The recorded onset is kept in the column `onset`: "sudden",
"not.sudden", "dont_know" (an explicit answer), "not.answered" (the
question was asked but not answered) or "no.question" (the data have no
onset question). None of the last three establishes sudden onset.
`ili.sudden.unknown` sets how the last three are interpreted in the
derived columns `suddenly`, `ili` and `ili.fever`. It leaves `onset` and
the answers in the data unchanged. A report that already fails another
ILI criterion is not ILI, whatever its onset.

## Usage

``` r
aggregate_symptoms(symptoms, ili.sudden.unknown = NA)
```

## Arguments

- symptoms:

  a data table of symptom reports

- ili.sudden.unknown:

  how to interpret reports where onset is unknown (see above): `NA` (the
  default) leaves `suddenly`, `ili` and `ili.fever` missing where onset
  is needed to decide, `1` counts unknown onset as sudden and `0` counts
  it as not sudden. Any other value is an error.

## Value

a data table with added columns, including `onset`

## Details

The derived definitions follow the ECDC influenza-like illness case
definition (European Commission, 2018, Commission Implementing Decision
(EU) 2018/945) with these differences. `systemic.symptoms` is any of
tiredness, weakness or headache: muscle pain is not counted, and
tiredness and weakness stand in for malaise. `fever.symptoms` is any
fever column. `general.symptoms` is `fever.symptoms` or
`systemic.symptoms`. `resp.symptoms` is any of sore throat, cough or
shortness of breath, the respiratory criterion of the ILI definition.
`ari.symptoms` is any of those or runny nose. It follows the respiratory
criterion of the acute respiratory infection definition of the same
decision but omits sudden onset and a clinician's judgement that an
infection is the cause (the survey does not record it). `ili.symptoms`
needs `general.symptoms` and `resp.symptoms`. `suddenly` comes from the
symptom onset question and from the fever onset questions: a sudden
fever onset counts as sudden even where the symptom onset question was
answered "no". `ili` needs `ili.symptoms` and `suddenly`. `ili.fever`
also needs `fever.symptoms`.

## References

European Commission (2018). Commission Implementing Decision (EU)
2018/945, section 3.20 (influenza).
<https://eur-lex.europa.eu/eli/dec_impl/2018/945/oj>

## Author

seb
