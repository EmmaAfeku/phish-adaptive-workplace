# Data dictionary

## KoboToolbox export (one row per respondent)
| Column | Meaning | Values |
|---|---|---|
| `_uuid` | Submission ID (becomes `id`) | text |
| `start`, `end` | Form start and end | ISO date-time |
| `consent1`-`consent5` | Five consent boxes | yes / no |
| `role` | Student or staff | student / staff |
| `age_band` | Age band | 18-24, 25-34, 35-44, 45+ |
| `device` | Device used | phone / laptop |
| `prior_training` | Any phishing training before | yes / no |
| `pilot_taken` | Took part in the pilot | yes / no (yes = excluded) |
| `form_order` | Which form came first | A_first / B_first |
| `arm` | Random assignment (shown after the pre-test) | generic / adaptive |
| `profile_key` | Error profile computed by the form | e.g. technical+language\|noFA |
| `module_id` | Module set served | e.g. adaptive\|technical+language\|noFA\|v2 |
| `train_seconds` | Time on the training pages | seconds |
| `resp_e01`-`resp_e24` | Judgement of each email | phishing / legitimate |
| `att1`, `att2` | Instructed attention emails | phishing / legitimate |
| `q1`-`q6` | Reactions to the training | 1-5 |

## Trial-level file (03_data/clean/trials_itt.csv, one row per learner x email)
`id, arm, adaptive, role, device, form_order, email_id, form, phase, post, phish, topic, band, lure_source,
cue_* counts, response, said_phish, correct, matched, set_pp`

## Email codebook (02_instrument/email_codebook.csv, one row per email, 24 rows)
| Column | Meaning | Values |
|---|---|---|
| `email_id` | Email code, also the image name (`e01.png`) | e01-e24 |
| `form` | Test form | A / B |
| `position` | Display order within the form. Mix phishing and genuine emails | 1-12 |
| `phish` | Phishing (1) or genuine (0) | 1 / 0 |
| `topic` | Campus topic | e.g. mobile_money |
| `band` | NIST Phish Scale difficulty band | easy / medium / hard |
| `lure_source` | Who wrote the phishing email | llm / human / genuine |
| `sender` | Sender name and address shown in the image | text. Use `.example` domains only |
| `link_shown` | Link text shown in the image | text or none. Never a live link |
| `cue_*` | Agreed cue counts per NIST category (two raters) | whole numbers |

The KoboToolbox form is built from this file by `02_instrument/build_xlsform.R`. Change the codebook, then rebuild the form.
