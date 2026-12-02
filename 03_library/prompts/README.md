# Baseline prompts (copy here; credit the authors)

The training generator uses the prompts of Greco et al. (2025), shared under CC BY 4.0 in their figshare package
(https://doi.org/10.6084/m9.figshare.30664793, file `prompts/Study Prompts.html`, condition "Baseline (No Personalization)").
The prompts are not copied into this repository. Open the HTML file in a browser, choose the baseline condition, and
paste each prompt into its own text file here:

| File | Paste |
|---|---|
| `system.txt` | 1. System / Developer Prompt |
| `module_1.txt` | 2. Introduction sub-module |
| `module_2.txt` | 3. Phishing Scenario sub-module |
| `module_3.txt` | 4. Defense Strategies sub-module |
| `module_4.txt` | 5. Interactive Exercises sub-module |
| `module_5.txt` | 6. Conclusions sub-module |

Then make these edits and record each one in `02_instrument/adaptation_log.md`:
1. Set the training length to **short** (the 9-minute word targets in Table 1 of the paper).
2. Replace the user's first name with "you" (the study is anonymous).
3. Leave the `[PERSONALIZATION REQUIREMENTS]` placeholder in `system.txt` exactly as it is. The generator fills it.

Until you paste the real prompts, the generator runs on short stand-in prompts marked STAND-IN.
