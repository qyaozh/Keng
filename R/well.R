#' Three-wave data from the W research
#'
#' W refers to well-being. The W research is a three-wave longitudinal survey study,
#' involving four data sets, `well`, `well1`, `well2`, and `well3`.
#' `well1` includes data collected at wave 1, `well2` at wave 2, and `well3` at wave 3.
#' `well` was created by joining these three datasets fully.
#' `well` has done reverse-coding on items 01, 03, 05, 06 of grit scale,
#' and items 09, 10, 15, 16, 17, 18, 19, 20 of academic burnout scale,
#' whereas `well1`, `well2`, and `well3` have not.
#' `well` serves practicing plotting and statistical analyzing.
#' `well1`, `well2`, and `well3` serve practicing data wrangling.
#'
#' @format ## `well`
#' A three-wave data frame with 200 rows and 473 columns:
#' \describe{
#'   \item{id}{Participant id}
#'   \item{gender}{Gender. 0 = girl, 1 = boy.}
#'   \item{age}{Age in years.}
#'   \item{grade}{Grade. 1 = grade 1, 2 = grade2, 3 = grade 3.}
#'   \item{loan3}{National student loan in the past year. 0 = Not received, 1 = Received.
#'   The variable name ends with only one digit,
#'   which indicates the wave this variable was investigated.
#'   Variables ending with only one digit also follow this variable naming rule.}
#'   \item{income1}{Monthly income (RMB) of the family, wave1.}
#'   \item{cost1}{Monthly cost of the participant, wave1. "1" = "<500RMB", "2" = "500-1000RMB",
#'   "3" = "1000-1500RMB","4" = "1500-2000RMB","5" = "2000-2500RMB", "6" = ">2500RMB".}
#'   \item{sses1}{Subjective Socioeconomic Status at wave1.
#'   SSES was measured through the 10-step social ladder,
#'   with high scores indicating high socioeconomic status.}
#'   \item{cet4_1}{CET4 score, wave 1. CET4 = College English Test Band 4.
#'   0 or NA = participants had not taken CET4 test at this wave.}
#'   \item{heema101}{HEEMA scale, wave 1, item 01.
#'   HEEMA = The Hedonic, Eudaimonic, and Extrinsic Motivations for Activities (Lefebvre & Huta, 2021).
#'   The variable name ends with three digits, with the 1st indicating the wave,
#'   and the last two the item. HEEMA measures hedonic (items 01, 04, 06, 07, 09, 16),
#'   eudaimonic (items 02, 03, 05, 08, 10), and extrinsic (items 11, 12, 13, 14, 15)
#'   well-being motivations on a 7-point scale (1 = not at all, 7 = very much).}
#'   \item{cssp101}{Career Social Support from Parents, wave 1, item 01.
#'   CSS investigates material (items 01, 02, 03), advice (items 04, 05, 06, 07, 08, 09),
#'   emotional (items 10, 11, 12, 13), and information (items 14, 15, 16, 17, 18, 19, 20)
#'   support from parents, siblings, relatives, friends, and teachers using
#'   a 5-point scale (1 = almost none, 5 = very much; Hou et al., 2010).}
#'   \item{csss101}{Career Social Support from Siblings, wave 1, item 01.}
#'   \item{csst101}{Career Social Support from Teachers, wave 1, item 01.}
#'   \item{cssf101}{Career Social Support from Friends, wave 1, item 01.}
#'   \item{cssr101}{Career Social Support from Relatives, wave 1, item 01.}
#'   \item{grit101}{Grit scale, wave 1, item 01. Grit is rated on a 5-point scale
#'   (1 = not at all like me, 5 = very much like me).
#'   Items 1, 3, 5, and 6 should be reverse-scored.
#'   Grit has two dimensions: perseverance (items 02, 04,  07, 08) and
#'   passion (items 01, 03, 05, 06). After reverse scoring,
#'   high scores indicate high perseverance and passion (Wei & Hu, 2017).}
#'   \item{flourish101}{Flourish scale, wave 1, item 01.
#'   Flourish scale (Tong & Wang, 2017) uses 8 items to evaluate eudaimonic
#'   well-being experience on a 7-point scale (1 = very disagree, 7 = very agree),
#'   with high scores indicating high eudaimonic well-being experience.}
#'   \item{spne101}{SPNE scale, wave 1, item 01.
#'   SPNE = Scale of Positive and Negative Experience (Tong & Wang, 2017).
#'   SPNE measures positive (items 01, 03, 05, 07, 10, 12) and
#'   negative (items 02, 04, 06, 08, 9, 11) emotions on a 5-point scale
#'   (1 = very rarely or never, 5 = very often or always).
#'   High positive emotion and low negative emotion indicate high hedonic well-being.}
#'   \item{ae301}{Academic Engagement scale, wave 3, item 1.
#'   This scale (Fang et al., 2008) use 17 items to rate academic engagement on a 7-point scale
#'   (1 = never, 2 = 1-2 times/year, 3 = 1 time/month or less, 4 = about 2-4 times/month,
#'   5 = about 1 time/week, 6 = about 2-5 times/week, 7 = about 1 time/day),
#'   with high scores indicating high academic engagement.}
#'   \item{ab301}{Academic Burnout scale, wave 3, item 1.
#'   This scale (Lian, et al., 2005) uses 20 items to rate academic burnout on a 5-point scale
#'   (1 = completely disagree, 5 = completely agree) with high scores
#'   indicating high academic burnout. Items 09, 10, 15, 16, 17, 18, 19, 20
#'   should be reverse coded.}
#'   \item{flourish1}{Flourish, wave 1. All scale and dimension scores are
#'   computed by averaging corresponding items.}
#'   \item{pos_emo1}{Positive Emotions of SPNE scale, wave 1.}
#'   \item{neg_emo1}{Negative Emotions of SPNE scale, wave 1.}
#'   \item{grit1}{Grit, wave 1.}
#'   \item{effort1}{Perseverance of grit scale, wave 1.}
#'   \item{passion1}{Passion of grit scale, wave 1.}
#'   \item{eudaimonic1}{Eudaimonic well-being motivation of HEEMA scale, wave 1.}
#'   \item{hedonic1}{Hedonic well-being motivation of HEEMA scale, wave 1.}
#'   \item{extrinsic1}{Extrinsic well-being motivation of HEEMA scale, wave 1.}
#'   \item{csspm1}{Career Social Support, Parents, Material, wave 1.}
#'   \item{csspa1}{Career Social Support, Parents, Advice, wave 1.}
#'   \item{csspe1}{Career Social Support, Parents, Emotional, wave 1.}
#'   \item{csspi1}{Career Social Support, Parents, Information, wave 1.}
#'   \item{csssm1}{Career Social Support, Siblings, Material, wave 1.}
#'   \item{csstm1}{Career Social Support, Teachers, Material, wave 1.}
#'   \item{cssfm1}{Career Social Support, Friends, Material, wave 1.}
#'   \item{cssrm1}{Career Social Support, Relatives, Material, wave 1.}
#'   \item{cssp1}{Career Social Support, Parents, wave 1.}
#'   \item{cssm1}{Career Social Support, Material, wave 1.}
#'   \item{engage3}{Academic engagement, wave 3.}
#'   \item{burnout3}{Academic burnout, wave 3.}
#' }
#'
#' @source Keng package.
#'
#' @references Fang, L., Shi, K., & Zhang, F. (2008). Research on reliability and validity of Utrecht work engagement scale-student.
#' *Chinese Journal of Clinical Psychology*, *16*(6), 618-620.
#'
#' Hou, Z., Bai, R., & Yao, Y. (2010). Development of career social support inventory for Chinese college students.
#' *Chinese Journal of Clinical Psychology*, *18*(4), 439-442.
#'
#' Lefebvre, A., & Huta, V. (2021). Age and gender differences in eudaimonic, hedonic, and extrinsic motivations.
#' *Journal of Happiness Studies*, *22*, 2299-2321.
#'
#' Lian, R., Yang, L., & Wu, L. (2005). Relationship between professional commitment and learning burnout of undergraduates and scales developing.
#' *Acta Psychologica Sinica*, *37*(5), 632-636.
#'
#' Tong, K. K. & Wang, Y. Y. (2017). Validation of the flourishing scale and scale of positive and negative experience in a Chinese community sample.
#' *PLOS ONE*, *12*(8), e0181616.
#'
#' Wei, Y., & Hu, J. (2017). Grit: Concept, structure, influencing factors, and consequences.
#' *Psychology: Techniques and Applications*, *5*(1), 52-61.
"well"

