#' The 3rd wave data from the W research
#'
#' W refers to well-being. The W research is a three-wave longitudinal survey study,
#' involving four data sets, `well`, `well1`, `well2`, and `well3`.
#' `well1` includes data collected at wave 1, `well2` at wave 2, and `well3` at wave 3.
#' `well` was created by joining these three datasets fully.
#' `well` has done reverse-coding, whereas `well1`, `well2`, and `well3` have not.
#' `well` serves practicing plotting and statistical analyzing.
#' `well1`, `well2`, and `well3` serve practicing data wrangling.
#'
#' @format ## `well3`
#' A data frame with 200 rows and 101 columns:
#' \describe{
#'   \item{id}{Participant id}
#'   \item{gender}{Gender. 0 = girl, 1 = boy.}
#'   \item{age}{Age in years.}
#'   \item{grade}{Grade. 1 = grade 1, 2 = grade2, 3 = grade 3.}
#'   \item{loan}{National student loan in the past year. 0 = Not received, 1 = Received.}
#'   \item{income}{Monthly income (RMB) of the family.}
#'   \item{cost}{Monthly cost of the participant. "1" = "<500RMB", "2" = "500-1000RMB",
#'   "3" = "1000-1500RMB","4" = "1500-2000RMB","5" = "2000-2500RMB", "6" = ">2500RMB".}
#'   \item{sses}{Subjective Socioeconomic Status.
#'   SSES was measured through the 10-step social ladder,
#'   with high scores indicating high socioeconomic status.}
#'   \item{cet4}{CET4 score. CET4 = College English Test Band 4.
#'   0 or NA = participants had not taken CET4 test at this wave.}
#'   \item{heema01}{HEEMA scale, item 01.
#'   HEEMA = The Hedonic, Eudaimonic, and Extrinsic Motivations for Activities (Lefebvre & Huta, 2021).
#'   The variable name ends with two digits, which indicates the item number.
#'   HEEMA measures hedonic (item 01, 04, 06, 07, 09, 16),
#'   eudaimonic (item 02, 03, 05, 08, 10), and extrinsic (item 11, 12, 13, 14, 15)
#'   well-being motivations on a 7-point scale (1 = not at all, 7 = very much).}
#'   \item{cssp01}{Career Social Support from Parents, item 01.
#'   CSS investigates material (item 01, 02, 03), advice (item 04, 05, 06, 07, 08, 09),
#'   emotional (item 10, 11, 12, 13), and information (14, 15, 16, 17, 18, 19, 20)
#'   support from parents, siblings, relatives, friends, and teachers using
#'   a 5-point scale (1 = almost none, 5 = very much; Hou et al., 2010).}
#'   \item{csss01}{Career Social Support from Siblings, item 01.}
#'   \item{csst01}{Career Social Support from Teachers, item 01.}
#'   \item{cssf01}{Career Social Support from Friends, item 01.}
#'   \item{cssr01}{Career Social Support from Relatives, item 01.}
#'   \item{grit01}{Grit scale, item 01. Grit is rated on a 5-point scale
#'   (1 = not at all like me, 5 = very much like me).
#'   Item 1, 3, 5, and 6 should be reverse-scored.
#'   Grit has two dimensions: perseverance (item 02, 04,  07, 08) and
#'   passion (item 01, 03, 05, 06). After reverse scoring,
#'   high scores indicate high perseverance and passion (Wei & Hu, 2017).}
#'   \item{flourish01}{Flourish scale, item 01.
#'   Flourish scale (Tong & Wang, 2017) was rated on a 7-point scale
#'   (1 = very disagree, 7 = very agree),
#'   with high scores indicating high eudaimonic well-being experience.}
#'   \item{spne01}{SPNE scale, item 01.
#'   SPNE = Scale of Positive and Negative Experience (Tong & Wang, 2017).
#'   SPNE measures positive (item 01, 03, 05, 07, 10, 12) and
#'   negative (item 02, 04, 06, 08, 9, 11) emotions on a 5-point scale
#'   (1 = very rarely or never, 5 = very often or always).
#'   High positive emotion and low negative emotion indicate high hedonic well-being.}
#'   \item{ae01}{Academic Engagement scale, item 1.
#'   This scale (Fang et al., 2008) rates academic engagement on a 7-point scale
#'   (1 = never, 2 = 1-2 times/year, 3 = 1 time/month or less, 4 = about 2-4 times/month,
#'   5 = about 1 time/week, 6 = about 2-5 times/week, 7 = about 1 time/day),
#'   with high scores indicating high academic engagement.}
#'   \item{ab01}{Academic Burnout scale, item 1.
#'   This scale (Lian, et al., 2005) rates academic burnout on a 5-point scale,
#'   (1 = completely disagree, 5 = completely agree)
#'   with high scores indicating high academic burnout.}
#'   \item{flourish}{Flourish. All scale and dimension scores are
#'   computed by averaging corresponding items.}
#'   \item{pos_emo}{Positive Emotions of SPNE scale.}
#'   \item{neg_emo}{Negative Emotions of SPNE scale.}
#'   \item{grit}{Grit.}
#'   \item{effort}{Perseverance of grit scale.}
#'   \item{passion}{Passion of grit scale.}
#'   \item{eudaimonic}{Eudaimonic well-being motivation of HEEMA scale.}
#'   \item{hedonic}{Hedonic well-being motivation of HEEMA scale.}
#'   \item{extrinsic}{Extrinsic well-being motivation of HEEMA scale.}
#'   \item{engage}{Academic engagement.}
#'   \item{burnout}{Academic burnout.}
#' }
#'
#' @source Keng package.
#'
#' @references Fang, L., Shi, K., & Zhang, F. (2008). Research on reliability and validity of Utrecht work engagement scale-student.
#' *Chinese Journal of Clinical Psychology*, *16*(6), 618-620.
#'
#' Lefebvre, A., & Huta, V. (2021). Age and gender differences in eudaimonic, hedonic, and extrinsic motivations.
#' *Journal of Happiness Studies*, *22*, 2299-2321.
#'
#' Lian, R., Yang, L., & Wu, L. (2005). Relationship between professional commitment and learning burnout of undergraduates and scales developing.
#' *Acta Psychologica Sinica*, *37*(5), 632-636.
#'
#' Tong, K. K. & Wang, Y. Y. (2017). Validation of the flourishing scale and scale of positive and negative experience in a Chinese community sample.
#' *PLUS ONE*, *12*(8), e0181616.
#'
#' Wei, Y., & Hu, J. (2017). Grit: Concept, structure, influencing factors, and consequences.
#' *Psychology: Techniques and Applications*, *5*(1), 52-61.
"well3"
