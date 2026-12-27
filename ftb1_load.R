

sapply(c('dplyr', 'tidyr', 'collapse', 'data.table', 'purrr', 'stringr', 'readr', 'matrixStats', 'ggplot2', 'zoo', 'parallel', 'pbapply', 'Hmisc'), library, character.only = TRUE)

source('ftb_utils.R') 


ds_all       = 
  arrow::read_parquet('data/ftb/TAB_historical.parquet') %>%
  fmutate(
    liga    = fifelse(liga %in% bag_reprezentacje,'reprezentacja',liga),
    liga    = fifelse(liga %in% c('mecze-towarzyskie','międzyklubowe-towarzyskie'),'towarzyskie',liga),
    data    = fifelse(liga_ == 'euro|2020', gsub('2020', '2021', as.character(data)), as.character(data)) %>% as.Date(),
    liga_nr = fifelse(is.na(liga_nr), '1', as.character(liga_nr)) ,
    liga_nr = fifelse(kraj %in% c('Europa'), 'p', as.character(liga_nr)) , 
    liga_nr = fifelse(liga %in% c('towarzyskie'), 't', as.character(liga_nr)) %>% as.factor(),
    team_a  = trimws(team_a),
    team_b  = trimws(team_b) 
  ) %>%
  fmutate(across(c('team_a', 'team_b'), list(function(x){gsub('Zwycięzca|Awans', '', x)}) )) %>%
  fsubset(!kraj %in% c('Jamajka') & data <= as.Date(Sys.time())) %>%
  fsubset(team_a != '' & team_b != '') %>% 
  tidy_slice_rows(by_ = c('link_kursy')) %>%
  funique() 

TAB_schedule = 
  arrow::read_parquet('data/ftb/TAB_terminarz.parquet') %>% 
  fsubset(data >= as.Date(Sys.time()) - 30) %>%
  fmutate(
    liga_nr = ifelse(is.na(liga_nr), '1', as.character(liga_nr)) %>% as.factor(),
    liga    = ifelse(liga %in% bag_reprezentacje,'reprezentacja',liga),
    liga    = ifelse(liga %in% c('mecze-towarzyskie','międzyklubowe-towarzyskie'),'towarzyskie',liga),
    #
    data = ifelse(liga_ == 'euro|2020', gsub('2020', '2021', as.character(data)), as.character(data)) %>% as.Date(),
    data = ifelse(str_detect(liga, 'towarzyskie') | str_detect(liga_, 'towarzyskie'), gsub('2020|2019|2018', '2021', as.character(data)), as.character(data)) %>% as.Date()
  ) %>% 
  fmutate(across(grep('team_(a|b)', names(.), value = T), function(x) {trimws(gsub('\\(.*\\)', '', x))} )) %>%
  join(TAB_team_similars_change %>% fselect(-zamiennik_kraj), on = c('kraj'='team_kraj','team_a'='team'), how = 'left') %>%
  fmutate(team_a = ifelse(!is.na(team_zamiennik), team_zamiennik, team_a)) %>% fselect(-team_zamiennik) %>%
  join( TAB_team_similars_change %>% dplyr::select(-zamiennik_kraj), on = c('kraj'='team_kraj','team_b'='team'), how = 'left' ) %>%
  fmutate(team_b = ifelse(!is.na(team_zamiennik), team_zamiennik, team_b)) %>% fselect(-team_zamiennik) %>%
  fmutate(data_ = as.POSIXct(paste(data, godzina), format="%Y-%m-%d %H:%M")) %>% 
  tidy_slice_rows(by_ = c('kraj', 'liga', 'liga_', 'liga_nr', 'data', 'godzina', 'team_a', 'team_b')) %>%   
  fsubset(!kraj %in% c('Jamajka')) %>% 
  as.data.frame()


# DEFINITIONS -------------------------------------------------------------

TAB_match_list_today <- make_list(TAB_schedule, add_faza = TRUE)
TAB_match_list_today_long_ids = fselect(TAB_match_list_today, uniq_id, team_a, team_b) %>%
  reshape2::melt('uniq_id') %>%
  fselect(-variable)

teams       = funique(c( TAB_match_list_today$team_a, TAB_match_list_today$team_b))
country_    = fsubset(ds_all, team_a %in% teams) %>% .$kraj %>% funique()  

ds_ = ds_all %>% 
  fsubset(kraj %in% country_ & data < date_match  ) %>%  
  fsubset( !(team_a == 'Birmingham' & kraj == 'USA') & !(team_b == 'Birmingham' & kraj == 'USA') ) %>%
  as.data.frame()

## ----------------------------------------------------------
TAB_score <- rbind(
  make_team_view(ds_, "H", "score"),
  make_team_view(ds_, "A", "score")
) %>%
  fmutate(weight_timeExp = feature_wtime_exp(data, date_match, 300, 0.05))

TAB_unscore <- rbind(
  make_team_view(ds_, "H", "unscore"),
  make_team_view(ds_, "A", "unscore")
) %>%
  fmutate(weight_timeExp = feature_wtime_exp(data, date_match, 300, 0.05))
##
teams_sig <- c(
  TAB_score   %>% fsubset(team %in% teams) %>% dplyr::group_by(kraj, team) %>% dplyr::filter(n() >= 10) %>% .$team %>% unique(),
  TAB_unscore %>% fsubset(team %in% teams) %>% dplyr::group_by(kraj, team) %>% dplyr::filter(n() >= 10) %>% .$team %>% unique()
) %>% funique()

teams <- intersect(teams, teams_sig)
## ----------------------------------------------------------
TAB_strength_of_def = feat_strength_in_out(.tab_in = TAB_score, .tab_out = TAB_unscore, .tab_sched = TAB_match_list_today) 
TAB_match_list_today = fjoin(TAB_match_list_today, funique(TAB_strength_of_def[,c('kraj', 'liga')]), how = 'inner', on = c('kraj', 'liga'))
## ----------------------------------------------------------
TAB_cor = TAB_score %>% 
  fsubset(team %in% teams & liga != 'towarzyskie' & data >= date_match - 400 ) %>%
  fgroup_by(team) %>%
  fsummarise(
    autocor_1   = abs(acf(score, plot = F)[2]$acf[1]),
    autocor_avg = mean(abs(acf(score, plot = FALSE)$acf[2:14]), na.rm = T)
  ) %>%
  round_numeric()

TAB_propq = 
  TAB_score %>% 
  fsubset(liga != 'towarzyskie') %>%
  group_by(team) %>% 
  summarise(score_q_all = prop_q(score)) %>%
  tidy_rownumber('team') %>%
  fjoin(
    TAB_score %>% 
      fsubset(liga != 'towarzyskie') %>% 
      group_by(team) %>% 
      summarise(score_q_lasty = prop_q(score[data >= as.Date(date_match) - 365])) %>%
      ungroup() %>%
      tidy_rownumber('team') , on = c('team', 'id'), how = 'inner'
  )   %>%
  reshape2::melt(c('team', 'id')) %>%
  fmutate(is_more = value >= 1.5)

TAB_propq_position = 
  group_by(TAB_propq, team, variable) %>% 
  filter(is_more) %>%
  slice_head(n = 1) %>% 
  dplyr::select(team, propq = id) %>% ungroup() %>%
  tidyr::spread(variable, propq) %>% 
  fmutate(score_q_mom = score_q_all - score_q_lasty )

TAB_last_match = 
  roworderv(TAB_score, 'data',decreasing = T) %>% 
  fsubset(team %in% teams) %>%
  tidy_slice_rows(by_ = c('kraj','team')) %>%
  fmutate(last_play = as.integer(date_match-data),
          last_play_cup = as.integer(liga_nr == 'p') ) %>%
  fselect(kraj, team, last_play, last_play_cup)

TAB_all_emas        = TAB_score %>% 
  fsubset(team %in% teams & liga != 'towarzyskie') %>%
  feat_roll_stats(y_name = 'score', var_type = 'rol_all_', grp_ = 'team', lag_y = F) %>%
  fdrop(c('data', 'team_score')) %>%
  tidy_slice_rows('team') 

TAB_all_in_emas     = TAB_score %>% 
  fsubset(team %in% teams & liga != 'towarzyskie') %>%
  feat_roll_stats(y_name = 'team_score', var_type = 'rol_inT_', grp_ = 'team', lag_y = F) %>%
  fselect(-data, -rol_inT_min5, -rol_inT_sd_delta_sum, -rol_inT_sd_ratio, -rol_inT_sd_stability) %>%
  tidy_slice_rows('team') 
#  
TAB_all_out_emas    = TAB_unscore %>% 
  fsubset(team %in% teams & liga != 'towarzyskie') %>%
  feat_roll_stats(y_name = 'team_unscore', var_type = 'rol_ouT_', grp_ = 'team', lag_y = F) %>%
  tidy_slice_rows('team') %>%
  fdrop(c('data', 'rol_ouT_undr_2_5', 'rol_ouT_min2_p', 'rol_ouT_max_all', 'rol_ouT_min5', 'rol_ouT_sd_delta_sum', 'rol_ouT_sd_ratio', 'rol_ouT_sd_stability'))

## ----------------------------------------------------------
# knn
## ----------------------------------------------------------


TAB_goals_long = rowbind(
  ds_[, c('data', 'kraj', 'liga', 'liga_nr', 'team_a', 'team_b', 'team_score_a','team_score_b') ] %>% 
    fmutate(venue = 'H',score = team_score_a+team_score_b) %>% 
    frename(team = team_a, OPP = team_b ) %>% fselect(-team_score_a,-team_score_b),
  ds_[, c('data', 'kraj', 'liga', 'liga_nr', 'team_a', 'team_b', 'team_score_b','team_score_a') ] %>% 
    fmutate(venue = 'A',score = team_score_a+team_score_b) %>%
    frename(team = team_b, OPP = team_a ) %>% fselect(-team_score_a,-team_score_b)) %>%
  fsubset(kraj %in% country_ & team != '' & OPP != '') %>%
  fmutate( weight_timeExp = feature_wtime_exp(data, date_match, .speed = 333, .min = 0.05) )
#
TAB_goals_opp = TAB_goals_long %>% 
  fsubset(data >= date_match - ifelse(liga == 'reprezentacja', 2*365, 400) ) %>%
  fgroup_by(team, OPP) %>%
  fsummarise(score = weighted.mean(score,weight_timeExp,na.rm = T), n = fnobs(score) ) %>%  
  round_numeric(2)
# 

TAB_knn = rbind(
  TAB_match_list_today %>%  
    fselect(-team_b) %>% 
    fjoin(
      TAB_strength_of_def, on = c('kraj','liga','liga_nr'), how = 'left', multiple = T
    ) %>%
    frename(OPP = team) %>% 
    fjoin(
      TAB_goals_opp[,c('team', 'OPP', 'score')], on = c('team_a' = 'team', 'OPP'), 
      how = 'left', multiple = T
    ) %>%   
    fgroup_by(kraj, liga, liga_nr) %>%
    fmutate(
      across(.cols = grep('avg|p_more', names(.), value = T), list(scale) )
    ) %>% fungroup() ,
  TAB_match_list_today %>%  
    fselect( -team_a) %>% 
    frename(team_a = team_b) %>% 
    fjoin(
      TAB_strength_of_def, on = c('kraj','liga','liga_nr'), how = 'left', multiple = T
    ) %>%
    frename(OPP = team) %>%
    fjoin(
      TAB_goals_opp[ ,c( 'team', 'OPP', 'score')], on = c('team_a' = 'team', 'OPP'), 
      how = 'left', multiple = T
    ) %>%  
    fgroup_by(kraj, liga, liga_nr) %>%
    fmutate(
      across(.cols = grep('avg|p_more', names(.), value = T), list(scale) )
    ) %>% fungroup()
) %>% distinct() 

# plot_numeric(as.data.frame(TAB_knn))

TAB_match_list_today_long = rbind(
  TAB_match_list_today %>%
    fselect( -date_rank, -g),
  TAB_match_list_today %>%
    fselect( -date_rank, -g) %>%
    fmutate(team_c = team_a, team_a = team_b, team_b = team_c) %>%
    fselect(-team_c)
)

X = grep('avg|p_more', names(TAB_knn),value = T)

df_feature_knn = func_feature_KNN( ) %>% frename(knn_pred = pred) %>% fselect(-ml) 

## ----------------------------------------------------------
# opp
## ----------------------------------------------------------

TAB_sameopps_raw = func_get_sameopp1() %>% 
  funique() %>%
  fmutate(day_ago = as.numeric(difftime(date_match, data, units = "days")  ))

TAB_sameopps_last_gmd <- TAB_sameopps_raw %>%
  fselect(-data) %>%
  fsubset(day_ago <= 66) %>%
  group_by(uniq_id, OPP) %>%
  filter(n_distinct(team_) >= 2) %>%
  ungroup() %>% 
  roworderv(c('uniq_id', 'day_ago'), decreasing = c(T, F)) %>%
  tidy_slice_rows(c('uniq_id', 'team_', 'OPP')) %>%
  roworder(OPP) %>%
  group_by(uniq_id) %>%
  filter(n() >= 4) %>%
  ungroup() %>%
  group_split(uniq_id) %>%                        
  map_dfr(~ compute_pair_similarity(.x,            
                                    d_cutoff = 90,
                                    deltaD_max = 60,
                                    max_common = 6,
                                    min_common = 4))

candidates_under <- TAB_sameopps_last_gmd %>% 
  filter(n_shared >= 4, confidence != "none") %>%
  filter( 
    outcome_agreement >= 0.60,
    similarity_score >= 0.6,
    margindiff_nrom  <= 0.40,
    sumdiff_norm <= 0.40,
  ) %>%
  arrange(uniq_id)   %>%
  separate(uniq_id, into = c("date", "team_a", "team_b", "country", "liga"), sep = "\\|") %>%
  fmutate(date = as.Date(date)) %>%
  fselect(-liga, -country)

TAB_sameopps_lastmax = 
  TAB_sameopps_raw %>%
  # fsubset(uniq_id == '2024-12-13|Telstar|Helmond|Holandia|2') %>%
  fmutate(date_d = as.integer(date_match-data)) %>%
  roworderv('date_d') %>% 
  tidy_rownumber(c('uniq_id', 'team_', 'OPP')) %>%
  fjoin(TAB_match_list_today[,c('team_a', 'team_b', 'uniq_id')] %>%
          pivot('uniq_id'), on = c('uniq_id', 'team_' = 'value')) %>%
  fmutate(variable = variable == 'team_a') %>%
  roworderv(c('OPP', 'variable')) %>% 
  group_by(uniq_id, OPP) %>%
  summarise(
    data     = fmin(data[id==1]),
    date_d   = fmean(date_d[id==1]),
    max_last = fmax(goal_sum[id==1]),
    max_last2= fmax(goal_sum[id<=2]),
    rng_last = fmax(fdiff(goal_d[id==1]), na.rm = T)) %>% 
  ungroup() %>%
  roworderv('date_d') %>%
  tidy_rownumber('uniq_id') %>%
  fmutate(
    w = feature_wtime_exp(data, date_match, 222),
    rng_last_abs = abs(rng_last)
  ) %>%
  group_by(uniq_id) %>%
  summarise( 
    opp_last3_daysago = fmean(date_d[id<=3 & date_d < 222]),
    opp_last_daysago  = fmean(date_d[date_d < 222]),
    opp_last3_max_avg = fmean(max_last[id<=3 & date_d < 222]), 
    opp_last_max_avg  = fmean(max_last[date_d < 222], w = w[date_d < 222]), 
    opp_last_min4_p   = fmean(max_last[date_d < 222] >= 4),
    opp_last_min3_p   = fmean(max_last[date_d < 222] >= 3),
    
    opp_last2_min3_p   = fmean(max_last2[date_d < 365] >= 3),
    opp_last2_min3_pw   = fmean(max_last2[date_d < 365] >= 3, w = w[date_d < 365]),
    
    opp_last2_min4_p   = fmean(max_last2[date_d < 365] >= 4),
    opp_last2_min4_pw   = fmean(max_last2[date_d < 365] >= 4, w = w[date_d < 365]),
    opp_last_max2_avg  = fmean(max_last2[date_d < 365], w = w[date_d < 365]),
    
    opp_last3_rng_avg = fmean(rng_last[id<=3 & date_d < 222]), 
    opp_last_rng_avg  = fmean(rng_last[date_d < 222], w = w[date_d < 222]),
    opp_last3_rng_abs_avg = fmean(rng_last_abs[id<=3 & date_d < 222]), 
    opp_last_rng_abs_avg  = fmean(rng_last_abs[date_d < 222], w = w[date_d < 222])) %>%
  ungroup() %>%
  round_numeric(0, .regex = 'daysago') %>%
  round_numeric(1, .regex = '_avg') %>%
  round_numeric(2, .regex = '(_p$)|(pw)')

TAB_sameopps = TAB_sameopps_raw %>% 
  fjoin( funique(TAB_match_list_today_long[,c('uniq_id', 'kraj', 'liga')]), on = c('uniq_id'), how = 'left') %>% 
  fgroup_by(uniq_id, team_, kraj, liga, OPP) %>%
  fsummarise(across(.cols = is.numeric, list(max))) %>%
  fjoin( TAB_strength_of_def[,c('team', 'kraj', 'liga', 'avg_IN', 'avg_OUT', 'p_more_3', 'p_more_4')], on = c('OPP' = 'team', 'kraj', 'liga'), how = 'left') %>%
  fjoin( TAB_strength_of_def[,c('team', 'kraj', 'liga', 'avg_IN', 'avg_OUT', 'p_more_3', 'p_more_4')] %>% frename( . %>% paste( "team",., sep = '')  ), 
         on = c('team_' = 'teamteam', 'kraj' = 'teamkraj', 'liga' = 'teamliga'), how = 'left') 

TAB_sameopps = TAB_sameopps %>%  
  fgroup_by(team_, kraj, liga) %>%
  fsummarise(
    opp_n       = fnobs(team_), 
    opp_min4    = sum(goal_sum>=4),
    opp_min5    = sum(goal_sum>=5),
    opp_sum_in  = sum(goal_in), 
    opp_sum_out = sum(goal_out),
    opp_rule_min4_similar_n = sum(goal_sum >= 4 & ((avg_IN <= teamavg_IN | avg_OUT <= teamavg_OUT) & (p_more_3 <= teamp_more_3 | p_more_4 <= teamp_more_4)) ),
    opp_rule_down_n   = sum((avg_IN <= teamavg_IN | avg_OUT <= teamavg_OUT) & (p_more_3 <= teamp_more_3 | p_more_4 <= teamp_more_4)),
    opp_rule_down_avg = mean(goal_sum[(avg_IN <= teamavg_IN | avg_OUT <= teamavg_OUT) & (p_more_3 <= teamp_more_3 | p_more_4 <= teamp_more_4)]) %>% round(1),
    opp_rule_up_avg   = mean(goal_sum[(avg_IN > teamavg_IN | avg_OUT >= teamavg_OUT) & (p_more_3 > teamp_more_3 | p_more_4 >= teamp_more_4)]) %>% round(1)
  ) %>% 
  fmutate(
    opp_rule_down_avg = ifelse(opp_rule_down_n == 0, 0, opp_rule_down_avg),
    opp_rule_up_avg   = tidyr::replace_na(opp_rule_up_avg, 0),
    opp_r_p   = opp_min4/opp_n,
    opp_r_in  = opp_sum_in/opp_n,
    opp_r_out = opp_sum_out/opp_n 
  ) %>% 
  round_numeric(3)  

## ----------------------------------------------------------
# h2h
## ----------------------------------------------------------

TAB_h2h = TAB_match_list_today_long %>%
  fselect(uniq_id, team_a, team_b) %>%
  fjoin(TAB_goals_long[,c('data', 'team', 'OPP', 'score', 'weight_timeExp')], on = c('team_a' = 'team'), how = 'left', multiple = T) %>%
  fsubset(team_b == OPP) %>%
  fgroup_by(uniq_id ) %>%
  fsummarise(
    h2h_n         = fnobs(data),
    h2h_med       = round(fmedian(score),1), 
    h2h_avg       = round(weighted.mean(score, weight_timeExp),1), 
    h2h_avg_last  = mean( score[data >= date_match -500]  ),   
    h2h_min4_prop = fmean(score>=4),
    h2h_wtime_last= fmax(weight_timeExp)
  ) %>%
  right_join(TAB_match_list_today_long %>% fselect(uniq_id)) %>%
  ftransformv(vars = c('h2h_n', 'h2h_wtime_last'), FUN = function(x){ifelse(is.na(x), 0, x)})

## ----------------------------------------------------------
# agg
## ----------------------------------------------------------

TAB_ds = TAB_match_list_today %>%  
  fsubset(team_a %in% teams & team_b %in% teams ) %>%
  dplyr::left_join(TAB_cor        ,  by = c('team_a' = 'team' ) ) %>% 
  dplyr::left_join(TAB_cor        ,  by = c('team_b' = 'team' ),   suffix = c('_H', '_A') ) %>% 
  dplyr::left_join(TAB_propq_position ,  by = c('team_a' = 'team' ) ) %>% 
  dplyr::left_join(TAB_propq_position ,  by = c('team_b' = 'team' ),   suffix = c('_H', '_A') ) %>%
  
  dplyr::left_join(TAB_all_emas        ,  by = c('team_a' = 'team' ) ) %>% 
  dplyr::left_join(TAB_all_emas        ,  by = c('team_b' = 'team' ),   suffix = c('_H', '_A') ) %>%
  dplyr::left_join(TAB_all_in_emas     ,  by = c('team_a' = 'team' ) ) %>%
  dplyr::left_join(TAB_all_out_emas    ,  by = c('team_a' = 'team' ) ) %>%
  dplyr::left_join(TAB_all_in_emas     ,  by = c('team_b' = 'team' ),   suffix = c('_H', '_A') ) %>%
  dplyr::left_join(TAB_all_out_emas    ,  by = c('team_b' = 'team' ),   suffix = c('_H', '_A') ) %>%
  
  dplyr::left_join(TAB_last_match   ,  by = c('kraj', 'team_a' = 'team' )  ) %>%
  dplyr::left_join(TAB_last_match   ,  by = c('kraj', 'team_b' = 'team' ),  suffix = c('_H', '_A') ) %>% 
  # 
  dplyr::left_join(TAB_strength_of_def    ,  by = c('kraj', 'liga', 'liga_nr', 'team_a' = 'team' )  ) %>%
  dplyr::left_join(TAB_strength_of_def    ,  by = c('kraj', 'liga', 'liga_nr', 'team_b' = 'team' ),   suffix = c('_H', '_A') ) %>%  
  # 
  dplyr::left_join(df_feature_knn   ,  by = c('kraj', 'liga',  'team_a' = 'team' )  ) %>%
  dplyr::left_join(df_feature_knn   ,  by = c('kraj', 'liga',  'team_b' = 'team' ),  suffix = c('_H', '_A') ) %>%
  # 
  dplyr::left_join(TAB_sameopps   ,  by = c('kraj', 'liga',  'team_a' = 'team_' )  ) %>%
  dplyr::left_join(TAB_sameopps   ,  by = c('kraj', 'liga',  'team_b' = 'team_' ),  suffix = c('_H', '_A')  ) %>%
  #
  dplyr::left_join( TAB_sameopps_last_gmd %>% frename( . %>% paste('opp_sim',., sep = '_')) ,  by = c('uniq_id' = 'opp_sim_uniq_id')  ) %>%
  
  dplyr::left_join(TAB_sameopps_lastmax   ,  by = c('uniq_id')  ) %>% 
  # 
  dplyr::left_join(TAB_h2h   , by = c( 'uniq_id' ) ) %>%
  #  
  #
  roworderv('rol_inT_avg_H', decreasing = T) %>%
  tidy_slice_rows(c('kraj', 'liga', 'team_a', 'team_b', 'data')) 

# AGG OPP
TAB_ds = TAB_ds %>%
  ffillna(.cols = c('opp_n_H', 'opp_n_A'))  
vars_ = c('opp_r_in','opp_r_out', 'opp_rule_down_avg', 'opp_rule_up_avg', 'opp_n' )  
for(x_ in vars_){ # x_ = vars_[1] 
  reg_expr_med = grep(x_, names(TAB_ds), value = T, perl = T) 
  TAB_ds[,paste0('rol_ag_opp_max_',x_)] = TAB_ds[,reg_expr_med] %>% as.matrix() %>% matrixStats::rowMaxs(., na.rm = T) %>% round(2)  
}
TAB_ds[,paste0('rol_ag_opp_sum_opp_min4')] = TAB_ds[,c('opp_min4_H', 'opp_min4_A')] %>% as.matrix() %>% matrixStats::rowMaxs(., na.rm = T) %>% round(2) 
TAB_ds[,paste0('rol_ag_opp_sum_opp_min5')] = TAB_ds[,c('opp_min5_H', 'opp_min5_A')] %>% as.matrix() %>% matrixStats::rowMaxs(., na.rm = T) %>% round(2) 

vars_ = c('avg_IN_rankp', 'avg_OUT_rankp')  
for(x_ in vars_){ # x_ = vars_[1] 
  reg_expr_med = grep(x_, names(TAB_ds), value = T, perl = T) 
  TAB_ds[,paste0('rol_ag_max_',x_)] = TAB_ds[,reg_expr_med] %>% as.matrix() %>% matrixStats::rowMaxs(., na.rm = T) %>% round(2)  
}


# AGG
tab_vars = data.frame('var' =               c('avgs_own','avg','med_short',  'max', 'ekstremum', 'lot',  't_last_timExp', 'iqr', 'bts', 'run_q3', 'min1_p' ),
                      'wartosc_krytyczna' = c(0.7,        1.5, 1,            2.5,   2,           1,      0.9,             1.5,   0.5,   2,        0.7))
m_list = list()
for(i in 1:nrow(tab_vars)){
  var_ = tab_vars$var[i]
  val_ = tab_vars$wartosc_krytyczna[i]
  
  # var_ = vars_[ 4 ]
  reg_expr_med = grep(paste0('^rol_(in|ou)T_', var_, '_', '(H|A)'  ), names(TAB_ds), value = T, perl = T)
  m_ = TAB_ds[,reg_expr_med] %>% as.matrix()
  TAB_ds[,paste0('rol_ag_med_',var_)]   = m_ %>% matrixStats::rowMedians(., na.rm = T) %>% round(2)
  TAB_ds[,paste0('rol_ag_sum_',var_)]   = m_ %>% matrixStats::rowSums2(., na.rm = T) %>% round(2)
  TAB_ds[,paste0('rol_ag_max_',var_)]   = m_ %>% matrixStats::rowMaxs(., na.rm = T) %>% round(2)
  TAB_ds[,paste0('rol_ag_count_',var_)] = as.matrix(m_ > val_) %>% matrixStats::rowSums2(., na.rm = T)
  m_list[[i]] = replace_na(as.matrix(m_ >= val_), F)
}
TAB_ds[,'rol_ag_count_row_sum'] = TAB_ds %>% dplyr::select(matches('rol_ag_count_')) %>% dplyr::select(-matches('t_last_timExp')) %>% as.matrix() %>% matrixStats::rowSums2(., na.rm = T) %>% round(2)


TAB_ds = TAB_ds %>%  
  infinity_na() %>%
  dplyr::filter_if(~is.numeric(.), all_vars(!is.infinite(.))) %>% 
  fmutate( 
    kraj_liga       = as.factor(str_c(kraj, liga_nr)),
    max_all_last    = ifelse(rol_inT_max_all_H > rol_inT_max_all_A, rol_inT_max_all_H, rol_inT_max_all_A), 
    
    sd_max          = ifelse(rol_all_sd_H > rol_all_sd_A, rol_all_sd_H, rol_all_sd_A), 
    cv_max          = ifelse(rol_all_cv_H > rol_all_cv_A, rol_all_cv_H, rol_all_cv_A),
    sd_stab_max     = ifelse(rol_all_sd_stability_H > rol_all_sd_stability_A, rol_all_sd_stability_H, rol_all_sd_stability_A),
    confidence_min  = ifelse(rol_all_confidence_H < rol_all_confidence_A, rol_all_confidence_H, rol_all_confidence_A),
    
    opp_r_max       = ifelse(rol_ag_opp_max_opp_r_in > rol_ag_opp_max_opp_r_out, rol_ag_opp_max_opp_r_in, rol_ag_opp_max_opp_r_out), 
    p_more_sum      = round(ifelse(p_more_3_H>p_more_3_A, p_more_3_H, p_more_3_A) + ifelse(p_more_4_H>p_more_4_A, p_more_4_H, p_more_4_A),2),
    opp_min4_p      = round(rol_ag_opp_sum_opp_min4/rol_ag_opp_max_opp_n,2),
    opp_min5_p      = round(rol_ag_opp_sum_opp_min5/rol_ag_opp_max_opp_n,2),
    rol_max_plus_io = round(rol_inT_max_H + rol_ouT_max_A,2),
    rol_max_plus_ii = round(rol_inT_max_H + rol_inT_max_A,2) ,
    
    rol_all_min5_sum = rol_all_min5_H + rol_all_min5_A,
    avg_IN_rankp_d   = avg_IN_rankp_H  - avg_IN_rankp_A,
    avg_OUT_rankp_d  = avg_OUT_rankp_H - avg_OUT_rankp_A,
    rol_ag_sum_rankp = round(rol_ag_max_avg_IN_rankp + rol_ag_max_avg_OUT_rankp,2),
    
    knsdH           = knn_pred_H+fifelse(is.na(sd_weight_H), sd_weight_A, sd_weight_H),
    knsdA           = knn_pred_A+fifelse(is.na(sd_weight_A), sd_weight_H, sd_weight_A),
    knsdSum         = knsdH + knsdA,
    knMax           = round(ifelse(knsdH > knsdA, knsdH, knsdA ), 2),
    rol_ag_sum_undr_2_5     = rol_inT_undr_2_5_H + rol_inT_undr_2_5_A,
    rol_ag_min_undr_2_5     = fifelse(rol_inT_undr_2_5_H < rol_inT_undr_2_5_A, rol_inT_undr_2_5_H, rol_inT_undr_2_5_A),
    rol_ag_sum_in_ekstremum = rol_inT_ekstremum_A + rol_inT_ekstremum_H,
    rol_ag_sum_H_ekstremum  = rol_inT_ekstremum_H + rol_ouT_ekstremum_H,
    rol_ag_sum_A_ekstremum  = rol_inT_ekstremum_A + rol_ouT_ekstremum_A,
    rol_all_sd_delta_sum = round(rol_all_sd_delta_sum_H+rol_all_sd_delta_sum_A,1),
    rol_all_sd_ratio_sum = round(rol_all_sd_ratio_H+rol_all_sd_ratio_A,2),
    rol_all_sd_ratio_min = fifelse(rol_all_sd_ratio_H < rol_all_sd_ratio_A, rol_all_sd_ratio_H, rol_all_sd_ratio_A),
    rol_all_sd_ratio_max = fifelse(rol_all_sd_ratio_H < rol_all_sd_ratio_A, rol_all_sd_ratio_A, rol_all_sd_ratio_H),
    
    min1_in_dif      = rol_inT_min1_p_H - rol_inT_min1_p_A,
    min1_ou_dif      = rol_ouT_min1_p_H - rol_ouT_min1_p_A,
    min1_dif         = round( min1_in_dif - min1_ou_dif,2),
    rol_min1_p_sum_H = rol_inT_min1_p_H + rol_ouT_min1_p_H,
    rol_min1_p_sum_A = rol_inT_min1_p_A + rol_ouT_min1_p_A,
    
    month   = lubridate::month(data),
    quarter = lubridate::quarter(data),
    count1  = (max_all_last >= 4),
    count2  = (!is.na(opp_min4_H) & opp_min4_H >= 1),
    count3  = (!is.na(opp_min4_A) & opp_min4_A >= 1),
    count4  = (h2h_min4_prop >= 0.75),
    count_box = count1+count2+count3+count4,
    avg_H_dif = abs(avg_IN_H - avg_OUT_H), 
    avg_A_dif = abs(avg_IN_A - avg_OUT_A),
    opp_min_p_dif = abs(opp_min4_p - opp_min5_p),
    h2h_ag_avg = (h2h_avg+h2h_med+h2h_avg_last)/3,
    
    opp_last3_mom   = round(opp_last3_max_avg - opp_last_max_avg,1),
    opp_last2_mom   = round(opp_last_max_avg - opp_last_max2_avg,1),
    opp_last4pw_mom  = round(opp_last2_min4_pw - opp_last2_min4_p,2),
    opp_last3pw_mom = round(opp_last2_min3_pw - opp_last2_min3_p,2),
    opp_last3p_mom  = round(opp_last_min3_p - opp_last2_min3_p,2),
    score_q_mom_all = score_q_mom_H + score_q_mom_A,
    score_q_sum_lasty = score_q_lasty_H + score_q_lasty_A,
    
    autocor_sum   = autocor_avg_H+autocor_avg_A,
    autocor_1_sum = round(autocor_1_H+autocor_1_A),
    rol_all_med_mom = (rol_all_med_short_H - rol_all_med_long_H) + (rol_all_med_short_A - rol_all_med_long_A),
    
    opp_sim_n_shared = tidyr::replace_na(opp_sim_n_shared,0)
    
  ) %>% 
  fdrop(.regex = 'count[0-9]', .cols = c('min1_in_dif', 'min1_ou_dif'))  

TAB_ds[,'rankp_d_max']   = rowMaxs( TAB_ds[,  grep( 'rankp_d', names(TAB_ds), value = T) ] %>% abs() %>% as.matrix() )
TAB_ds[,'inT_min1_max']  = rowMaxs( TAB_ds[,  grep( 'inT_min1_p', names(TAB_ds), value = T) ] %>% abs() %>% as.matrix(), na.rm = T )
TAB_ds[,'ouT_min1_max']  = rowMaxs( TAB_ds[,  grep( 'ouT_min1_p', names(TAB_ds), value = T) ] %>% abs() %>% as.matrix(), na.rm = T )
TAB_ds[,'min1_min70']    = apply(   TAB_ds[,  grep( 'inT_min1_p|ouT_min1_p', names(TAB_ds), value = T) ], 1, function(x) { sum(x>=0.7,na.rm = T) }) 
TAB_ds[,'games_r_in_avg']  = rowMeans( TAB_ds[,  grep( 'games_r_in(.)*(H|A)$', names(TAB_ds), value = T) ] %>% as.matrix() ) %>% round(2) 
TAB_ds[,'games_r_out_avg'] = rowMeans( TAB_ds[,  grep( 'games_r_out(.)*(H|A)$', names(TAB_ds), value = T) ] %>% as.matrix() ) %>% round(2)
TAB_ds[,'min2_p_max']    = rowMaxs( TAB_ds[,  grep( 'min2_p(.)*(H|A)$', names(TAB_ds), value = T) ] %>% as.matrix() ) %>% round(2)

TAB_ds = TAB_ds %>%
  fmutate( min1_max_sum = inT_min1_max + ouT_min1_max )

TAB_ds[,'n_nas']          = apply(TAB_ds, 1, function(x){ sum(is.na(x))})

## ----------------------------------------------------------
# SAVE
## ----------------------------------------------------------

saveRDS(TAB_ds, paste('data/ftb/stats_', as.Date(date_match), ".rds", sep = ''))
arrow::write_parquet(TAB_ds, 'data/ftb/TAB_stats.parquet')














