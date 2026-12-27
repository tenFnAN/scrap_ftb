


# DEFINITIONS -------------------------------------------------------------

date_match            = as.Date(Sys.time())
Y                     = 'score'
TAB_team_similars_change = readRDS( 'data/TAB_text_similars_change.rds' ) 
CONST_add             = 1

bag_reprezentacje     = c('mistrzostwa-świata', 'liga-narodów-uefa', 'euro', 'puchar-narodów-afryki', 'mecze-towarzyskie')

# FUNCS -------------------------------------------------------------------
lastmon <- function(x) 7 * floor(as.numeric(x-1+4)/7) + as.Date(1-4, origin="1970-01-01")
prop_q = function(x, by = 0.05){fquantile(x, seq(0,1,by), na.rm=T)}
quantInv <- function(distr, value) ecdf(distr)(value)
fjoin = collapse::join
tidy_slice_rows <- function(ds, by_, iloc = 1){
  ds = data.table::as.data.table(ds)
  inx <- ds[, .I[1:min(.N, iloc)], by = by_]$V1
  as.data.frame(ds[inx])
}
tidy_rownumber = function(ds, by_, col_name = 'id'){
  ds = data.table::as.data.table(ds) 
  ds[, (col_name) := as.integer(row.names(.SD)), by = by_] 
  as.data.frame(ds)
}
fdrop = function(.d, .cols = NULL, .regex = NULL){ 
  .col_del = tidy_column_selector(.d, .cols = .cols, .regex = .regex)
  if(length(.col_del) >= 1){
    fselect(.d,  .col_del)  <- NULL
  } 
  .d
}
feature_wtime_exp = function(.col_date, .start_date = as.Date(Sys.time()), .speed = 250, .min = 0){
  pmax(round(exp(-( as.integer( .start_date - .col_date ) )^2/(2*(1 * .speed)^2)),2), .min)
}
feature_ema_weight = function(N){ 
  alpha <- 2/(N + 1)
  w <- (1-alpha)^(0:(N-1))
  weights <- rev(w) 
  return(weights)
}

tidy_column_selector = function(.d, .cols = NULL, .regex = NULL, .difference = F){
  .col_del = .col_del_r = c()
  if(!is.null(.regex)){
    .col_del_r = names(gvr(.d, vars = .regex))
  } 
  if(!is.null(.cols)){
    .col_del   = intersect(names(.d), .cols) 
  } 
  
  if(.difference){
    setdiff(names(.d), funique(c(.col_del, .col_del_r)))
  }else{
    funique(c(.col_del, .col_del_r))
  } 
}

round_numeric = function(.d, .digit = 3, .cols = NULL, .regex = NULL){ 
  
  .col_round = tidy_column_selector(.d, .cols = .cols, .regex = .regex)
  if(is.null(.col_round)){
    collapse::ftransformv(.d, vars = is.numeric, FUN = function(x) { round(x,.digit) } ) 
  }else{
    collapse::ftransformv(.d, vars = .col_round, FUN = function(x) { round(x,.digit) } ) 
  } 
}

infinity_na   = function(.d, .value = NA, .cols = NULL, .regex = NULL){
  .col_fill = tidy_column_selector(.d, .cols = .cols, .regex = .regex) 
  if(is.null(.col_fill)){
    collapse::ftransformv(.d, vars = is.numeric, FUN = function(x) { ifelse(is.infinite(x), .value, x) } ) 
  }else{
    collapse::ftransformv(.d, vars = .col_fill, FUN = function(x) { ifelse(is.infinite(x), .value, x) } ) 
  } 
  
}

ffillna = function(.d, .value = 0, .cols = NULL, .regex = NULL){ 
  .col_fill = tidy_column_selector(.d, .cols = .cols, .regex = .regex)
  if(is.null(.col_fill)){
    ftransformv(.d, 
                vars = is.numeric, 
                FUN = function(x){data.table::nafill(x, fill = .value)} ) 
  }else{
    ftransformv(.d,
                vars = .col_fill,
                FUN  = function(x){data.table::nafill(x, fill = .value)})
  }  
}

make_list <- function(df, add_faza = FALSE) {
  out <- df %>%
    fsubset(between(data, date_match, date_match + CONST_add)) %>%
    fmutate(
      h       = as.numeric(substr(godzina, 1, 2)),
      uniq_id = paste(data, team_a, team_b, kraj, liga_nr, sep = "|")
    ) %>%
    fsubset(
      !(kraj %in% c("Hiszpania", "Włochy") & liga_nr %in% c("4", "5")) &
        !(kraj %in% c("Algieria", "Maroko") & liga_nr %in% c("2")) &
        !(kraj %in% c("Burundi", "San Marino", "Angola", "Dominikana", "Rosja", "Białoruś"))
    ) %>%
    roworder(h)
  
  if (!add_faza) {
    out <- out %>% fmutate(odds_u_2_5 = NA, odds_u_3_5 = NA, odds_u_4_5 = NA)
  }
  
  out %>%
    fselect(uniq_id, data, godzina, kraj, liga, liga_nr, team_a, team_b, faza) %>%
    fmutate(
      date_rank = lastmon(as.Date(data)),
      g         = as.numeric(gsub(":", ".", godzina))
    ) %>%
    funique()
}
make_team_view <- function(df, side = c("H","A"), kind = c("score","unscore")) {
  side <- match.arg(side)
  kind <- match.arg(kind)
  
  if (side == "H") {
    team_col <- "team_a"
    scored   <- "team_score_a"
    conceded <- "team_score_b"
  } else {
    team_col <- "team_b"
    scored   <- "team_score_b"
    conceded <- "team_score_a"
  }
  
  out <- df[, c("data","kraj","liga","liga_nr", team_col, scored, conceded)] %>%
    fmutate(
      venue = side,
      score = team_score_a + team_score_b
    )
  
  # rename team
  names(out)[names(out) == team_col] <- "team"
  
  if (kind == "score") {
    names(out)[names(out) == scored] <- "team_score"
    out <- out[, setdiff(names(out), conceded)]
  } else {
    names(out)[names(out) == conceded] <- "team_unscore"
    out <- out[, setdiff(names(out), scored)]
  }
  
  out
}


feat_strength_in_out <- function(.tab_in, .tab_out, .tab_sched, .date = date_match) {
  
  summarize_in <- function(df) {
    df %>%
      fmutate(weight_timeExp = feature_wtime_exp(data, .date, 75, 0.05)) %>%
      fgroup_by(kraj, liga, liga_nr, team) %>%
      fsummarise(
        maxd      = max(data),
        avg_IN    = weighted.mean(team_score, weight_timeExp),
        avg       = weighted.mean(score, weight_timeExp),
        n         = fnobs(data),
        p_more_3  = weighted.mean(score >= 3, weight_timeExp),
        p_more_4  = weighted.mean(score >= 4, weight_timeExp),
        sd_weight = sqrt(Hmisc::wtd.var(score, weight_timeExp, na.rm = TRUE))
      ) %>%
      fsubset(maxd >= .date - 120) %>%
      fselect(-maxd) %>%
      fgroup_by(kraj, liga, liga_nr) %>%
      fmutate(avg_IN_rankp = percent_rank(avg_IN)) %>%
      fungroup()
  }
  
  summarize_out <- function(df) {
    out <- df %>%
      fmutate(weight_timeExp = feature_wtime_exp(data, .date, 75, 0.05)) %>%
      fgroup_by(kraj, liga, liga_nr, team) %>%
      fsummarise(
        maxd    = max(data),
        avg_OUT = weighted.mean(team_unscore, weight_timeExp)
      ) %>%
      fsubset(maxd >= .date - 120) %>%
      fselect(-maxd) %>%
      fgroup_by(kraj, liga, liga_nr) %>%
      fmutate(avg_OUT_rankp = percent_rank(avg_OUT)) %>%
      fungroup()
    out
  }
  
  aggregate_weighted <- function(df) {
    df %>%
      fgroup_by(kraj, team) %>%
      fmutate(n_w = n / sum(n)) %>%
      fmutate(across(
        c("avg_IN","avg","avg_OUT","p_more_3","p_more_4","sd_weight","avg_IN_rankp","avg_OUT_rankp"),
        list(weighted.mean),
        w = n_w, na.rm = TRUE
      )) %>%
      fungroup() %>%
      fselect(-n_w)
  }
  
  fill_emptys <- function(tb_, sched) {
    tb_emptys <- sched[, c("kraj","liga","liga_nr","team_a","team_b")] %>%
      reshape2::melt(c("kraj","liga","liga_nr")) %>%
      fselect(-variable) %>%
      frename(team = value) %>%
      fjoin(tb_, on = c("kraj","liga","liga_nr","team"), how = "anti")
    
    if (nrow(tb_emptys) >= 1) {
      tb_emptys_fill <- tb_ %>%
        fsubset(team %in% tb_emptys$team) %>%
        roworderv("n", decreasing = TRUE) %>%
        fdrop(c("kraj","liga","liga_nr")) %>%
        fjoin(tb_emptys, on = "team", how = "inner") %>%
        tidy_slice_rows(c("kraj","liga","liga_nr","team"))
      
      tb_ <- bind_rows(tb_, tb_emptys_fill)
    }
    tb_
  }
  
  in_  <- summarize_in(.tab_in)
  out_ <- summarize_out(.tab_out)
  
  tb_ <- in_ %>%
    fjoin(out_, on = c("kraj","liga","liga_nr","team"), how = "left") %>%
    aggregate_weighted()
  
  tb_ <- fill_emptys(tb_, .tab_sched)
  
  round_numeric(tb_, 2)
}
rol_ema = function(x,n,na.rm){ 
  RcppRoll::roll_meanr(x = x, n = n, weights = feature_ema_weight(n), na.rm = T) 
}

feat_roll_stats = function(.d, y_name, var_type, grp_ = c('kraj', 'team'), lag_y = F ){
  # .d = TAB_score[TAB_score$venue=='H',]
  # .d = TAB_unscore %>% dplyr::filter(team == 'Cracovia') %>% dplyr::arrange(data)
  
  # y_name = 'team_score'  # y_name = 'score'   y_name = 'team_unscore'
  # var_type = 'rol_inT_'
  # lag_y = F ; if_tail = T 
  # zastępuje wewnętrzne NA interpolacją liniową, zostawia leading NA
  fill_internal_na <- function(x) {
    if (all(is.na(x))) return(x)
    # znajdź pierwszy i ostatni nie-NA
    first_valid <- min(which(!is.na(x)))
    last_valid  <- max(which(!is.na(x)))
    # interpoluj tylko między nimi
    x[first_valid:last_valid] <- zoo::na.approx(
      x[first_valid:last_valid], 
      na.rm = FALSE
    )
    x
  }
  
  # wersja z fill forward (prostsza, bez interpolacji)
  fill_internal_na_locf <- function(x) {
    zoo::na.locf(x, na.rm = FALSE)  # last observation carried forward
  }
  safe_ema <- function(x, n) {
    x <- zoo::na.locf(x, na.rm = FALSE)
    # za mało obserwacji -> zwróć NA zamiast błędu
    if (sum(!is.na(x)) < n) return(rep(NA_real_, length(x)))
    TTR::EMA(x, n = n)
  }
  if(var_type %in% c('rol_inH_','rol_allH_','rol_allA_')){
    window_long_n = 4
  } else{
    window_long_n = 8
  }
  window_short_n = ceiling(window_long_n/2) 
  
  ds_f = .d %>%
    fmutate(score_sum = score) %>%
    # fsubset(team %in% c('TSC')) %>%
    frename('y' = y_name, .nse = FALSE) %>% 
    fsubset(!is.na(y)) %>%
    roworder(data) %>%  
    # tidy_rownumber(by_ = grp_,col_name = 'day_enum' ) %>%  
    # fmutate( day_enum = as.integer(day_enum)) %>%
    fgroup_by(grp_) %>%
    fmutate(lag_1 = data.table::shift(y,1)#, lag_d = abs(y-lag_1)
    ) %>%
    fungroup() %>%  
    {if (lag_y) { fgroup_by(.,grp_) %>% fmutate(.,y = data.table::shift(y) ) %>% fungroup(.) %>% fsubset(., !is.na(y)) } else { . } } %>%
    fgroup_by(grp_) %>%
    fmutate(n = fnobs(data) ) %>%
    fungroup() %>% 
    # fmutate(if_stay = n >= (window_long_n * 2) ) %>%
    fmutate(if_stay = n >= 10 ) %>%
    fsubset(if_stay) %>%
    # {if ((window_long_n * 1.5 - nrow(.)) >= window_long_n) { fsubset(.,n > window_long_n * 1.5) } else { . } } %>%
    fselect(-n, -if_stay) %>%
    # fsubset(team %in% c('Korona Kielce')) %>%
    fgroup_by(grp_) %>%
    fmutate(  
      # stats
      stat_avg       = TTR::EMA( y, n = window_short_n),
      stat_med_short = RcppRoll::roll_medianr(y, window_short_n, na.rm = T), 
      stat_med_long  = RcppRoll::roll_medianr(y, window_long_n*2, na.rm = T), 
      # avgs_own2  = percent_rank(y),
      stat_avgs_own  = quantInv(y, stat_avg) %>% TTR::EMA(.,n = window_short_n),
      # min4_last3= RcppRoll::roll_maxr(y, 3,  na.rm = T),
      # min4_last3= ifelse(min4_last3>=4, 1, 0),
      stat_max       = RcppRoll::roll_maxr(y, 5,  na.rm = T), 
      stat_max_all   = RcppRoll::roll_maxr(score_sum, 5,  na.rm = T), 
      # stat_sd        = RcppRoll::roll_sd(y, 5, align = 'center',fill = NA, na.rm = T ),
      stat_sd        = RcppRoll::roll_sd(score_sum, 4, align = 'right',fill = NA, na.rm = T ),
      stat_sd_delta     = stat_sd - lag(stat_sd),
      stat_sd_delta_sum = RcppRoll::roll_sumr(stat_sd_delta, 6, na.rm = T),
      
      stat_sd_long  = RcppRoll::roll_sdr(score_sum, 12),
      stat_sd_ratio = stat_sd / stat_sd_long,
      
      # sd             = rollapply(score, width = 5, FUN = sd, fill = NA, align = "center"),
      stat_lot       = RcppRoll::roll_sumr(y >= 2, 5, na.rm = T ),
      stat_min5       = RcppRoll::roll_sumr(y >= 5, 16, na.rm = T ),
      # stat_min1_p    = mean(y[weight_timeExp >= 0.99] >= 1, na.rm = T ), 
      stat_min1_p    = RcppRoll::roll_meanr(y >= 1, window_long_n), 
      # stat_lag_range = RcppRoll::roll_meanr(lag_d <= 1, window_long_n), 
      stat_min2_p    = RcppRoll::roll_meanr(score_sum >= 2, window_long_n), 
      stat_undr_2_5    = RcppRoll::roll_meanr(score_sum <= 2, window_long_n), 
      stat_min1_pall   = mean(y >= 1, na.rm = T ), 
      # cor       = TTR::runCor(y, day_enum, n = window_long_n, cumulative = T) , 
      # runcor_avg= TTR::runCor(stat_avg, day_enum, n = window_long_n, cumulative = F) , 
      # deviations
      # stat_macd       = (stat_med_short-stat_med_long) / stat_med_long,
      # stat_macd       = ifelse(stat_med_short == 0 & stat_med_long == 0, 0, stat_macd),
      # stat_macd       = ifelse(is.infinite(stat_macd), stat_med_short, stat_macd),
      # stat_macd       = fifelse(is.na(stat_macd), 0, stat_macd),
      # stat_macd       = TTR::EMA(stat_macd,n = window_short_n),
      stat_dev_max    = rol_ema( stat_max - stat_med_short , n = window_short_n ),  
      stat_run_q3     = rollapply(y, width = window_long_n, FUN = "quantile", p = .75, na.pad = T, align = 'right'),
      stat_run_q1     = rollapply(y, width = window_long_n, FUN = "quantile", p = .25, na.pad = T, align = 'right'),
      stat_iqr        = stat_run_q3 - stat_run_q1,
      # cv         = sd / stat_avg, #ifelse(stat_med_short == 0, stat_med_long, stat_med_short),
      # cv         = ifelse(is.infinite(cv), sd/2, cv),
      # cv         = rol_ema( cv , n = window_short_n  ),
      stat_bts        = rol_ema( y >= 1 & score_sum >= 1 & !(y == score_sum) , n = window_long_n  ),
      stat_t_last_timExp = quantile(weight_timeExp, 0.95),
      # --- NOWE: CV (normalizacja SD przez medianę) ---
      stat_cv = stat_sd / stat_med_short,
      stat_cv = ifelse(stat_med_short == 0 | is.infinite(stat_cv), NA_real_, stat_cv),
      stat_cv = fill_internal_na_locf(stat_cv),
      stat_cv = safe_ema(stat_cv, n = window_short_n),
      
      # Stabilność SD w czasie (CV z rolling SD) ---
      # "czy SD samo w sobie jest stabilne" - meta-wskaźnik powtarzalności
      stat_sd_stability = RcppRoll::roll_sd(stat_sd, window_long_n, align = 'right', fill = NA, na.rm = T),
      stat_sd_stability = stat_sd_stability / RcppRoll::roll_meanr(stat_sd, window_long_n, na.rm = T),
      stat_sd_stability = ifelse(is.infinite(stat_sd_stability) | is.nan(stat_sd_stability), NA_real_, stat_sd_stability),
      
      # stat_vr3 = zoo::rollapplyr(score_sum, width = 20, FUN = variance_ratio, q = 3, fill = NA),
      # Confidence Score = √n / SD (im wyższy tym lepsza estymacja) ---
      # nagradzamy dużo obserwacji + małe SD jednocześnie
      stat_confidence = sqrt(window_long_n) / (stat_sd + 0.01), # +0.01 zabezpieczenie przed /0
      stat_confidence = safe_ema(stat_confidence, n = window_short_n) 
    ) %>%
    fungroup() %>%
    round_numeric(2) %>% 
    # fsubset(day_enum > window_long_n) %>%
    fmutate(
      stat_med_long  = fifelse(is.na(stat_med_long), stat_med_short, stat_med_long),
      stat_min1_p    = ifelse(is.na(stat_min1_p), stat_min1_pall, stat_min1_p), 
      stat_ekstremum = stat_max,
      stat_max       = stat_dev_max + stat_med_short  
    ) %>% 
    dplyr::select(-stat_sd_long, -stat_sd_delta) %>%
    frename(. %>% gsub('stat_', var_type, x =. )) %>%  
    roworderv('data', decreasing = TRUE) %>%
    get_vars(vars = paste0(var_type, '|', grp_, '|data'), regex = T) 
 
  ds_f
}

## ----------------------------------------------------------

model_knn = function(dat, dat_tst, par_k = 4){
  ml_kn = knn.reg(train = dat %>% fselect(-score), y = dat$score, test = dat_tst, k = par_k)$pred 
  list( 'pred' = data.frame('ml' = 'kn', 'pred' = round(ml_kn,1) ) ) 
}

func_feature_KNN = function( ) {
  # browser()
  # X = .features
  cl = makeCluster( detectCores() )
  
  clusterEvalQ( cl, { pakiety = c('dplyr', 'FNN', 'collapse') ; sapply(pakiety, require, character.only = TRUE) })
  clusterExport(cl, c('model_knn' ,'X', 'TAB_knn'))
  
  TAB_feature =
    pbapply(TAB_match_list_today_long, 1, function(x){ 
      # for(i in 1:nrow(TAB_match_list_today_long)) {
      # x = TAB_match_list_today_long[2,]
      ds_tmp = TAB_knn %>% fsubset(kraj == x[['kraj']] & liga == x[['liga']] & team_a == x[['team_a']])
      tryCatch(model_knn(
        dat     = fselect(ds_tmp, X, 'score') %>% na.omit(),
        dat_tst = fsubset(ds_tmp, OPP == x[['team_b']]) %>% fselect(X)  ,
        par_k   = 3
      ), error = function(e) { list('pred' = data.frame('ml' = 'kn', 'pred' = NA ) )})$pred %>%
        fmutate(
          kraj = x[['kraj']], 
          liga = x[['liga']], 
          team = x[['team_a']]
        )
      # }
      
    } , cl = cl) %>% collapse::rowbind()   
  
  TAB_feature = fmutate(TAB_feature, pred = round(pred, 2))
  stopCluster(cl) 
  return(TAB_feature)
}

## ----------------------------------------------------------

get_opponent = function(data, team, date = as.Date(Sys.time()), days = 9999 ) {
  # team = 'Paris FC'
  data %>%
    fsubset((team_a == team | team_b == team) & data >= as.Date(date) - days & data < as.Date(date) ) %>%
    fmutate( venue = ifelse(team_a == team, 'H', 'A'),
             OPP   = ifelse(venue == 'H', team_b, team_a ) ) %>% 
    .$OPP %>% funique
}

get_last_opponent_stats = function(dat, team, opponents, date = as.Date(Sys.time()), days = 90 ) {
  dat %>%
    fsubset((team_a == team | team_b == team) & data >= as.Date(date) - days & data < as.Date(date) ) %>%
    fmutate( venue = ifelse(team_a == team, 'H', 'A'),
             OPP   = ifelse(venue == 'H', team_b, team_a )
    ) %>%
    fsubset(OPP %in% opponents ) %>%
    fmutate( 
      team_    = ifelse(venue == 'H', team_a, team_b ),
      win      = ifelse( (venue == 'H' & team_score_a > team_score_b) | (venue == 'A' & team_score_a < team_score_b), 1, 0),
      goal_d   = ifelse(venue == 'H', team_score_a - team_score_b, team_score_b - team_score_a ),
      goal_in  = ifelse(venue == 'H', team_score_a , team_score_b  ),
      goal_out = ifelse(venue == 'H', team_score_b , team_score_a  ),
      goal_sum = goal_in + goal_out,
      pkt      = ifelse(win ==1, 3, ifelse(team_score_a==team_score_b, 1, 0) ) )  %>%
    fselect(team_, OPP, win, goal_d, goal_in, goal_out, goal_sum, pkt, data )  
}
func_get_sameopp1 = function() {
  
  cl = makeCluster( detectCores() )
  
  clusterEvalQ( cl, { pakiety = c('dplyr', 'collapse' ) ; sapply(pakiety, require, character.only = TRUE) }) 
  clusterExport(cl, c('get_opponent', 'date_match', 'get_last_opponent_stats', 'TAB_match_list_today', 'ds_', 'TAB_strength_of_def' ))
  
  opp_ = pbapply(TAB_match_list_today[ ,c('uniq_id', 'team_a', 'team_b')], 1, function(x){ 
    
    # for(i in 1:nrow(TAB_ds)){
    # x = TAB_match_list_today[i ,c('team_a', 'team_b')]
    # matchs_selected_team_a = x$team_a
    # matchs_selected_team_b = x$team_b
    
    matchs_selected_team_a = x['team_a'] %>% as.character()
    matchs_selected_team_b = x['team_b'] %>% as.character()
    
    i_ = 1 ; list_opponent = c() ; days_ = 400
    # while(days_ <= 222 & length(list_opponent) <= 3  ) { # i_ <= 3 & i_ <= 10 
    # i_    = i_ + 1
    # days_ = days_ + 30
    
    list_opponent = intersect(
      get_opponent(data = ds_, team = matchs_selected_team_a,  days = days_, date = date_match  ),
      get_opponent(data = ds_, team = matchs_selected_team_b , days = days_, date = date_match  )
    )
  
    ds_team_1 = get_last_opponent_stats(
      dat       = ds_,
      team      = matchs_selected_team_a, 
      opponents = list_opponent, 
      date      = as.Date(date_match), 
      days      = days_ ) 
    
    ds_team_2 = get_last_opponent_stats(
      dat       = ds_, 
      team      = matchs_selected_team_b, 
      opponents = list_opponent,
      date      = as.Date(date_match), 
      days      = days_ )  
    
    rowbind(ds_team_1, ds_team_2) %>% fmutate(uniq_id = x['uniq_id'], days_lwr = days_)
    
    # }
    
  } , cl = cl) %>% collapse::rowbind()
  
  stopCluster(cl) 
  opp_
} 


# Helper: map goal_d do wyniku W/D/L
result_from_gd <- function(gd) {
  ifelse(gd > 0, "W", ifelse(gd < 0, "L", "D"))
}

# Główna funkcja: zbieżność vs wspólni przeciwnicy
compute_pair_similarity <- function(
    df,  
    d_cutoff = 90,        # maks. ile dni wstecz bierzemy (NULL = bez limitu)
    deltaD_max = 60,      # maks. różnica dni X vs Y dla tego samego OPP (NULL = bez limitu)
    max_common = 6,       # weź do N najświeższych wspólnych OPP (NULL = wszystkie)
    min_common = 4,       # minimum wspólnych OPP do wiarygodnej oceny
    lambda_fresh = 1/60,  # tłumienie za przeszłość: exp(-lambda * mean(day_ago))
    lambda_delta = 1/60,  # tłumienie za rozjazd czasowy: exp(-lambda * |Dx-Dy|)
    gmd_cap = 4,          # normalizacja GMD (4 bramki)
    sumdiff_cap = 3,      # normalizacja SumDiff (3 gole)
    weights = c(          # wagi kompozytu: (1-GMDnorm), OA, (1-SumDiffnorm)
      one_minus_gmd = 0.45,
      outcome_agree = 0.35,
      one_minus_sumdiff = 0.20
    )
) { 
  
  # Opcjonalny cutoff świeżości
  if (!is.null(d_cutoff)) {
    df <- df %>% filter(day_ago <= d_cutoff)
  }
  
  # Wylicz wynik po znaku goal_d (stabilniejsze niż kolumna win)
  df <- df %>%
    mutate(
      res = result_from_gd(goal_d)
    )
  
  # Rozdziel na X i Y, indeks po OPP
  x <- df %>% filter(team_ == funique(df$team_)[1]) %>%
    fselect(OPP, day_ago, goal_d, goal_sum, res) %>%
    rename(D_x = day_ago, gd_x = goal_d, sum_x = goal_sum, res_x = res)
  
  y <- df %>% filter(team_ == funique(df$team_)[2]) %>%
    fselect(OPP, day_ago, goal_d, goal_sum, res) %>%
    rename(D_y = day_ago, gd_y = goal_d, sum_y = goal_sum, res_y = res)
  
  # Tylko wspólni przeciwnicy
  shared <- x %>%
    inner_join(y, by = "OPP") %>%
    mutate(
      D_mean = (D_x + D_y) / 2,
      D_diff = abs(D_x - D_y)
    )
  
  if (nrow(shared) == 0) {
    return(list(
      summary = list(
        similarity_score = NA_real_,
        n_shared = 0L,
        confidence = "none",
        reason = "Brak wspólnych przeciwników po filtrach."
      ),
      detail = tibble()
    ))
  }
  
  # Opcjonalnie: filtr na różnicę czasu między meczami vs ten sam OPP
  if (!is.null(deltaD_max)) {
    shared <- shared %>% filter(D_diff <= deltaD_max)
  }
  
  if (nrow(shared) == 0) {
    return(list(
      summary = list(
        similarity_score = NA_real_,
        n_shared = 0L,
        confidence = "none",
        reason = "Wspólni przeciwnicy istnieją, ale ΔD przekracza limit."
      ),
      detail = tibble()
    ))
  }
  
  # Sortuj po świeżości i weź najświeższych max_common OPP
  shared <- shared %>% arrange(D_mean)
  if (!is.null(max_common) && nrow(shared) > max_common) {
    shared <- shared %>% slice_head(n = max_common)
  }
  
  n_shared <- nrow(shared)
  
  # Wagi: świeżość i zgodność czasowa
  w <- exp(-lambda_fresh * shared$D_mean) * exp(-lambda_delta * shared$D_diff)
  w <- w / sum(w)
  
  # Outcome Agreement (W/D/L zgodne)
  oa <- weighted.mean(shared$res_x == shared$res_y, w)
  
  # Goal-Margin Distance (różnica marginesu goli)
  gmd <- weighted.mean(abs(shared$gd_x - shared$gd_y), w)
  gmd_norm <- pmin(gmd / gmd_cap, 1)
  
  # Różnica sum goli (styl/otwartość)
  sumdiff <- weighted.mean(abs(shared$sum_x - shared$sum_y), w)
  sumdiff_norm <- pmin(sumdiff / sumdiff_cap, 1)
  
  # Kompozytowy similarity score (0–1)
  similarity <- weights["one_minus_gmd"] * (1 - gmd_norm) +
    weights["outcome_agree"] * oa +
    weights["one_minus_sumdiff"] * (1 - sumdiff_norm)
  
  # Dodatkowe podsumowanie stylu (poziom goli)
  avg_sum_x <- weighted.mean(shared$sum_x, w)
  avg_sum_y <- weighted.mean(shared$sum_y, w)
  
  # Flaga pewności na bazie liczby wspólnych OPP
  confidence <- dplyr::case_when(
    n_shared < min_common ~ "low",
    n_shared <= max(min_common + 1, 5) ~ "medium",
    TRUE ~ "high"
  )
  
  # detail <- shared %>%
  #   mutate(weight = w) %>%
  #   select(OPP, D_x, D_y, D_mean, D_diff,
  #          gd_x, gd_y, sum_x, sum_y, res_x, res_y, weight)
  
  tibble(
    uniq_id = df$uniq_id[1],
    n_shared = n_shared,
    confidence = confidence,
    similarity_score = round(as.numeric(similarity), 3),
    outcome_agreement = round(oa, 3),
    margindiff = round(gmd, 3),
    margindiff_nrom = round(gmd_norm, 3),
    sumdiff = round(sumdiff, 3),
    sumdiff_norm = round(sumdiff_norm, 3),
    # avg_sum_x = round(avg_sum_x, 2),
    # avg_sum_y = round(avg_sum_y, 2)
  )
}

## ----------------------------------------------------------
