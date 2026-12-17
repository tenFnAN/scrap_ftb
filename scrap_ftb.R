library(optparse) 
# 1.1. PREPARE PARAMETERS ##############################################################
optionsList <- list( 
  make_option(c("--type","-s"), default='schedule',help=" "),
  make_option(c("--start_i"), type = "integer", default = 1,
              help = "Początkowy indeks iteracji"),
  make_option(c("--end_i"), type = "integer", default = Inf,
              help = "Końcowy indeks iteracji") 
)  
parser = OptionParser(option_list = optionsList)
arguments = parse_args(parser) 
# 2.1. PARSE PARAMETERS ##############################################################
ARG_TYPE = as.character(arguments$type)  
ARG_iter_start = arguments$start_i
ARG_iter_end = arguments$end_i

#load libs
# Rscript scrap_ftb.R --type schedule
# Rscript scrap_ftb.R --type update

library(dplyr)  ; library(collapse)  ; library(data.table)   
library(rvest)  ; library(polite)    ; library(stringr)   ; library(readr)

source('functions.R')

# 1.0. CONST INIT ##############################################################
date_       = as.Date(Sys.time())
seq_sampler = seq(0.5, 1.5, 0.2)
SELE_HIDE   = if(Sys.info()['sysname'] == 'Windows'){F}else{T}
# scrap_start_session(.hide = T, check = F)
scrap_pilka_ = function(.url, .liga_nr = '1', .if_all_season = F, .time_break = 1.5, .attempt = 1L, .max_tries = 3L, ...){
  # match.call zwraca nazwe wywolywanej funkcji
  # browser() 
  
  .log_file = ifelse(.if_all_season, stringr::str_glue('log/log_ftb_history_all.txt'), stringr::str_glue('log/log_ftb_history_update.txt')) 
  tryCatch({
    cat(paste0('\n',as.Date(Sys.time()), '|', .url) , file = stringr::str_glue('{.log_file}'), append = T)
    scrap_navigate(.url)
    
    if( .if_all_season  ){ 
      # kopiujesz XPATH  
      # xpaths_ = '/html/body/div[3]/div[1]/div/div/main/div[4]/div[2]/div[1]/div[1]/div/div/a'
      
      click_extend = tryCatch(remote_driver$findElement(using = 'link text', value = 'Pokaż więcej meczów'), error = function(e) { 'empty'})
      while( class(click_extend) == 'webElement' ){ 
        click_output = tryCatch(click_extend$sendKeysToElement(list("R Cran", key = "enter")), error = function(e) NA  )
        click_output = tryCatch(click_extend$clickElement(), error = function(e) NA  ) 
        Sys.sleep( sample(seq_sampler, 1) )
        
        click_extend = tryCatch(remote_driver$findElement(using = 'link text', value = 'Pokaż więcej meczów'), error = function(e) { 'empty'})
      } 
    }
    
    Sys.sleep( sample(seq(0.1, 0.6, 0.2), 1) )
    remote_driver$deleteAllCookies()
    print("start scrap")
    www_       = remote_driver$getPageSource()[[1]] %>% read_html()  
    print("start read html")
    
    kraj_      = html_nodes(www_, '.breadcrumb__link') %>% html_text() %>% .[2]
    liga_      = html_nodes(www_, '.heading__name') %>% html_text() %>%
      gsub(x = ., pattern = paste0(kraj_, ': '), replacement = '') %>%
      gsub(x = ., pattern = 'Â', replacement = '') %>%
      gsub(x = ., pattern = ' -', replacement = '') %>%
      gsub(x = ., pattern = '- ', replacement = '') %>%
      str_trim() %>%
      gsub(x = ., pattern = ' ', replacement = '-') %>%
      tolower()
    season_    = html_nodes(www_, '.heading__info') %>% html_text() 
    # www_ %>% html_nodes('.event__round') %>% polite::html_attrs_dfr() %>% fselect(faza = .text)
    # www_ %>% html_element("h1")
    # length(www_ %>% html_nodes('.event__stageTime'))
    
    n_match = length(www_ %>% html_nodes('.event__stageTime'))
    cat(paste0('|nrow tb_', n_match), file = stringr::str_glue('{.log_file}'), append = T)
    if( n_match == 0 ){ return() }
    
    # Sys.sleep( sample(seq_sampler, 1) ) 
    # 15.03.23 -> usuneli wynik z pierwszej polowy meczu
    # score_half_a = www_ %>% html_nodes('.event__participant--home') %>% polite::html_attrs_dfr() %>% fsubset(grepl('1$', class)) %>% fselect(team_score_half_a = .text)
    score_half_a = www_ %>% html_nodes('.event__participant--home') %>% polite::html_attrs_dfr() %>% fselect(team_score_half_a = .text)
    score_half_b = www_ %>% html_nodes('.event__participant--away') %>% polite::html_attrs_dfr() %>% fselect(team_score_half_b = .text)
    score_half_a = if(nrow(score_half_a) != n_match ){data.frame('team_score_half_a' = '')}else{score_half_a}
    score_half_b = if(nrow(score_half_b) != n_match ){data.frame('team_score_half_b' = '')}else{score_half_b}
    nro_ = nrow(www_ %>% html_nodes('.event__score--home') %>% polite::html_attrs_dfr() %>%  fselect(team_score_a = .text))
    
    tb_ = bind_cols(
      www_ %>% html_nodes('.event__stageTime') %>% polite::html_attrs_dfr() %>%fselect(data = .text) %>% tidyr::separate(col = 'data', sep = ' ', into = c('data', 'godzina')),
      www_ %>% html_nodes('.event__homeParticipant') %>% polite::html_attrs_dfr() %>% fselect(team_a = .text) %>% dplyr::slice(1:nro_),
      www_ %>% html_nodes('.event__awayParticipant') %>% polite::html_attrs_dfr() %>% fselect(team_b = .text) %>% dplyr::slice(1:nro_),
      www_ %>% html_nodes('.event__score--home') %>% polite::html_attrs_dfr() %>%  fselect(team_score_a = .text),
      www_ %>% html_nodes('.event__score--away') %>% polite::html_attrs_dfr() %>%  fselect(team_score_b = .text),
      score_half_a,
      score_half_b,
      www_ %>% html_nodes('.event__match') %>% polite::html_attrs_dfr() %>% fselect(link_kursy = id) %>% fmutate(link_kursy = substring(link_kursy, 5)) %>% dplyr::slice(1:nro_)
    ) %>%
      fmutate( month = substring(data, 4,5), year = NA) %>%  
      fmutate(across(grep('score_(a|b)', names(.), value = T), parse_number )) %>%
      fmutate(team_score_half_a = ifelse(str_length(team_score_half_a) >= 3 & is.character(team_score_half_a), NA, team_score_half_a),
              team_score_half_b = ifelse(str_length(team_score_half_b) >= 3 & is.character(team_score_half_b), NA, team_score_half_b))
    # 
    print('start loop')
    id_event_time = gregexpr('Zobacz szczegóły meczu', www_)[[1]]
    id_info_      = gregexpr('event__title--name', www_)[[1]]
    for(row in 1:nrow(tb_)){
      # print(row)
      # row = 5 
      i_ = ifelse(row==length(id_event_time),
                  id_event_time[row] + ifelse(length(id_event_time) >= 3 | id_event_time == -1, diff(id_event_time) %>% median, 555 ) , 
                  id_event_time[row+1])
      if( is.na(i_) ) { next }
      match_ = substring(www_, id_event_time[row] -111 , i_ )  
      
      # runda / kolejka
      match_   = substring(match_, 1, gregexpr('event__time', match_)[[1]][1])
      id_round = gregexpr('event__round', match_)[[1]] 
      
      #faza 
      id_info_tmp = tail(id_info_[id_info_ < id_event_time[row]],1)
      match_stage = substring(www_, id_info_tmp +27, id_info_tmp + 100)
      match_stage = substring(match_stage, 1, gregexpr('>', match_stage)[[1]][1]-2 ) 
      #kolejka
      if( length(id_round) >= 2 || id_round != -1 ){
        match_round = substring(match_, gregexpr('event__round', match_)[[1]]  ) 
        match_round = substring(match_round, gregexpr('static', match_round)[[1]][1]+8, gregexpr('</div', match_round)[[1]][1]-1  )[1]
      } else{
        match_round = NA
      } 
      tb_[row,'faza']    = match_stage 
      tb_[row,'kolejka'] = match_round  
    }
    print('end loop')
    #print(nrow(tb_))                            
    # 
    if (.if_all_season) {
      # Historical/full-season mode: obtain the reference year from a match page.
      match_url <- stringr::str_glue(
        'https://www.flashscore.pl/mecz/{tb_$link_kursy[[1]]}/'
      )
      tryCatch(
        scrap_navigate(match_url),
        error = function(e) {
          cat(
            paste0('|match-page navigation error|', conditionMessage(e)),
            file = .log_file,
            append = TRUE
          )

          if (exists('remote_driver', envir = .GlobalEnv)) {
            try(remote_driver$close(), silent = TRUE)
            rm(remote_driver, envir = .GlobalEnv)
          }
          if (exists('pid', envir = .GlobalEnv)) {
            rm(pid, envir = .GlobalEnv)
          }

          scrap_start_session()
          scrap_navigate(match_url)
        }
      )
      year_1strow <- remote_driver$getPageSource()[[1]] %>%
        read_html() %>%
        html_node('.duelParticipant__startTime') %>%
        html_text() %>%
        str_sub(7, 10) %>%
        as.numeric()
      tb_[1, 'year'] <- year_1strow

      tb_ <- tb_ %>%
        fmutate(
          year = zoo::na.locf0(year),
          kolejka = zoo::na.locf0(kolejka),
          month = as.numeric(substring(data, 4, 5)),
          day = as.numeric(substring(data, 1, 2))
        ) %>%
        fmutate(
          new_year = as.integer(month > lag(month)),
          new_year_ = new_year > 0
        ) %>%
        tidy_rownumber('new_year_', col_name = 'year_dif') %>%
        fmutate(
          year_dif = as.integer(year_dif),
          year2 = ifelse(new_year == 1, year - year_dif, year),
          year2 = ifelse(is.na(year2), year, year2) %>% cummin(),
          data = as.Date(paste(year2, month, day, sep = '-'))
        )
      cat(
        paste0('|change_year', sum(tb_$new_year, na.rm = TRUE)),
        file = .log_file,
        append = TRUE
      )
      tb_ <- tb_ %>%
        fselect(-year, -year2, -new_year, -new_year_, -year_dif, -month, -day)
    } else {
      # Update mode: these pages contain completed matches; infer the year
      # from today's date without opening an individual match page.
      today <- Sys.Date()
      current_year <- as.integer(format(today, '%Y'))
      month <- as.integer(substr(tb_$data, 4, 5))
      day <- as.integer(substr(tb_$data, 1, 2))
      dates_this_year <- lubridate::make_date(current_year, month, day)
      inferred_dates <- as.Date(ifelse(dates_this_year > today,
                                       lubridate::make_date(current_year - 1L, month, day),
                                       dates_this_year),
                                origin = '1970-01-01')
      keep <- !is.na(inferred_dates) &
        inferred_dates >= today - 7L & inferred_dates <= today

      tb_ <- tb_[keep, , drop = FALSE]
      tb_$data <- inferred_dates[keep]
      tb_ <- tb_ %>% fselect(-month, -year)
      if (nrow(tb_) == 0L) {
        return(NULL)
      }
    }

    tb_ <- tb_ %>%
      fmutate(
        kraj = kraj_,
        liga = liga_,
        liga_nr = .liga_nr,
        liga_ = paste0(liga_, '|', season_)
      )
    
    # https://www.flashscore.pl/mecz/h6LUUFhp/#/zestawienie-kursow/powyzej-ponizej/koniec-meczu
    Sys.sleep(.time_break)
    try(remote_driver$navigate("about:blank"), TRUE) 
    tb_
  }, error = function(e){
    cat(
      paste0(
        '|error attempt=', .attempt, '/', .max_tries,
        '|url=', .url,
        '|message=', conditionMessage(e)
      ),
      file = .log_file,
      append = TRUE
    )

    if (.attempt >= .max_tries) {
      cat('|giving up', file = .log_file, append = TRUE)
      return(NULL)
    }

    # Zamknij bieżącą sesję, jeśli istnieje, przed uruchomieniem kolejnej.
    if (exists('remote_driver', envir = .GlobalEnv)) {
      try(remote_driver$close(), silent = TRUE)
      rm(remote_driver, envir = .GlobalEnv)
    }
    if (exists('pid', envir = .GlobalEnv)) {
      rm(pid, envir = .GlobalEnv)
    }

    Sys.sleep(min(2 ^ (.attempt - 1L), 8))
    scrap_start_session()

    scrap_pilka_(
      .url = .url,
      .liga_nr = .liga_nr,
      .if_all_season = .if_all_season,
      .time_break = .time_break,
      .attempt = .attempt + 1L,
      .max_tries = .max_tries
    )
  })
}

scrap_schedule = function(.url, .liga_nr, .attempt = 1L, .max_tries = 3L, ...){
  tryCatch({
    #print('inside func')
    cat(paste0('\n', date_, '|', .url) , file = str_glue('log/log_ftb_schedule.txt'), append = T) 
    
    scrap_navigate(.url)
    #  
    Sys.sleep( sample(seq_sampler, 1) )
    www_ = remote_driver$getPageSource()[[1]] %>%
      read_html() 
    cat('|read.html', file = str_glue('log/log_ftb_schedule.txt'), append = T)
    # www_ = read_html(.url)  
    kraj_      = html_nodes(www_, '.breadcrumb__link') %>% html_text() %>% .[2]
    liga_      = html_nodes(www_, '.heading__name') %>% html_text() %>%
      gsub(x = ., pattern = paste0(kraj_, ': '), replacement = '') %>%
      gsub(x = ., pattern = 'Â', replacement = '') %>%
      gsub(x = ., pattern = ' -', replacement = '') %>%
      gsub(x = ., pattern = '- ', replacement = '') %>%
      str_trim() %>%
      gsub(x = ., pattern = ' ', replacement = '-') %>%
      tolower()
    season_    = html_nodes(www_, '.heading__info') %>% html_text() 
    # faza_  = html_nodes(www_, '.container__livetable') %>%
    #   html_nodes('.headerLeague__title') %>%
    #   html_nodes('.event__titleBox') %>%
    #   html_text() %>%
    #   .[1]
    
    faza_  = html_nodes(www_, '.headerLeague__title') %>%
      html_text()
    
    if( any(grepl('Play|Baraż|Spadek|Awans', faza_)) ){
      faza_ = 'play_off'
    }
    
    if( length(www_ %>% html_nodes('.event__round')) == 0 ){
      cat('|nrow tb_0', file = str_glue('log/log_ftb_schedule.txt'), append = T)
      # return(invisible(NA))
      return()
    }
    #print('before tb_base')
    tb_base = data.frame(kraj    = kraj_,
                         liga    = liga_,
                         liga_nr = .liga_nr,
                         liga_   = paste0(liga_, '|', season_),
                         faza    = faza_)
    # www_ %>% html_nodes('.event__round') %>% polite::html_attrs_dfr() %>% fselect(faza = .text)
    # www_ %>% html_element("h1")  
    #print('before tb')
    #print(nrow(tb_base))
    nro_ =  www_ %>% html_nodes('.event__stageTime') %>% polite::html_attrs_dfr() %>% fselect(data = .text) %>% tidyr::separate(col = 'data', sep = ' ', into = c('data', 'godzina')) %>% nrow
    tb_ = tryCatch(
      bind_cols(
        www_ %>% html_nodes('.event__stageTime') %>% polite::html_attrs_dfr() %>% fselect(data = .text) %>% tidyr::separate(col = 'data', sep = ' ', into = c('data', 'godzina')),
        www_ %>% html_nodes('.event__homeParticipant') %>%polite::html_attrs_dfr() %>% fselect(team_a = .text) %>% dplyr::slice(1:nro_),
        www_ %>% html_nodes('.event__awayParticipant') %>%polite::html_attrs_dfr() %>% fselect(team_b = .text) %>% dplyr::slice(1:nro_), 
        www_ %>% html_nodes('.event__match') %>%polite::html_attrs_dfr() %>% fselect(link_kursy = id) %>% fmutate(link_kursy = substring(link_kursy, 5)) %>% dplyr::slice(1:nro_)
      ) %>%
        fmutate(month = substring(data, 4,5), year = NA), 
      error = function(e){ NA } )
    
    # if( nrow(tb_) == 0 ){
    #   tb_ = bind_cols(
    #     www_ %>% html_nodes('.event__stageTime') %>% polite::html_attrs_dfr() %>% fselect(data = .text) %>% tidyr::separate(col = 'data', sep = ' ', into = c('data', 'godzina')),
    #     www_ %>% html_nodes('.event__homeParticipant') %>%polite::html_attrs_dfr() %>% fselect(team_a = .text),
    #     www_ %>% html_nodes('.event__awayParticipant') %>%polite::html_attrs_dfr() %>% fselect(team_b = .text), 
    #     www_ %>% html_nodes('.event__match') %>%polite::html_attrs_dfr() %>% fselect(link_kursy = id) %>% fmutate(link_kursy = substring(link_kursy, 5))
    #   ) %>%
    #     fmutate(month = substring(data, 4,5), year = NA) 
    # }
    tb_[,'link_match'] = www_ %>% html_nodes("a.eventRowLink") %>% html_attr("href") %>% .[1:nro_]
    
    cat(paste0('|nrow tb_', nrow(tb_)), file = str_glue('log/log_ftb_schedule.txt'), append = T)
    ##
    tz <- "Europe/Warsaw"
    now <- as.POSIXct(Sys.time(), tz = tz)
    end <- now + 14 * 24 * 60 * 60
    
    day <- as.integer(substr(tb_$data, 1, 2))
    month <- as.integer(substr(tb_$data, 4, 5))
    clock <- stringr::str_extract(tb_$godzina, "\\b\\d{1,2}:\\d{2}\\b")
    year_now <- as.integer(format(now, "%Y", tz = tz))
    
    make_kickoff <- function(year) {
      as.POSIXct(
        sprintf("%04d-%02d-%02d %s", year, month, day, clock),
        format = "%Y-%m-%d %H:%M",
        tz = tz
      )
    }
    
    kickoff_this_year <- make_kickoff(year_now)
    kickoff_next_year <- make_kickoff(year_now + 1L)
    
    in_this_year <- !is.na(kickoff_this_year) &
      kickoff_this_year >= now &
      kickoff_this_year <= end
    
    in_next_year <- !is.na(kickoff_next_year) &
      kickoff_next_year >= now &
      kickoff_next_year <= end
    
    keep <- in_this_year | in_next_year
    
    if (!any(keep)) {
      return(NULL)
    }
    
    kickoff <- kickoff_this_year
    use_next_year <- !in_this_year & in_next_year
    kickoff[use_next_year] <- kickoff_next_year[use_next_year]
    
    tb_ <- tb_[keep, , drop = FALSE]
    tb_$data <- as.Date(kickoff[keep], tz = tz)
    
    ##
    # scrap_navigate( stringr::str_glue('https://www.flashscore.pl/mecz/{tb_$link_kursy[[1]]}/') ) 
    # tb_[1,'year'] = remote_driver$getPageSource()[[1]] %>%
    #   read_html() %>% html_node('.duelParticipant__startTime') %>% html_text() %>% str_sub(7, 10) %>% as.numeric()
    # #print('after year')
    # if(is.na(tb_[1,'year'])){
    #   tb_[1,'year'] = lubridate::year(Sys.time())
    # }
    # #  
    # tb_ = tb_ %>%
    #   fmutate(
    #     year  = zoo::na.locf0(year),
    #     month = as.numeric(substring(data, 4,5)),
    #     day   = as.numeric(substring(data, 1,2)
    #   ) %>% 
    #   fmutate(
    #     godzina  = gsub('TWK', '', godzina),
    #     new_year = as.integer(month > dplyr::lead(month)),
    #     year2    = ifelse(dplyr::lag(new_year)==1, year+1, year), 
    #     year2    = ifelse(is.na(year2), year, year2) %>% cummax(),
    #     data     = as.Date(paste(year2, month, day, sep = '-') )
    #   ) %>%
    #   fselect(-year, -year2, -new_year, -month, -day) %>% 
    #   fsubset(!grepl('Przeł.', godzina)) %>%
    #   bind_cols(tb_base)
    # print('after bind_cols') 
    tb_ <- tb_ %>%
      fselect(-month, -year) %>%
      fmutate(godzina = gsub("TWK", "", godzina)) %>%
      fsubset(!grepl("Przeł\\.", godzina)) %>%
      bind_cols(tb_base)
    
    tb_
  }, error = function(e) {
    cat(
      paste0(
        '|error attempt=', .attempt, '/', .max_tries,
        '|url=', .url,
        '|message=', conditionMessage(e)
      ),
      file = str_glue('log/log_ftb_schedule.txt'),
      append = TRUE
    )

    if (.attempt >= .max_tries) {
      cat('|giving up', file = str_glue('log/log_ftb_schedule.txt'), append = TRUE)
      return(NULL)
    }

    # Close the current browser session before opening another one.
    # The active scrap_start_session() definition does not set a `pid`,
    # so scrap_kill_session() cannot reliably be used here.
    if (exists('remote_driver', envir = .GlobalEnv)) {
      try(remote_driver$close(), silent = TRUE)
      rm(remote_driver, envir = .GlobalEnv)
    }

    Sys.sleep(min(2 ^ (.attempt - 1L), 8))
    scrap_start_session()

    scrap_schedule(
      .url = .url,
      .liga_nr = .liga_nr,
      .attempt = .attempt + 1L,
      .max_tries = .max_tries
    )
  })
}

scrap_odds = function(.lnk, .id_match, ...){
  
  tryCatch({       
    # 
    tb_odds = data.frame('link_kursy' = .id_match, 'odds_u_2_5' = NA, 'odds_u_3_5' = NA, 'odds_u_4_5' = NA) 
    .url = gsub('\\?mid', 'kursy/powyzej-ponizej/koniec-meczu/?mid', .lnk)
    # .url = gsub("szczegoly", "kursy/powyzej-ponizej/koniec-meczu", .lnk)
    # cat('\n start' , file = str_glue('log/log_ftb_odds.txt'), append = T) 
    # cat(paste0('\n', .url) , file = str_glue('log/log_ftb_odds.txt'), append = T) 
    # scrap_start_session()
    scrap_navigate( .url )    
    # Sys.sleep( sample(seq_sampler, 1) )
    Sys.sleep( 0.3 )
    remote_driver$deleteAllCookies()
    Sys.sleep( 0.1 )
    www_ = remote_driver$getPageSource()[[1]] %>% 
      read_html()
    Sys.sleep( sample(seq_sampler, 1) )
    
    tab_selected = www_ %>%  
      html_nodes('.detailOver') %>% 
      html_node('.selected') %>% 
      html_text()
    
    if(length(tab_selected) != 0 && tab_selected != 'Kursy'){
      xp_ = '/html/body/div[4]/div[1]/div/div[1]/main/div[5]/div[1]/div[5]/div/section/div[1]/div/div[2]/div/button[2]'
      
      click_extend <- tryCatch({
        el <- remote_driver$findElement(using = "xpath", value = "//button[contains(., 'Powyżej/Poniżej')]")
        el$clickElement()
        el
      }, error = function(e) {
        message("Nie znaleziono przycisku 'Pokaż więcej meczów'")
        NULL
      })
      
      # if(is.null(click_extend)){
      #   click1       = tryCatch(remote_driver$findElement(using = 'xpath', value = xp_ ), error = function(e) 'error') 
      #   click_output = tryCatch(click1$sendKeysToElement(list("R Cran", key = "enter")), error = function(e) NA  ) 
      #   #  
      #   Sys.sleep( 0.3 )
      #   click1       = tryCatch(remote_driver$findElement(using = 'xpath', value = '/html/body/div[1]/div/div[7]/div[1]/div/a[2]/button' ), error = function(e) 'error') 
      #   click_output = tryCatch(click1$sendKeysToElement(list("R Cran", key = "enter")), error = function(e) NA  ) 
      #   #
      #   # webElem = remote_driver$findElement("css selector", "div.detail__detailOver.selected > button:nth-child(1)")  
      #   # webElem <-webElem$clickElement()
      #   # remote_driver$executeScript("document.querySelector('.detailOver').click();")
      # }
       
      www_ = remote_driver$getPageSource()[[1]] %>% 
        read_html()
    }
    odds_tabelka = www_ %>%
      html_nodes('.oddsTab__tableWrapper')
    # odds_tabelka = www_ %>%  
    #   html_nodes('.wclOddsContentOverall')
     
    if( length(odds_tabelka) >= 1){
      print('odds TABLE')
      # naglowki  : RAZEM powyzej ponizej
      # odds_naglowki = www_ %>%  
      #   html_nodes('.ui-table__header')
      
      odds_kursy = www_ %>%
        html_nodes('.ui-table__body')
      # odds_kursy = www_ %>%
      #   html_nodes('.wclOddsRow')
      # odds_kursy = www_ %>%  
      #   html_nodes('.wclOddsContent')
        
      # dane z tabelek : kursy 
      ods = odds_kursy %>%
        html_nodes('.ui-table__row') %>%
        html_text()
      
      # odsi = odds_kursy %>%
      #   html_elements('[data-testid="wcl-oddsInfo"]') %>%
      #   html_text()
      # print('len kursy')
      # print(length(odds_kursy))
      # ods = odds_kursy %>%
      #   html_elements('[data-testid="wcl-oddsValue"]') %>%
      #   html_text()
      # print(ods)
      # as.character(odds_kursy[1])
      # odds_linia_ = odds_tabelka  %>%     
      #   html_nodes( xpath=".//span[@class='oddsCell__noOddsCell']") %>%
      #   html_text()  
      # odds_id_poprawne = c( which( odds_linia_ != lead(odds_linia_)))
      # odds_id_poprawne = c(odds_id_poprawne, max(odds_id_poprawne)+1)
      # 
      # for( odds_line in c('2.5','3.5', '4.5')){
      #   id_linia = which( odds_linia_[odds_id_poprawne] == odds_line)[1]
      #   print(id_linia)
      #   print(paste0('linia ', odds_line))
      #   if( length(id_linia) >= 1 && !is.na(id_linia) && is.numeric(id_linia) && id_linia <= length(odds_kursy) ){ 
      #     print(paste0('before linia ', odds_line))
      #     print(paste0('len odds', length(odds_kursy)))
      #     tb_odds[,paste0('odds_u_',gsub('\\.', '_', odds_line))] =  
      #       odds_kursy[[ id_linia ]] %>%     
      #       html_nodes(  xpath=".//a[@class='oddsCell__odd oddsCell__highlight ']") %>%
      #       html_text() %>% as.numeric() %>% min
      #     # tb_odds[i,]
      #     print(paste0('after linia ', odds_line))
      #   }  
      # }
      for( odds_line in c('2.5','3.5', '4.5')){
        # id_linia = which( odds_linia_[odds_id_poprawne] == odds_line)[1]
        print(paste0('linia ', odds_line))
         
        id_linia = ods[str_detect(ods, paste0('^',odds_line))]
        id_linia = gsub(paste0('^',odds_line), '', id_linia)
        # numbers <- str_extract_all(id_linia, "\\d+\\.\\d{1}")[[1]]
        odds_ = c()
        for( odd_ in id_linia){
          id_dot = gregexpr('\\.', odd_)[[1]][2]
          odd_min = c(
            as.numeric(substring(odd_, 1, id_dot-2)),
            as.numeric(substring(odd_, id_dot-1))
          ) %>%
            min(na.rm = T)
          odds_ = c(odds_, odd_min)
        }
        
        # id_linia = which(ods == odds_line)  
        # odds_ = c()
        # for( odd_ in id_linia){
        #   as.numeric(ods[(odd_+1):(odd_+2)])
        #   
        #   id_dot = gregexpr('\\.', odd_)[[1]][2]
        #   odd_min = as.numeric(ods[(odd_+1):(odd_+2)]) %>%
        #     min(na.rm = T)
        #   odds_ = c(odds_, odd_min)
        # } 
        od_med = round(fmedian(odds_),2)
        tb_odds[,paste0('odds_u_',gsub('\\.', '_', odds_line))] = od_med
        
        print(paste0('odds ', od_med))
        # if( length(id_linia) >= 1 ){ 
        #   print(paste0('before linia ', odds_line))
        #   print(paste0('len odds ', length(id_linia)))
        #   tb_odds[,paste0('odds_u_',gsub('\\.', '_', odds_line))] =  
        #     odds_kursy[[ id_linia ]] %>%     
        #     html_nodes(  xpath=".//a[@class='oddsCell__odd oddsCell__highlight ']") %>%
        #     html_text() %>% as.numeric() %>% min
        #   # tb_odds[i,]
        #   print(paste0('after linia ', odds_line))
        # }  
      }
      
    }else{
      print('no odds')
    }
    # cat('\n end' , file = str_glue('log/log_ftb_odds.txt'), append = T) 
    Sys.sleep( 0.2 ) 
    # print(nrow(tb_odds))
    tb_odds
  }, error = function(e) {
    assign('i_try', i_try+1,envir = globalenv())
    print(str_glue('try:{i_try}'))
    # cat('\n fuck up, start again', file = str_glue('log/log_ftb_odds.txt'), append = T)
    if(exists('pid')){scrap_kill_session( )} 
    Sys.sleep(1) 
    scrap_start_session()   
    scrap_odds(.lnk = link_, .id_match = idm_ )
    
  })
}

# 2.3. SCRAP SCHEDULE ##############################################################

if(ARG_TYPE == 'schedule'){
  print("####### SCHEDULE #######")
  arch_ = read.csv('data/TAB_league_list.csv') %>%
    # fsubset(select==1) %>%
    fselect(wyniki, terminarz, kraj, liga, liga_nr)  %>% 
    fmutate(terminarz = gsub('spotkania','mecze', terminarz))  
  # 
  scrap_start_session() 
  # 
  TAB_sched = data.frame()
  for(i in 1:nrow(arch_) ){
    link_ = arch_$terminarz[i]
    print(link_) ; print(paste0(which(arch_$terminarz == link_), '/', nrow(arch_)))
    
    TAB_sched = rbind(TAB_sched, scrap_schedule(.url = link_ , .liga_nr = arch_$liga_nr[i]) ) 
    
    Sys.sleep( sample(seq_sampler, 1) ) 
  }
  #  
  TAB_schedule_raw = arrow::read_parquet('data/ftb/TAB_terminarz.parquet') %>% tidy_slice_rows('link_kursy') %>% fmutate(update=Sys.time())
  # 
  print(names(TAB_schedule_raw))
  print(names(TAB_sched))
  
  funique(rowbind(
    TAB_schedule_raw,
    funique(fsubset(TAB_sched, !is.na(team_a) )) %>% fmutate(update=Sys.time(), odds_u_2_5=NA,odds_u_3_5=NA,odds_u_4_5=NA) 
  )) %>%
    roworderv(c('link_kursy', 'update'), decreasing = c(T, T)) %>%
    tidy_slice_rows('link_kursy') %>%
    fselect(-update) %>%
    fsubset(between(data, date_-3, date_ + 33 )) %>%
    arrow::write_parquet('data/ftb/TAB_terminarz.parquet') 
  
  # 2.4. SCRAP UPDATE ##############################################################
} else if(ARG_TYPE == 'update'){  
  print("####### UPDATE #######")
  IF_update = T
  arch_ = read.csv('data/TAB_league_list.csv') %>%
    # fsubset(select==1) %>%
    fselect(wyniki, terminarz, kraj, liga, liga_nr)  %>% 
    fmutate(terminarz = gsub('spotkania','mecze', terminarz)) 
  #
  TAB_archiwum = 
    arrow::read_parquet('data/TAB_archiwum.parquet') %>%  
    group_by(liga) %>%
    mutate(id_season = row_number()) %>%
    ungroup() %>%
    fsubset(id_season %in% 1:3) %>% # How many recent seasons?
    mutate( id_ = row_number()) %>%
    join(
      arch_[,c('wyniki', 'kraj', 'liga')] %>%
        frename(ligaa = liga) %>%
        fmutate(wyniki = gsub('\\/wyniki', '', wyniki)), 
         on = c('liga' = 'wyniki'))
  # save 
  if(IF_update){  
    TAB_arch     = arrow::read_parquet('data/ftb/TAB_historical.parquet')  
  }
  if(IF_update){
    TAB_archiwum = fsubset(TAB_archiwum, id_season %in% c(1)) %>%
      fmutate(url = paste0(liga, '/', 'wyniki/')) #%>%
      #fsubset(!is.na(kraj))
  }else{
    TAB_archiwum = TAB_archiwum %>%  
      fmutate(
        tmp = gsub('https://www\\.flashscore\\.pl\\/pilka-nozna\\/', '', liga),
        n   = str_count(tmp, '/')
      ) %>%
      tidyr::separate(col = tmp, into = c('kraj', 'liga'), sep = '/') %>%
      fmutate(
        url = paste('https://www.flashscore.pl/pilka-nozna', '/', kraj, '/', url, '/wyniki', sep = '')
      ) %>%
      fselect(-kraj,-liga, -n) 
  }
  scrap_start_session()
  
  TAB_arch_tmp = data.frame()
  arch_        = TAB_archiwum   
  for(i in seq.int(ARG_iter_start, ARG_iter_end) ){ # i = 261
    if( i <= nrow(arch_)){
      link_ = arch_$url[i] 
      print(link_) ; print(paste0(which(arch_$url == link_), '/', nrow(arch_)))
      # 
      TAB_arch_tmp = bind_rows(
        TAB_arch_tmp,
        scrap_pilka_(
          .url          = link_ , 
          .liga_nr      = arch_$liga_nr[i],  
          .if_all_season= !IF_update,
          .time_break   = ifelse(IF_update, 1.5, 3) ) 
      ) 
      if( (i %% 5 == 0) || i == nrow(arch_)){
        gc()
        system("free -h") 
      }
    } 
  }
  TAB_arch_tmp = TAB_arch_tmp %>% 
    fmutate(across(grep('team_(a|b)', names(.), value = T), function(x) {trimws(gsub('\\([^)]+\\)', '', x))} )) %>%
    fmutate(info = case_when(
      grepl('Walkower',  godzina) ~ 'Walkower',
      grepl('Pokarn.',   godzina) ~ 'Karne',
      grepl('Podogr.',   godzina) ~ 'Dogrywka',
      grepl('Anulowane', godzina) ~ 'Anulowane',
      T ~ '' ),
      godzina = gsub('(Walkower)|(Pokarn.)|(Podogr.)|(Anulowane)', '', godzina)
    )
  # save
  if(IF_update){
    TAB_arch     = rbind(TAB_arch, TAB_arch_tmp) %>% funique()
  }else{
    TAB_arch     = TAB_arch_tmp
  } 
  TAB_arch = fsubset(TAB_arch, !is.na(team_a) & !is.na(team_score_a) & !is.na(team_score_b) & !is.na(data)) %>%
    tidy_slice_rows(by_ = c('kraj', 'liga', 'liga_', 'liga_nr', 'data',  'team_a', 'team_b')) %>%
    funique()
  arrow::write_parquet(TAB_arch, 'data/ftb/TAB_historical.parquet')
} else if(ARG_TYPE == 'odds'){
  # 2.5. SCRAP ODDS ##############################################################
  print("####### ODDS #######")
  TAB_schedule_raw = arrow::read_parquet('data/ftb/TAB_terminarz.parquet') %>% tidy_slice_rows('link_kursy')
  TAB_odds_raw     = arrow::read_parquet('data/ftb/TAB_odds.parquet')  %>% tidy_slice_rows('link_kursy')
  
  TAB_sched =  
    fsubset(TAB_schedule_raw, 
            !is.na(link_kursy) & is.na(odds_u_3_5) & 
              between(data, date_, date_ + 3 ) & 
              !(!lubridate::month(data) %in% c(6,7,8) & liga %in% c('międzyklubowe-towarzyskie'))) %>%
    fsubset(
      !(kraj %in% c('Hiszpania', 'Włochy') & liga_nr %in% c('4', '5')) & 
        !(kraj %in% c('Algieria', 'Maroko') & liga_nr %in% c('2')) &
        !(kraj %in% c('Burundi', 'San Marino', 'Angola', 'Dominikana', 'Rosja'))
    ) %>%
    fsubset(!is.na(link_match))
  #
  scrap_start_session() 
  #
  TAB_odds = data.frame()
  if(ARG_iter_start == 1){
    iter_start = 1
    iter_end = ceiling(nrow(TAB_sched)/2)
  } else{
    iter_start = 1
    iter_end = nrow(TAB_sched)
  }
  for(i in iter_start:iter_end ){
    link_ = TAB_sched$link_match[i]
    idm_ = TAB_sched$link_kursy[i]
    print(link_) ; print(paste0(which(TAB_sched$link_match == link_), '/', nrow(TAB_sched)))
    
    i_try = 1
    TAB_odds = rbind(TAB_odds, scrap_odds(.lnk = link_, .id_match = idm_) )  
    
    # Sys.sleep( sample(seq(0.5, 1, 0.2), 1) ) 
  } 
    #  
  TAB_odds_ = rowbind(
    fsubset(TAB_schedule_raw, !link_kursy %in% c(TAB_odds$link_kursy)),
    fsubset(TAB_schedule_raw, link_kursy %in% c(TAB_odds$link_kursy)) %>% 
      select(-matches('odds')) %>%
      dplyr::left_join(TAB_odds, by = 'link_kursy') 
  ) %>% 
    roworderv('data') %>% 
    funique() 
  # SAVE odds
  funique(rowbind(TAB_odds_raw, select(TAB_odds_, link_kursy, matches('odds')))) %>%
    fsubset(!is.na(odds_u_2_5) | !is.na(odds_u_3_5) | !is.na(odds_u_4_5)) %>% 
    tidy_slice_rows('link_kursy') %>%
    arrow::write_parquet('data/ftb/TAB_odds.parquet')  
  # SAVE schedule
  rowbind(
    fsubset(TAB_schedule_raw, !link_kursy %in% c(TAB_odds$link_kursy)),
    fsubset(TAB_schedule_raw, link_kursy %in% c(TAB_odds$link_kursy)) %>% 
      select(-matches('odds')) %>%
      dplyr::left_join(TAB_odds, by = 'link_kursy') 
  ) %>%
    arrow::write_parquet('data/ftb/TAB_terminarz.parquet') 
 
}

if(F){

# Update TAB_league_list --------------------------------------------------
  # update links [scrap_archiwum.R]
  TAB_archiwum %>%  
    fmutate(
      tmp = gsub('https://www\\.flashscore\\.pl\\/pilka-nozna\\/', '', liga),
      n   = str_count(tmp, '/')
    ) %>%
    tidyr::separate(col = tmp, into = c('kraj', 'liga'), sep = '/') %>%
    fmutate(
      wyniki    = paste('https://www.flashscore.pl/pilka-nozna', '/', kraj, '/', url, '/wyniki', sep = ''),
      terminarz = paste('https://www.flashscore.pl/pilka-nozna', '/', kraj, '/', url, '/mecze', sep = '')
    ) %>%
    fsubset(id_season==1) %>%
    fselect(wyniki, terminarz, kraj, liga, liga_nr) %>%
    write.csv('data/TAB_league_list.csv')
  
  # logs
  library(readr) ; library(purrr)
  fls = 'log/log_ftb_schedule.txt'
  fls = 'log/log_ftb_odds.txt'
  fls = 'log/log_ftb_history_update.txt'
  
  df_log = 
    read_lines(fls) %>% 
    keep(grepl('tb_0', .)) %>%
    as.data.frame() %>%
    setnames('path') %>%
    tidyr::separate(col = path, into = c('date', 'www', 'info'), sep = '\\|') %>%
    fmutate(n = parse_number(info)) %>%
    group_by(www) %>% tally %>% arrange(desc(n)) %>%
    pull(www) %>%
    substring(.,1, str_length(.)-1)
   
  arch_ = read.csv('data/TAB_league_list.csv') %>%
    fmutate(select = fifelse(wyniki %in% df_log, 0, 1)) 
  
  write.csv(arch_, 'data/TAB_league_list.csv') 
  
  # Update links --------------------------------------------------
  fsubset(TAB_archiwum, grepl('tercera', liga))
  TAB_archiwum = fmutate(TAB_archiwum, liga = fifelse(grepl('tercera', liga), gsub('division', 'rfef', liga), liga))
  # arrow::write_parquet(TAB_archiwum, 'data/TAB_archiwum.parquet')
}
 





