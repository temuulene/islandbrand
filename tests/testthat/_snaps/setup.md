# only the taught API is exported

    Code
      exports
    Output
       [1] "coord_islh_map"            "islh_age_sex_bars"        
       [3] "islh_area_labels"          "islh_area_name"           
       [5] "islh_areas"                "islh_bar_compare"         
       [7] "islh_brand"                "islh_brand_yml"           
       [9] "islh_caption"              "islh_check"               
      [11] "islh_check_project"        "islh_create_report"       
      [13] "islh_deck_style"           "islh_epi_curve"           
      [15] "islh_example_data"         "islh_example_lha"         
      [17] "islh_example_plot"         "islh_example_trends"      
      [19] "islh_flextable"            "islh_font_family"         
      [21] "islh_gt"                   "islh_gtsummary_flex"      
      [23] "islh_gtsummary_gt"         "islh_help"                
      [25] "islh_hex"                  "islh_install_deps"        
      [27] "islh_label_pct"            "islh_label_rate"          
      [29] "islh_logo"                 "islh_plotly"              
      [31] "islh_pptx_deck"            "islh_pptx_place"          
      [33] "islh_reactable"            "islh_reference_docx"      
      [35] "islh_reset"                "islh_save_plot"           
      [37] "islh_season_plot"          "islh_setup"               
      [39] "islh_share_bars"           "islh_slide"               
      [41] "islh_stack_bars"           "islh_stat_callout"        
      [43] "islh_trend_plot"           "islh_update_project"      
      [45] "islh_use_brand"            "islh_use_quarto"          
      [47] "islh_version"              "scale_color_islh"         
      [49] "scale_color_islh_area"     "scale_color_islh_ordinal" 
      [51] "scale_color_islh_signal"   "scale_colour_islh"        
      [53] "scale_colour_islh_area"    "scale_colour_islh_ordinal"
      [55] "scale_colour_islh_signal"  "scale_fill_islh"          
      [57] "scale_fill_islh_area"      "scale_fill_islh_b"        
      [59] "scale_fill_islh_ordinal"   "scale_fill_islh_signal"   
      [61] "scale_y_islh_count"        "theme_islh"               
      [63] "theme_islh_map"            "with_islh"                

# islh_help prints a grouped quick reference

    Code
      islh_help()
    Output
      Island Health theme 0.3.0
      
      SETUP  once per document or session
        islh_setup()                  apply the theme; detects HTML or Word
        islh_reset()                  put the session back as it was
        with_islh({ ... })            apply it around one block only
        islh_check()                  list any packages you still need
      
      FIGURES  islh_setup() already applies the theme, so plot as usual
        islh_epi_curve(data, date, count)  a routine surveillance curve
        scale_fill_islh()             colours for categories
        scale_colour_islh()           the same, for lines and points
        scale_fill_islh_ordinal()     ordered classes, up to 7 with two colours
        scale_fill_islh_signal()      red, orange, green for status
        scale_y_islh_count()          count axis with thousands separators
        theme_islh(base_size = 13)    the theme on its own, for one plot
      
      INTERACTIVE HTML
        islh_plotly(plot)             make a ggplot interactive
        islh_reactable(data)          searchable, sortable table
        islh_install_deps("html", interactive = TRUE)   install once
      
      MAPS
        theme_islh_map()              map theme with no chart furniture
        theme_islh_map(legend = "inside")   legend in the empty corner
        coord_islh_map()              BC Albers, no graticule
        scale_fill_islh_b()           binned fill for a choropleth
        scale_fill_islh_area()        a fixed colour for each of the 14 LHAs
        islh_area_labels()            LHA codes on a map, without overlaps
        islh_areas("lha")             LHA codes, names, HSDAs and colours
        islh_example_lha()            the 14 LHAs with 2025 population, offline
        islh_caption(source, extracted)     source, date, suppression rule
      
      COLOURS AND LOGOS
        islh_brand("primary")         the main Island Health blue
        islh_hex("blue", 40)          any step of any colour family
        islh_logo("horizontal")       path to a logo file
      
      TABLES
        islh_gt(data)                 HTML
        islh_flextable(data)          Word
        islh_gtsummary_gt(tbl)        a gtsummary table, for HTML
        islh_gtsummary_flex(tbl)      a gtsummary table, for Word
        both fill the text width; use width = 0.6 for a narrower table
      
      SLIDES  one long table: area, period, value, lower, upper
        islh_trend_plot(data)         lines with Island Health and BC, labelled
        islh_bar_compare(data)        areas sorted, comparators highlighted
        islh_age_sex_bars(data)       bars by age group and sex
        islh_season_plot(data)        one line per season, this one darkest
        islh_share_bars(data)         100% stacked shares
        islh_stack_bars(data)         stacked counts with their totals
        islh_stat_callout(value)      a big-number tile with its comparison
        islh_label_rate(x)            422.27 -> "422.3"
        islh_label_pct(x)             0.732 -> "73%", 0.074 -> "7.4%"
        islh_area_name(x, "short")    "Central Vancouver Island" -> short name
        islh_example_trends()         simulated rates to practise with
      
      SAVING A FIGURE  insert at 100%; never stretch
        islh_save_plot("figure.png")  standard report size
        islh_save_plot("f.png", preset = "slide")
        islh_save_plot("f.png", preset = "phs_wide")   PHS deck: also phs_half,
                                      phs_third and phs_callout
        islh_pptx_place(deck, "f.png", frame = "Content Placeholder 2")
        islh_slide(plot, title = "Key message", callout = tile)   then
        islh_pptx_deck("deck.pptx", slides, template)   builds the whole deck
                                      islh_deck_style() changes its look
      
      STARTING A REPORT
        islh_create_report("my-report", format = "docx")
        islh_install_deps("docx")           install what the format needs
      
      KEEPING A REPORT UP TO DATE
        islh_check_project()                what is out of date or edited
        islh_update_project()               bring in the current files
      
      SEE IT WORK
        islh_example_plot()                 a themed plot from simulated data

