# gt has no style that tblsave does not know

    Code
      cat(names(formals(gt::cell_text)), fill = 78)
    Output
      color font size align v_align style weight stretch decorate transform 
      whitespace indent
    Code
      cat(names(formals(gt::cell_fill)), fill = 78)
    Output
      color alpha
    Code
      cat(names(formals(gt::cell_borders)), fill = 78)
    Output
      sides color style weight
    Code
      cat(names(tab), fill = 78)
    Output
      _data _boxhead _stub_df _row_groups _row_order _rows_hidden _heading 
      _spanners _stubhead _footnotes _source_notes _formats _substitutions _styles 
      _deferred_styles _summary _summary_cols _summary_cols_build _options 
      _transforms _locale _has_built
    Code
      cat(tab$`_options`$parameter, fill = 78)
    Output
      table_id table_caption table_width table_layout table_margin_left 
      table_margin_right table_background_color table_additional_css 
      table_no_data_message table_font_names table_font_size table_font_weight 
      table_font_style table_font_color table_font_color_light 
      table_border_top_include table_border_top_style table_border_top_width 
      table_border_top_color table_border_right_style table_border_right_width 
      table_border_right_color table_border_bottom_include 
      table_border_bottom_style table_border_bottom_width table_border_bottom_color 
      table_border_left_style table_border_left_width table_border_left_color 
      heading_background_color heading_align heading_title_font_size 
      heading_title_font_weight heading_subtitle_font_size 
      heading_subtitle_font_weight heading_padding heading_padding_horizontal 
      heading_border_bottom_style heading_border_bottom_width 
      heading_border_bottom_color heading_border_lr_style heading_border_lr_width 
      heading_border_lr_color column_labels_background_color 
      column_labels_font_size column_labels_font_weight 
      column_labels_text_transform column_labels_padding 
      column_labels_padding_horizontal column_labels_vlines_style 
      column_labels_vlines_width column_labels_vlines_color 
      column_labels_border_top_style column_labels_border_top_width 
      column_labels_border_top_color column_labels_border_bottom_style 
      column_labels_border_bottom_width column_labels_border_bottom_color 
      column_labels_border_lr_style column_labels_border_lr_width 
      column_labels_border_lr_color column_labels_hidden 
      column_labels_units_pattern row_group_background_color row_group_font_size 
      row_group_font_weight row_group_text_transform row_group_padding 
      row_group_padding_horizontal row_group_border_top_style 
      row_group_border_top_width row_group_border_top_color 
      row_group_border_right_style row_group_border_right_width 
      row_group_border_right_color row_group_border_bottom_style 
      row_group_border_bottom_width row_group_border_bottom_color 
      row_group_border_left_style row_group_border_left_width 
      row_group_border_left_color row_group_default_label row_group_as_column 
      table_body_hlines_style table_body_hlines_width table_body_hlines_color 
      table_body_vlines_style table_body_vlines_width table_body_vlines_color 
      table_body_border_top_style table_body_border_top_width 
      table_body_border_top_color table_body_border_bottom_style 
      table_body_border_bottom_width table_body_border_bottom_color 
      data_row_padding data_row_padding_horizontal stub_background_color 
      stub_font_size stub_font_weight stub_text_transform stub_border_style 
      stub_border_width stub_border_color stub_indent_length 
      stub_row_group_background_color stub_row_group_font_size 
      stub_row_group_font_weight stub_row_group_text_transform 
      stub_row_group_border_style stub_row_group_border_width 
      stub_row_group_border_color summary_row_padding 
      summary_row_padding_horizontal summary_row_background_color 
      summary_row_text_transform summary_row_border_style summary_row_border_width 
      summary_row_border_color grand_summary_row_padding 
      grand_summary_row_padding_horizontal grand_summary_row_background_color 
      grand_summary_row_text_transform grand_summary_row_border_style 
      grand_summary_row_border_width grand_summary_row_border_color 
      footnotes_font_size footnotes_padding footnotes_padding_horizontal 
      footnotes_background_color footnotes_margin footnotes_border_bottom_style 
      footnotes_border_bottom_width footnotes_border_bottom_color 
      footnotes_border_lr_style footnotes_border_lr_width footnotes_border_lr_color 
      footnotes_marks footnotes_spec_ref footnotes_spec_ftr footnotes_multiline 
      footnotes_sep footnotes_order source_notes_padding 
      source_notes_padding_horizontal source_notes_background_color 
      source_notes_font_size source_notes_border_bottom_style 
      source_notes_border_bottom_width source_notes_border_bottom_color 
      source_notes_border_lr_style source_notes_border_lr_width 
      source_notes_border_lr_color source_notes_multiline source_notes_sep 
      row_striping_background_color row_striping_include_stub 
      row_striping_include_table_body container_width container_height 
      container_padding_x container_padding_y container_overflow_x 
      container_overflow_y ihtml_active ihtml_height ihtml_use_pagination 
      ihtml_use_pagination_info ihtml_use_sorting ihtml_use_search 
      ihtml_use_filters ihtml_use_resizers ihtml_use_highlight 
      ihtml_use_compact_mode ihtml_use_text_wrapping ihtml_use_page_size_select 
      ihtml_page_size_default ihtml_page_size_values ihtml_pagination_type 
      ihtml_selection_mode page_orientation page_numbering 
      page_header_use_tbl_headings page_footer_use_tbl_notes page_width page_height 
      page_margin_left page_margin_right page_margin_top page_margin_bottom 
      page_header_height page_footer_height quarto_disable_processing 
      quarto_use_bootstrap latex_use_longtable latex_header_repeat stub_separate 
      latex_toprule latex_bottomrule latex_tbl_pos latex_unicode_conversion

# flextable has no style that tblsave does not know

    Code
      cat(names(tab), names(tab$properties), fill = 78)
    Output
      header body footer col_keys caption blanks properties layout width align 
      opts_html opts_word opts_pdf word_title word_description
    Code
      cat(names(tab$body), fill = 78)
    Output
      dataset content col_keys colwidths rowheights hrule spans styles
    Code
      cat(names(tab$body$styles$cells), fill = 78)
    Output
      vertical.align width height margin.bottom margin.top margin.left margin.right 
      border.width.bottom border.width.top border.width.left border.width.right 
      border.color.bottom border.color.top border.color.left border.color.right 
      border.style.bottom border.style.top border.style.left border.style.right 
      text.direction background.color hrule
    Code
      cat(names(tab$body$styles$pars), fill = 78)
    Output
      text.align padding.bottom padding.top padding.left padding.right line_spacing 
      border.width.bottom border.width.top border.width.left border.width.right 
      border.color.bottom border.color.top border.color.left border.color.right 
      border.style.bottom border.style.top border.style.left border.style.right 
      shading.color keep_with_next word_style tabs first_line hanging
    Code
      cat(names(tab$body$styles$text), fill = 78)
    Output
      color font.size bold italic underlined strike font.family hansi.family 
      eastasia.family cs.family vertical.align shading.color
    Code
      cat(names(tab$body$content$data[[1]]), fill = 78)
    Output
      txt font.size italic bold underlined strike color shading.color font.family 
      hansi.family eastasia.family cs.family vertical.align width height url 
      eq_data word_field_data qmd_data img_data .chunk_index

# huxtable has no style that tblsave does not know

    Code
      cat(names(attributes(tab)), fill = 78)
    Output
      names row.names align valign rowspan colspan background_color text_color 
      top_padding left_padding right_padding bottom_padding wrap markdown 
      escape_contents na_string bold italic font_size rotation font cell_note 
      number_format col_width header_cols row_height header_rows width height 
      table_background_color position caption table_notes note_symbol caption_pos 
      caption_width breakable tabular_environment table_environment label 
      latex_float lr_borders tb_borders class

