compile_metadata = function(doc_summar, doc_folder, meta_csv, reference_parsing){

  # get all l1 headings
  l1_inds = which(tolower(doc_summar$paragraph_stylename) == "heading 1")

  stopifnot("No level 1 heading style found" = length(l1_inds)>0 )

  title_page_inds = l1_inds[1]:(l1_inds[2]-1)

  # find and parse titele page - first heading 1 up to second heading 1
  parsed_meta = parse_title_page(doc_summar[title_page_inds,])

  # predefined metadata & metadata for
  predef_meta  = list()
  periodical_meta = list()

  # get article specific metadata from csv
  if(file.exists(paste0(doc_folder, "/metadata0_periodical.csv"))){

    # load periodical metadata
    pd_mp = read.csv(file = paste0(doc_folder, "/metadata0_periodical.csv"), header = F, fileEncoding = "UTF-8")
    pmvals = pd_mp[[2]]
    names(pmvals) = pd_mp[[1]]

    periodical_meta = as.list(pmvals)
  }


  # get article specific metadata from csv
  if(!is.null(meta_csv) & file.exists(meta_csv)){

    pd_tab = read.csv(file = meta_csv, header = F, fileEncoding = "UTF-8")

    # values to a vector and name to vector names
    tvals = pd_tab[[2]]
    names(tvals) = pd_tab[[1]]


    # copy and change to list
    predef_meta = c(predef_meta , as.list(tvals))


    # copy over provided values, uppercase for article typer


    # some more processing
    if(is.element("article_type", names(tvals)))              predef_meta$article_type              = toupper(tvals["article_type"])          else hgl_warn("'article_type' missing in meta csv")
    # split articledates by ';'
    if(is.element("articledates", names(tvals)))              predef_meta$articledates = stringr::str_split(simplify= T, pattern = ";", string =tvals["articledates"]) |> as.vector() |> trimws() else hgl_warn("'articledates' missing in meta csv")
    if(is.element("articledates_jats", names(tvals)))         predef_meta$articledates_jats = stringr::str_split(simplify= T, pattern = ";", string =tvals["articledates_jats"]) |> as.vector() |> trimws()

    if(startsWith(predef_meta$doi,"https://doi.org/") || startsWith(predef_meta$doi,"http://doi.org/")){

      # convert form url to doi if needed
      # for url start
      predef_meta$doi = stringr::str_replace(string = predef_meta$doi, pattern = "^(https?://)?doi\\.org/", replacement = "")

      # for url end
      predef_meta$doi = stringr::str_replace(string = predef_meta$doi, pattern = "/$", replacement = "")
    }
  }
  hardcoded_meta = gen_hardcoded_meta(reference_parsing = reference_parsing)


  # combine metadata specified in parsed document with metadata provided in CSV
  metadata = c(predef_meta, parsed_meta, periodical_meta, hardcoded_meta)
  # also pack keywords from metadata$atrributes into the respective abstracts

  # find all attrributes starting with keywords
  kw_names = stringr::str_extract_all(string = names(metadata$attributes), pattern = "^keywords.*") |> unlist()




  # distribute keyworsd to abstracts
  for(ckwn in kw_names){

    ckws = metadata$attributes[[ckwn]]

    # detect langague suffix after '_'
    clan = stringr::str_replace_all(string = ckwn, pattern = "keywords_", replacement = "")

    # check if present - find index
    targ_ind = sapply(metadata$abstracts$sidelangs, \(x) { x$lang== clan})

    if(sum(targ_ind) ==1){

      metadata$abstracts$sidelangs[[which(targ_ind)]]$keywords = ckws

    } else{
      # if ever a template requires sidelang keywords without abstracts then att the sidelang abstract here and keywords after.
      hgl_warn("'" %+% ckwn %+% "' keywords provided but no or more than one abstract for language '" %+% clan %+% "' present.")
    }

  }


# put hardcoded keywords heading

  # go through abstracts and populate heading
  for(ci in 1:length(metadata[["abstracts"]][["sidelangs"]])){
    ca = metadata[["abstracts"]][["sidelangs"]][[ci]]
    metadata[["abstracts"]][["sidelangs"]][[ci]][["string_keywords_heading"]]  =  metadata[["string_keywords_heading" %+% "_" %+% ca$lang]]
  }

  # put first abstract as mainlang abstract and remove from sidelangs
  metadata[["abstracts"]][["mainlang"]] = metadata[["abstracts"]][["sidelangs"]][[1]]
  metadata[["abstracts"]][["sidelangs"]][[1]] = NULL

  # now check if any additional language abstracts have been specified. If yes, generate a hint text to be place below the main abstract
  abside_languages = sapply(metadata$abstracts$sidelangs, \(x) x$lang)

  # also here manual list of langugeas
  lang_propernames = c(es = metadata$string_langname_es, som = metadata$string_langname_som, en = metadata$string_langname_en)


  # generate hint toext
  if(length(abside_languages) > 0){

    sepvec = rep(", ", length(abside_languages))
    sepvec[length(sepvec)] = ""

    if(length(sepvec) > 2)    sepvec[length(sepvec)-1] = ", " %+% metadata$string_listlast_and %+% " "
    else if(length(sepvec)==2) sepvec[length(sepvec)-1] = " " %+% metadata$string_listlast_and %+% " "
    metadata$abstract_sidelangs_hint = paste(metadata$string_abstracthint_p1,
                                             paste(paste(lang_propernames[abside_languages], sepvec), collapse = ""),
                                             metadata$string_abstracthint_p2)
  }

  return(list(metadata =  metadata, doc_summar_wo_title_page = doc_summar[-title_page_inds,]
))
}
