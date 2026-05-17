#' Title: Perform V/C coding using the selected V/C shared set
#'
#' Performs V/C coding 
#'
#' @param text Text to be V/C coded
#'        vowels Set of vowels in the alphabet used for encoding
#'        consonants Set of consonants
#'        exclude_chars Set of characters not to encode
#'        preserve_case Capitalization preservev
#' @return The V/C encoded sequence
#' @export

vc_encode <- function(text, 
                      vowels, 
                      consonants, 
                      exclude_chars = NULL, 
                      preserve_case = TRUE) {
  
  stopifnot(is.character(text))
  
  # Normalize text
  txt <- if (preserve_case) text else str_to_lower(text)
  
  # Tokenize characters
  tokens <- unlist(tokenize_character_shingles(txt, n = 1, n_min = 1))
  
  # Filter valid letters
  valid <- c(vowels, consonants)
  
  if (!is.null(exclude_chars)) {
    tokens <- tokens[!tokens %in% exclude_chars]
  }
  tokens <- tokens[tokens %in% valid]
  
  # Encode V/C
  vc <- case_when(
    tokens %in% vowels ~ "V",
    tokens %in% consonants ~ "C",
    TRUE ~ NA_character_
  )
  
  vc[!is.na(vc)]
}