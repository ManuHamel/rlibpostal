// [[Rcpp::plugins(cpp11)]]
#include <Rcpp.h>
#include <string>
#include <vector>
#include <mutex>
#include <libpostal/libpostal.h>

using namespace Rcpp;


namespace {
bool g_libpostal_setup_done = false;
bool g_parser_setup_done = false;
bool g_language_classifier_setup_done = false;
std::mutex g_libpostal_mutex;
}


static void ensure_setup(bool parser = false, bool language_classifier = false) {
  std::lock_guard<std::mutex> lock(g_libpostal_mutex);

  if (!g_libpostal_setup_done) {
    if (!libpostal_setup()) {
      Rcpp::stop("libpostal_setup() failed.");
    }
    g_libpostal_setup_done = true;
  }

  if (language_classifier && !g_language_classifier_setup_done) {
    if (!libpostal_setup_language_classifier()) {
      Rcpp::stop("libpostal_setup_language_classifier() failed.");
    }
    g_language_classifier_setup_done = true;
  }

  if (parser && !g_parser_setup_done) {
    if (!libpostal_setup_parser()) {
      Rcpp::stop("libpostal_setup_parser() failed.");
    }
    g_parser_setup_done = true;
  }
}


static void teardown_all_internal() {
  std::lock_guard<std::mutex> lock(g_libpostal_mutex);

  if (g_parser_setup_done) {
    libpostal_teardown_parser();
    g_parser_setup_done = false;
  }

  if (g_language_classifier_setup_done) {
    libpostal_teardown_language_classifier();
    g_language_classifier_setup_done = false;
  }

  if (g_libpostal_setup_done) {
    libpostal_teardown();
    g_libpostal_setup_done = false;
  }
}


// [[Rcpp::export]]
bool libpostal_init(bool parser = true, bool language_classifier = true) {
  ensure_setup(parser, language_classifier);
  return true;
}


// [[Rcpp::export]]
bool libpostal_is_initialized() {
  return g_libpostal_setup_done;
}


// [[Rcpp::export]]
bool libpostal_is_parser_initialized() {
  return g_parser_setup_done;
}


// [[Rcpp::export]]
bool libpostal_teardown_all() {
  teardown_all_internal();
  return true;
}


// [[Rcpp::export]]
Rcpp::CharacterVector libpostal_expand_address(
    std::string address,
    Rcpp::Nullable<std::string> language = R_NilValue,
    bool latin_ascii = true,
    bool transliterate = true,
    bool strip_accents = false,
    bool decompose = true,
    bool lowercase = true,
    bool trim_string = true,
    bool drop_parentheticals = true,
    bool replace_numeric_hyphens = true,
    bool delete_numeric_hyphens = false,
    bool split_alpha_from_numeric = true,
    bool replace_word_hyphens = true,
    bool delete_word_hyphens = false,
    bool delete_final_periods = true,
    bool delete_acronym_periods = false,
    bool drop_english_possessives = true,
    bool delete_apostrophes = false,
    bool expand_numex = true,
    bool roman_numerals = true
) {
  ensure_setup(false, true);

  libpostal_normalize_options_t options = libpostal_get_default_options();

  if (language.isNotNull()) {
    std::string lang = Rcpp::as<std::string>(language);

    options.languages = (char **) std::malloc(sizeof(char *));
    if (options.languages == NULL) {
      Rcpp::stop("Memory allocation failed for options.languages.");
    }

    options.num_languages = 1;
    options.languages[0] = strdup(lang.c_str());

    if (options.languages[0] == NULL) {
      std::free(options.languages);
      Rcpp::stop("Memory allocation failed for options.languages[0].");
    }
  }

  options.latin_ascii = latin_ascii;
  options.transliterate = transliterate;
  options.strip_accents = strip_accents;
  options.decompose = decompose;
  options.lowercase = lowercase;
  options.trim_string = trim_string;
  options.drop_parentheticals = drop_parentheticals;
  options.replace_numeric_hyphens = replace_numeric_hyphens;
  options.delete_numeric_hyphens = delete_numeric_hyphens;
  options.split_alpha_from_numeric = split_alpha_from_numeric;
  options.replace_word_hyphens = replace_word_hyphens;
  options.delete_word_hyphens = delete_word_hyphens;
  options.delete_final_periods = delete_final_periods;
  options.delete_acronym_periods = delete_acronym_periods;
  options.drop_english_possessives = drop_english_possessives;
  options.delete_apostrophes = delete_apostrophes;
  options.expand_numex = expand_numex;
  options.roman_numerals = roman_numerals;

  char *input = strdup(address.c_str());
  if (input == NULL) {
    if (options.languages != NULL) {
      std::free(options.languages[0]);
      std::free(options.languages);
    }
    Rcpp::stop("Memory allocation failed for the address.");
  }

  size_t n = 0;
  char **expansions = libpostal_expand_address(input, options, &n);

  std::free(input);

  if (options.languages != NULL) {
    std::free(options.languages[0]);
    std::free(options.languages);
    options.languages = NULL;
  }

  if (expansions == NULL) {
    return Rcpp::CharacterVector(0);
  }

  Rcpp::CharacterVector out(n);
  for (size_t i = 0; i < n; i++) {
    out[i] = expansions[i] ? expansions[i] : "";
  }

  libpostal_expansion_array_destroy(expansions, n);
  return out;
}


// [[Rcpp::export]]
Rcpp::DataFrame libpostal_parse_address(
    std::string address,
    Rcpp::Nullable<std::string> language = R_NilValue,
    Rcpp::Nullable<std::string> country = R_NilValue
) {
  ensure_setup(true, false);

  libpostal_address_parser_options_t options =
    libpostal_get_address_parser_default_options();

  if (language.isNotNull()) {
    std::string lang = Rcpp::as<std::string>(language);
    options.language = strdup(lang.c_str());
    if (options.language == NULL) {
      Rcpp::stop("Memory allocation failed for options.language.");
    }
  }

  if (country.isNotNull()) {
    std::string ctry = Rcpp::as<std::string>(country);
    options.country = strdup(ctry.c_str());
    if (options.country == NULL) {
      if (options.language != NULL) std::free(options.language);
      Rcpp::stop("Memory allocation failed for options.country.");
    }
  }

  // libpostal attend un char* mutable
  char *input = strdup(address.c_str());
  if (input == NULL) {
    if (options.language != NULL) std::free(options.language);
    if (options.country != NULL) std::free(options.country);
    Rcpp::stop("Memory allocation failed for the address.");
  }

  libpostal_address_parser_response_t *parsed =
    libpostal_parse_address(input, options);

  std::free(input);

  if (options.language != NULL) {
    std::free(options.language);
    options.language = NULL;
  }

  if (options.country != NULL) {
    std::free(options.country);
    options.country = NULL;
  }

  if (parsed == NULL) {
    return Rcpp::DataFrame::create(
      Rcpp::_["label"] = Rcpp::CharacterVector(0),
      Rcpp::_["value"] = Rcpp::CharacterVector(0),
      Rcpp::_["stringsAsFactors"] = false
    );
  }

  Rcpp::CharacterVector labels(parsed->num_components);
  Rcpp::CharacterVector values(parsed->num_components);

  for (size_t i = 0; i < parsed->num_components; i++) {
    labels[i] = parsed->labels[i] ? parsed->labels[i] : "";
    values[i] = parsed->components[i] ? parsed->components[i] : "";
  }

  libpostal_address_parser_response_destroy(parsed);

  return Rcpp::DataFrame::create(
    Rcpp::_["label"] = labels,
    Rcpp::_["value"] = values,
    Rcpp::_["stringsAsFactors"] = false
  );
}
