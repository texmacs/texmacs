
/******************************************************************************
* MODULE     : ai.cpp
* DESCRIPTION: interface for AI big language model
* COPYRIGHT  : (C) 2025  Joris van der Hoeven
*                  2026  Gregoire Lecerf
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "convert.hpp"
#include "converter.hpp"
#include "locale.hpp"
#include "wencoding.hpp"
#include "vars.hpp"
#include "drd_std.hpp"
#include "analyze.hpp"
#include "file.hpp"
#include "scheme.hpp"
#include "web_files.hpp"

/******************************************************************************
* Various engines
******************************************************************************/

string
ai_engine (string model) {
  if (starts (model, "chatgpt")) return "chatgpt";
  if (starts (model, "gemini")) return "gemini";
  if (starts (model, "ollama")) return "ollama";
  if (starts (model, "open-mistral")) return "mistral";
  if (starts (model, "albert")) return "albert";
  return "unknown";
}

/******************************************************************************
* Useful syntactic subroutines
******************************************************************************/

string
ai_quote (string s) {
  int i, n= N(s);
  string r;
  for (i=0; i<n; i++)
    switch (s[i]) {
    case '\"':
      r << '\\' << s[i];
      break;
    case '\n':
      r << "\\n";
      break;
    case '\'':
      r << "'\\''";
      break;
    case '\\':
      r << '\\' << s[i];
      break;
    default:
      r << s[i];
    }
  return r;
}

string
ai_unquote (string s) {
  int i, n= N(s);
  string r;
  for (i=0; i<n; i++)
    if (s[i] == '\\' && (i+1 < n)) {
      if (s[i+1] == '\\' || s[i+1] == '\"' || s[i+1] == '\'')
	r << s[++i];
      else if (s[i+1] == 'n') {
	r << '\n'; i++;
      }
    }
    else r << s[i];
  return r;
}

/******************************************************************************
* TikZ pictures
******************************************************************************/

static bool
run_pdflatex (url tex) {
  if (!exists_in_path ("pdflatex")) {
    static bool warned= false;
    if (!warned) {
      convert_warning <<
	"pdflatex is not installed: TikZ pictures cannot be rendered" << LF;
      warned= true;
    }
    return false;
  }
  array<string> cmd;
  cmd << string ("pdflatex");
  cmd << string ("-output-directory=") * sys_concretize (head (tex));
  cmd << concretize (tex);
  //cout << cmd << LF;
  array<int> out; out << 1; out << 2;
  array<string> ret= evaluate_system (cmd, array<int> (),
				      array<string> (), out);
  //cout << "ret= " << ret << LF;
  if (ret [0] != "0" || ret[2] != "") {
    convert_warning << "cannot render TikZ picture" << LF;
    convert_warning << ret[1] << LF;
    convert_warning << ret[2] << LF;
    return false;
  }
  return true;
}

static string
replace_tikz_by_pdf (string s) {
  static int counter= 0;
  counter++;
  const string document_class_tag ("\\documentclass");
  const string beg_document_tag ("\\begin{document}");
  const string end_document_tag ("\\end{document}");
  const string beg_tikz_tag ("\\begin{tikzpicture}");
  const string end_tikz_tag ("\\end{tikzpicture}");
  int beg_document_class_pos= search_forwards (document_class_tag, s);
  if (beg_document_class_pos < 0) return s;
  int end_document_class_pos= beg_document_class_pos; 
  while (end_document_class_pos < N(s) &&
	 s[end_document_class_pos] != '}') end_document_class_pos++;
  if (end_document_class_pos == N(s)) return s;
  end_document_class_pos++;
  int beg_document_pos= search_forwards (beg_document_tag, s);
  int end_document_pos= search_forwards (end_document_tag, s);
  if (beg_document_pos < 0 || end_document_pos < 0) return s;
  int beg_tikz_pos= search_forwards (beg_tikz_tag, s);
  int end_tikz_pos= search_forwards (end_tikz_tag, s);
  if (beg_tikz_pos < 0 || end_tikz_pos < 0) return s;
  string r= string ("\\documentclass[border=3pt]{standalone}\n") *
    s (end_document_class_pos, beg_document_pos) *
    string ("\n") *  "\\usepackage{amsfonts}\n" *
    "\\usetikzlibrary{calc}\n" *
    beg_document_tag * string ("\n") *
    s (beg_tikz_pos, end_tikz_pos + N(end_tikz_tag)) *
    string ("\n") * end_document_tag * string ("\n");
  url temp= url_temp_dir ();
  url tex= temp * (as_string (counter) * ".tex");
  save_string (tex, r);
  if (!run_pdflatex (tex)) return s;
  url pdf= temp * (as_string (counter) * ".pdf");
  string pdf_str= replace (as_string (pdf), "\\", "/");
  string aux= s (0, beg_tikz_pos) *
    string ("\n") * "\\includegraphics{" * pdf_str * "}\n" *
    s (end_tikz_pos + N(end_tikz_tag), N(s));
  return replace_tikz_by_pdf (aux);
}

static string
extract_svg (string s) {
  //cout << s << LF;
  string beg_file_tag ("\\begin{filecontents*}");
  string end_file_tag ("\\end{filecontents*}");
  int beg_file_pos= search_forwards (beg_file_tag, s);
  int end_file_pos= search_forwards (end_file_tag, s);
  if (beg_file_pos < 0 || end_file_pos < 0) {
    beg_file_tag= "\\begin{filecontent*}";
    end_file_tag= "\\end{filecontent*}";
    beg_file_pos= search_forwards (beg_file_tag, s);
    end_file_pos= search_forwards (end_file_tag, s);
  }
  if (beg_file_pos < 0 || end_file_pos < 0) return s;
  int beg_name_pos= beg_file_pos + N(beg_file_tag);
  while (beg_name_pos < N(s) && s[beg_name_pos] != '{') beg_name_pos++;
  if (beg_name_pos >= N(s)) return s;
  beg_name_pos++;
  int end_name_pos= search_forwards ("}", beg_name_pos, s);
  if (beg_name_pos < 0 || end_name_pos < 0) return s;
  string file= trim_spaces (s (end_name_pos+1, end_file_pos));
  //cout << "file=" << file << LF;
  string name= trim_spaces (s (beg_name_pos, end_name_pos));
  //cout << "name= " << name << LF;
  url temp= url_temp_dir ();
  url f= temp * name;
  //cout << "f= " << as_string (f) << LF;
  save_string (f, file);
  string ret= s(0, beg_file_pos)
    * s (end_file_pos + N(end_file_tag), N(s));
  ret= replace (ret, "\\includesvg", "\\includegraphics");
  string f_str= replace (as_string (f), "\\", "/");
  ret= replace (ret, "{" * name * "}", "{" * f_str * "}");
  if (ends (name, ".svg")) {
    string b= name (0, N(name) - 4);
    ret= replace (ret, "{" * b * "}", "{" * f_str * "}");
  }
  //cout << "---\n" << ret <<"\n---\n";
  return extract_svg (ret);
}

/******************************************************************************
* History management
******************************************************************************/

// By ID

hashmap<string,string> ai_last_id ("");

void
ai_get_continuation (string& s, string model, string chat) {
  if (chat == "") return;
  //cout << "model= " << model << "\n";
  if (starts (model, "none")) {
    string key= model * "-" * chat;
    if (ai_last_id->contains (key)) {
      string id= ai_last_id[key];
      s= "Please follow up on your last answer with ID " * id * ". " * s;
    }
  }
}

void
ai_set_continuation (string s, string model, string chat) {
  if (chat == "") return;
  if (starts (model, "none")) {
    int pos= search_forwards ("\"id\":\"", s);
    if (pos < 0) return;
    pos += 6;
    int end= search_forwards ("\"", pos, s);
    if (end < 0) return;
    string key= model * "-" * chat;
    ai_last_id (key)= s (pos, end);
  }
}

// For albert, by passing previous prompts and answers

static const int ai_default_history_size= 3;
static hashmap<string,string> ai_current_prompt ("");
static list<string> null_string_list;
static hashmap<string,list<string> > ai_last_prompts (null_string_list);
static hashmap<string,list<string> > ai_last_answers (null_string_list);

static int
ai_get_history_size () {
  string s= get_preference ("albert chat history size");
  if (is_int (s)) return as_int (s);
  return ai_default_history_size;
}

static void
ai_set_current_prompt (string s, string model, string chat) {
  if (chat == "") return;
  string key= model * "-" * chat;
  ai_current_prompt(key)= s;
}

static string
ai_get_current_prompt (string model, string chat) {
  if (chat == "") return "";
  string key= model * "-" * chat;
  return ai_current_prompt[key];
}

static void
ai_set_last_prompt (string s, string model, string chat) {
  if (chat == "") return;
  string key= model * "-" * chat;
  list<string> l (s, ai_last_prompts[key]);
  ai_last_prompts(key)= l;
  const int max_size= ai_get_history_size ();
  if (N(ai_last_prompts[key]) > max_size)
    ai_last_prompts(key)= head (ai_last_prompts[key], max_size); 
}

static list<string>
ai_get_last_prompts (string model, string chat) {
  if (chat == "") return null_string_list;
  string key= model * "-" * chat;
  const int max_size= ai_get_history_size ();
  if (N(ai_last_prompts[key]) > max_size)
    ai_last_prompts[key]= head (ai_last_prompts[key], max_size);
  return ai_last_prompts[key];
}

static void
ai_set_last_answer (string s, string model, string chat) {
  if (chat == "") return;
  string key= model * "-" * chat;
  list<string> l (s, ai_last_answers[key]);
  ai_last_answers(key)= l;
  const int max_size= ai_get_history_size ();
  if (N(ai_last_answers[key]) > max_size)
    ai_last_answers(key)= head (ai_last_answers[key], max_size); 
}

static list<string>
ai_get_last_answers (string model, string chat) {
  if (chat == "") return null_string_list;
  string key= model * "-" * chat;
  const int max_size= ai_get_history_size ();
  if (N(ai_last_answers[key]) > max_size)
    ai_last_answers[key]= head (ai_last_answers[key], max_size);
  return ai_last_answers[key];
}

/******************************************************************************
* Command helpers
******************************************************************************/

static void
get_post_data (string& url, array<string>& headers, tree& data,
	       tree t) {
  url= t[0]->label;
  data= t[2];
  headers= array<string> ();
  for (int i= 0; i < N(t[1]); i++)
    if (is_atomic (t[1][i])) headers << t[1][i]->label;
}

static inline string
shell_quote (string s) {
  return "'" * replace (s, "'", "'\\''") * "'";
}

static string
to_shell_command (tree t) {
  if (is_compound (t, "eval_system", 1) && is_atomic (t[0]))
    return t[0]->label;
  if (is_compound (t, "http_post", 3) && is_atomic (t[0])
      && is_tuple (t[1])) {    
    string url; tree data; array<string> headers;
    get_post_data (url, headers, data, t);
    string cmd= "curl --silent -X POST " * shell_quote (url) * " \\\n";
    for (int i= 0; i+1 < N(headers); i += 2)
      cmd << "  -H " << shell_quote (headers[i])
	  << ":"  << shell_quote (headers[i+1]) << " \\\n";
    cmd << "  --data-binary " << shell_quote (tree_to_json (data));
    return cmd;
  }
  io_error << "as_shell_command, unknown command type: " << t << LF;
  return "";
}

string
ai_eval_command (tree t) {
  // cout << "ai_eval_command, " << t << LF;
  if (is_compound (t, "eval_system", 1) && is_atomic (t[0]))
    return eval_system (t[0]->label);
  if (is_compound (t, "http_post", 3) && is_atomic (t[0])
      && is_tuple (t[1])) {
    string url; tree data; array<string> headers;
    get_post_data (url, headers, data, t);
    return http_post_json (url, headers, data);
  }
  io_error << "ai_eval_command, wrong command: " << t << LF;
  return "";
}

bool
ai_async_eval_command (tree t, object callback) {
  if (is_compound (t, "eval_system", 1) && is_atomic (t[0]))
    return async_eval_system (t[0]->label, callback);
  if (is_compound (t, "http_post", 3) && is_atomic (t[0])
      && is_tuple (t[1]) && is_atomic (t[2])) {
    string url; tree data; array<string> headers; 
    get_post_data (url, headers, data, t);
    return async_http_post_json (url, headers, data, callback);
  }
  io_error << "ai_eval_command, wrong command: " << t << LF;
  return "";
}

/******************************************************************************
* Producing the query command for various engines
******************************************************************************/

tree
chatgpt_command (string s, string model, string chat) {
  (void) model;
  (void) chat;
  url u ("$TEXMACS_HOME_PATH/system/tmp/chatgpt.txt");
  if (save_string (u, s)) return "";
  string cmd= "openai -k 5000 complete " * as_string (u);
  return compound ("eval_system", cmd);
}

tree
gemini_command (string s, string model, string chat) {
  (void) model;
  (void) chat;
  string key= get_env ("GEMINI_API_KEY");
  string gem= "https://generativelanguage.googleapis.com/v1beta/models/gemini-2.0-flash:generateContent";
  string cmd= "curl \"" * gem * "\" \\\n";
  cmd << "  -H 'Content-Type: application/json' \\\n"
      << "  -H 'X-goog-api-key: " << key << "' \\\n"
      << "  -X POST \\"
      << "  -d '{\n"
      << "    \"contents\": [ {\n"
      << "      \"parts\": [ {\n"
      << "        \"text\": \"" << ai_quote (s) << "\"\n"
      << "      } ]\n"
      << "    } ]\n"
      << "  }'";
  return compound ("eval_system", cmd);
}

tree
ollama_command (string s, string model, string chat) {
  (void) chat;
  string server= get_preference ("ollama server", "localhost");
  string port  = get_preference ("ollama port", "11434");
  string model_= get_preference ("ollama model", "default");
  if (model_ == "default") model_= as_string (call ("ollama-default-model"));
  string cmd= "curl http://" * server * ":" * port * "/api/generate -d '{\n";
  cmd << "\"model\": \"" << model_ << "\",\n"
      << "\"prompt\": \"" << ai_quote (s) << "\",\n"
      << "\"stream\": false\n"
      << "}'";
  return compound ("eval_system", cmd);
}

tree
mistral_command (string s, string model, string chat) {
  (void) chat;
  string key= get_env ("MISTRAL_API_KEY");
  string cmd= "curl -X POST \\\n";
  cmd << "  -H \"Authorization: Bearer " << key << "\" \\\n"
      << "  -H \"Content-Type: application/json\" \\\n"
      << "  -d '{\n"
      << "    \"model\": \"" << model << "\",\n"
      << "    \"messages\": [ {\n"
      << "      \"role\": \"user\",\n"
      << "      \"content\": \"" << ai_quote (s) << "\"\n"
      << "    } ]\n"
      << "  }' \\\n"
      << "  https://api.mistral.ai/v1/chat/completions";
  return compound ("eval_system", cmd);
}

tree
albert_command (string s, string model, string agent,
		string chat, bool history) {
  (void) chat;
  string key= get_env ("ALBERT_API_KEY");
  if (key == "")
    key= get_preference ("albert api key");
  string model_= get_preference (model * " model", model);
  array<tree> v;
  v << json_object ("role", "system", "content", agent);
  if (history) {
    ai_set_current_prompt (s, model, chat);
    list<string> last_prompts= reverse (ai_get_last_prompts (model, chat));
    list<string> last_answers= reverse (ai_get_last_answers (model, chat));
    while (!is_nil (last_prompts) && !is_nil (last_answers)) {
      v << json_object ("role", "user", "content", last_prompts->item);
      v << json_object ("role", "assistant", "content", last_answers->item);
      last_prompts= last_prompts->next;
      last_answers= last_answers->next;
    }
  }
  v << json_object ("role", "user", "content", s);
  tree msg= json_array (v);
  tree data= json_object (array<tree> ("model", model_, "messages", msg));
  return compound ("http_post",
		   "https://albert.api.etalab.gouv.fr/v1/chat/completions",
		   tuple ("Authorization", "Bearer " * key,
			  "Content-Type", "application/json"), data);
}

tree
ai_command (string s, string model, string agent, string chat, bool history) {
  ai_get_continuation (s, model, chat);
  string engine= ai_engine (model);
  string s_= agent * " " * s;
  if (engine == "chatgpt") return chatgpt_command (s_, model, chat);
  if (engine == "gemini") return gemini_command (s_, model, chat);
  if (engine == "ollama") return ollama_command (s_, model, chat);
  if (engine == "mistral") return mistral_command (s_, model, chat);
  if (engine == "albert")
    return albert_command (s, model, agent, chat, history);
  return "";
}

static string
ai_latex_agent_description (string model) {
  string engine= ai_engine (model);
  if (engine == "albert") {
    return string ("Provide your answer in ")
    * "the form of an untitled utf-8 LaTeX document without any comments. "
    * "Use svg format 1.0 for images. Embed images in filecontent* environments. "
    * as_string (call ("ai-agents-get-interlocutor", object (engine)));
  }
  return string ("Please provide your answer in the form of an ")
    * "untitled LaTeX document.";
}

string
ai_latex_command (string s, string model, string chat) {
  string agent= ai_latex_agent_description (model);
  tree t= ai_command (s, model, agent, chat, true);
  return to_shell_command (t);
}

string
ai_latex_request (string s, string model, string chat) {
  string agent= ai_latex_agent_description (model);
  return tree_to_scheme (ai_command (s, model, agent, chat, true));
}

/******************************************************************************
* Extracting the output for various engines
******************************************************************************/

string
chatgpt_output (string val, string model, string chat) {
  (void) model; (void) chat;
  return val;
}

string
gemini_output (string val, string model, string chat) {
  //string x= val;
  //x= "> " * replace (x, "\n", "\n> ");
  //cout << x << "\n";
  (void) chat;
  (void) model;
  int pos= search_forwards ("\"text\": \"", val);
  if (pos < 0) return "";
  pos += 9;
  int end= pos;
  while (true) {
    end= search_forwards ("\"\n", end, val);
    if (end < 0) return "";
    int next= end + 2;
    while (next < N(val) && val[next] == ' ') next++;
    if (val[next] == '}') break;
    end= next;
  }
  string r= ai_unquote (val (pos, end));
  r= replace (r, "\\u0026", "&");
  r= replace (r, "\\u003c", "<");
  r= replace (r, "\\u003e", ">");
  return r;
}

string
ollama_output (string val, string model, string chat) {
  (void) chat;
  (void) model;
  int pos= search_forwards ("\"response\":\"", val);
  if (pos < 0) return "";
  pos += 12;
  int end= search_forwards ("\",\"done\":", pos, val);
  if (end < 0) return "";
  string r= ai_unquote (val (pos, end));
  r= replace (r, "\r\n", "\n");
  r= replace (r, "`\\u003c", "<");
  r= replace (r, "\\u003e`", ">");
  r= replace (r, "\\u0026", "&");
  r= replace (r, "\\u003c", "<");
  r= replace (r, "\\u003e", ">");
  if (occurs ("u003cbodyu003e", r) ||
      occurs ("u003cdiv id=", r)) {
    r= replace (r, "u003c", "<");
    r= replace (r, "u003e", ">");
  }
  return r;
}

string
mistral_output (string val, string model, string chat) {
  (void) chat;
  (void) model;
  int pos= search_forwards ("\"content\":\"", val);
  if (pos < 0) return "";
  pos += 11;
  int end= search_forwards ("\"}}]", pos, val);
  if (end < 0) return "";
  string r= ai_unquote (val (pos, end));
  return r;
}

string
albert_output (string val, string model, string chat) {
  (void) chat;
  (void) model;
  tree t= http_from_json (val);
  t= json_get (t, "choices");
  if (t == tree () || !is_func (t, TUPLE) || N(t) == 0) {
    //io_error << "albert_output, unexpected json object: " << val << LF;
    return "";
  }
  t= json_get (t[0], "message");
  if (t == tree () || !is_func (t, ATTR)) {
    //io_error << "albert_output, unexpected json object: " << val << LF;
    return "";
  }
  t= json_get (t, "content");
  if (t == tree () || !is_string (t)) {
    //io_error << "albert_output, unexpected json object: " << val << LF;
    return "";
  }
  string r= as_string (t);
  if (N(ai_get_current_prompt (model, chat)) > 0) {
    ai_set_last_prompt (ai_get_current_prompt (model, chat), model, chat);
    ai_set_last_answer (r, model, chat);
  }
  r= replace_tikz_by_pdf (r);
  r= extract_svg (r);
  // replace uft8 e2 80 af by ' '
  char* aux= (char*) malloc (N(r)+1);
  int j= 0;
  for (int i= 0; i < N(r); i++) {
    if (i+2 < N(r) &&
	(unsigned char) r[i]   == 0xe2 &&
	(unsigned char) r[i+1] == 0x80 &&
	(unsigned char) r[i+2] == 0xaf) {
      aux[j]= ' ';
      j++; i+=2;
      continue;
    }
    aux[j]= r[i]; j++;
  }
  r= string (aux, j);
  free (aux);
  return r;
}

string
ai_output (string s, string model, string chat) {
  ai_set_continuation (s, model, chat);
  string engine= ai_engine (model);
  if (engine == "chatgpt") return chatgpt_output (s, model, chat);
  if (engine == "gemini") return gemini_output (s, model, chat);
  if (engine == "ollama") return ollama_output (s, model, chat);
  if (engine == "mistral") return mistral_output (s, model, chat);
  if (engine == "albert") return albert_output (s, model, chat);
  return "";
}

string
un_escape_cr (string s) {
  int i, n= N(s);
  string r;
  for (i=0; i<n; )
    if (test (s, i, "\\n")) {
      if (test (s, i, "\\nabla")) r << s[i++];
      else if (test (s, i, "\\ncong")) r << s[i++];
      else if (test (s, i, "\\nearrow")) r << s[i++];
      else if (test (s, i, "\\neq")) r << s[i++];
      else if (test (s, i, "\\new")) r << s[i++];
      else if (test (s, i, "\\ngeq")) r << s[i++];
      else if (test (s, i, "\\nleq")) r << s[i++];
      else if (test (s, i, "\\nmid")) r << s[i++];
      else if (test (s, i, "\\noindent")) r << s[i++];
      else if (test (s, i, "\\not")) r << s[i++];
      else if (test (s, i, "\\nsim")) r << s[i++];
      else if (test (s, i, "\\nsub")) r << s[i++];
      else if (test (s, i, "\\nsup")) r << s[i++];
      else { r << '\n'; i += 2; }
    }
    else r << s[i++];
  return r;
}

static tree
embed_images (tree t) {
  if (is_atomic (t)) return t;
  if (is_func (t, IMAGE, 5)) {
    array<tree> a= A(t);
    if (is_func (a[0], TUPLE)) return t;
    string im_name= cork_to_utf8 (as_string (a[0]));
    url image= url_system (im_name);
    if (!exists (image)) image= url (im_name);
    if (!exists (image)) image= url_temp_dir () * (im_name * ".svg");
    string type= "", data;
    tree s (IMAGE);
    load_string (image, data, false);
    if (data == "") {
      std_error << "ai.cpp, cannot embed image: " << im_name << LF;
      return t;
    }
    s << tuple (tree (RAW_DATA, data), as_string (tail (image)));
    s << a[1] << a[2] << a[3] << a[4];
    return s;
  }
  array<tree> a= A(t);
  for (int i= 0; i < N(a); i++)
    a[i]= embed_images (a[i]);
  return tree (L(t), a);
}

tree
ai_latex_output (string s, string model, string chat) {
  string r= ai_output (s, model, chat);
  if (DEBUG_IO) {
    string x= un_escape_cr (r);
    x= "] " * replace (x, "\n", "\n] ");
    debug_io << x << "\n";
  }
  string pre, post;
  int start= search_forwards ("\\begin{document}", r);
  if (start < 0) { pre= ""; post= ""; return r; }
  int end= search_forwards ("\\end{document}", start, r);
  if (end < 0) { pre= ""; post= ""; return r; }
  start += 16;
  pre= r (0, start);
  post= r (end, N(r));
  r= r (start, end);
  r= replace (r, "\\maketitle", "");
  r= replace (r, "\\begin{lstlisting}", "\\begin{verbatim}");
  r= replace (r, "\\end{lstlisting}", "\\end{verbatim}");
  r= un_escape_cr (r);
  tree t= generic_to_tree (r, "latex-snippet");
  t= embed_images (t);
  return tree (WITH, MODE, "text", t);
}

/******************************************************************************
* Chat with ai
******************************************************************************/

string
ai_chat (string s, string model, string agent, string chat) {
  tree cmd= ai_command (s, model, agent, chat);
  string val= ai_eval_command (cmd);
  //if (DEBUG_IO) {
  //  debug_io << "input, " << cmd << LF;
  //  debug_io << "output, " << val << LF;
  //}
  string r= ai_output (val, model, chat);
  if (DEBUG_IO) {
    debug_io << "ai input, " << s << LF;
    debug_io << "ai output, " << r << LF;
  }
  return r;
}

array<string>
ai_get_body (string r) {
  int start= search_forwards ("<body>", r);
  if (start < 0)
    return array<string> (r, "", "");
  int end= search_forwards ("</body>", start, r);
  if (end < 0)
    return array<string> (r (start, N(r)) * "</body>", r (0, start), "");
  return array<string> (r (start, end+7), r (0, start), r (end+7, N(r)));
}

string
ai_chat (string s, string model, string agent, string chat,
	 string& pre, string& post) {
  string r= ai_chat (s, model, agent, chat);
  array<string> body= ai_get_body (r);
  pre = body[1];
  post= body[2];
  return body[0];
}

/******************************************************************************
* Automatic correction of spelling and grammar
******************************************************************************/

static string
ai_correct_agent_description (string lan, string model) {
  string engine= ai_engine (model);
  string q= string ("If necessary, then please correct the spelling ")
    * string ("and grammar of the following ") * lan
    * string (" text, and show me just the result, ")
    * string ("without further explanations or justifications:");
  if (engine == "albert") {
    q = string ("You are a native " * lan * " speaker. ");
    q << "You correct HTML documents. ";
    q << "Preserve HTML tags. Do not add new lines. ";
    q << as_string (call ("ai-agents-get-corrector", object (engine)));
    q << " Show explanations and justifications in comment tags at the end. ";
  }
  return q;
}

string
ai_correct (string s, string lan, string model, string chat,
	    array<string>& comments) {
  string agent= ai_correct_agent_description (lan, model);
  string pre, post;
  system_wait ("Correction in progress by", model);
  string ret= ai_chat (s, model, agent, chat, pre, post);
  system_wait ("");
  comments= array<string> ();
  int pos= 0, start;
  while ((start= search_forwards ("<!--", pos, post)) >= 0) {
    int end= search_forwards ("-->", start, post);
    if (end <= start) break;
    string comment= trim_spaces (post (start+4, end));
    if (N(comment) > 0)
      comments << comment;
    pos= end;
  }
  return ret;
}

tree
ai_post (tree t, tree u) {
  while (is_document (t) && is_document (u) && N(t) > 0 && N(u) > 1 &&
         u[N(u)-1] == "" && t[N(t)-1] != "")
    u= u (0, N(u) - 1);
  return u;
}

tree
ai_correct (tree t, string lan, string model, string chat) {
  array<string> comments;
  string s= compress_html (t);
  //cout << "s= " << s << "\n";
  string r= ai_correct (s, lan, model, chat, comments);
  //cout << "r= " << r << "\n";
  tree u= decompress_html (r);
  //cout << "u = " << u << "\n";
  tree ret= tree (TUPLE);
  ret << ai_post (r, u);
  for (int i= 0; i < N(comments); i++)
    ret << decompress_html (comments[i]);
  return ret;
}

/******************************************************************************
* Automatic translation
******************************************************************************/

static string
ai_translate_agent_description (string from, string into, string model) {
  string engine= ai_engine (model);
  string q= "Translate HTML documents from ";
  q << from << " into " << into << ", without explanations.";
  if (engine == "albert") {
    q << " " << as_string (call ("ai-agents-get-translator", object (engine)));
  }
  return q;
}

string
ai_translate (string s, string from, string into, string model, string chat) {
  string agent= ai_translate_agent_description (from, into, model);
  string pre, post;
  return ai_chat (s, model, agent, chat, pre, post);
}

tree
ai_translate (tree t, string from, string into, string model, string chat) {
  string s= compress_html (t);
  //cout << "s= " << s << "\n";
  system_wait ("Translation in progress by", model);
  string r= ai_translate (s, from, into, model, chat);
  system_wait ("");
  //cout << "r= " << r << "\n";
  tree u= decompress_html (r);
  //cout << "u = " << u << "\n";
  return ai_post (r, u);
}
