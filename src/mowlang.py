import MowImports as MI

MI.init(autoreset=True)

class MowLangInfo:
  NAME: MI.Final[str] = "MowLang"
  AUTHOR: MI.Final[str] = "WIIKDEV"
  RELEASE_DATE: MI.Final[str] = "2024-07-04"
  VERSION = "0.0.1"
  BUILD = 1
  RECENT_UPDATE = "2024-07-04"

  def Update(self) -> None:
    version_paths = [MI.os.path.join(MI.os.path.dirname(MI.os.path.abspath(__file__)), "VERSION.txt")]
    if hasattr(MI.sys, "_MEIPASS"):
      version_paths.insert(0, MI.os.path.join(MI.sys._MEIPASS, "VERSION.txt"))
    for version_path in version_paths:
      try:
        with open(version_path, encoding="utf-8") as f:
          data = f.readlines()
        if len(data) < 3:
          continue
        self.VERSION = data[0].strip()
        self.BUILD = int(data[1].strip())
        self.RECENT_UPDATE = data[2].strip()
        break
      except (FileNotFoundError, ValueError):
        continue

    return None


LanguageInfo: MowLangInfo = MowLangInfo()
LanguageInfo.Update()

keywords = MI.keywords
DEBUG = False
GLOBALS = {
  "FILE": "",
  "LINES": [],
  "LABELS": {},
  "VARIABLES": {},
  "FUNCTIONS": {},
  "CLASSES": {},
  "FILE_PATHS": []
}

program_filepath = ""
if len(MI.sys.argv) > 1: program_filepath = MI.sys.argv[1]
else: program_filepath = False
is_debug = len(MI.sys.argv) > 2 and MI.sys.argv[2].lower() == "--debug"


for arg in MI.sys.argv:
  if arg.endswith(".mow"):
    GLOBALS["FILE_PATHS"].append(arg)
  
  elif arg == "--debug":
    DEBUG = True


TOKENS: list[MI.Token] = []
CURRENT_TOKEN: MI.Token = None
DEPTH = 0
DATA_TYPES = ["INT", "FLOAT", "STR", "BOOL", "LIST", "DICT", "CHAR", "VOID"]
VAR_TYPE = "VOID"
MAKE_CONST = False
LINES = []


class ReturnException(Exception):
  def __init__(self, value):
    super().__init__("Function return")
    self.value = value


def DefineDefaultVariables():
  MI.SetVariable(GLOBALS, "StackDeprecationNoWarnings", False, False, "BOOL", 1, 1)
  MI.SetVariable(GLOBALS, "InputPrompt", "", False, "STR", 1, 1)
  # register EVAL as a builtin callable that evaluates a Python expression string
  def _mow_eval(code_str):
    try:
      import math as _math
      return eval(code_str, {"math": _math}, {})
    except Exception as e:
      raise Exception(f"EVAL error: {str(e)}")

  def _mow_len(obj):
    try:
      return len(obj)
    except Exception as e:
      raise Exception(f"LEN error: {str(e)}")

  try:
    GLOBALS["FUNCTIONS"]["EVAL"] = _mow_eval
    GLOBALS["FUNCTIONS"]["LEN"] = _mow_len
  except Exception:
    GLOBALS["FUNCTIONS"] = {"EVAL": _mow_eval, "LEN": _mow_len}


def OpenFile(filePath:str) -> str:
  GLOBALS["FILE"] = MI.os.path.abspath(filePath)
  temp = open(filePath, 'r').read()
  return temp


def Tokenize(FILE:str):
  global DEPTH
  tmpTokens: list[MI.Token] = []
  line = 1
  char_pos = 1
  i = 0
  buffer = ""
  in_string = False
  string_quote = None
  escape = False

  should_ignore = False
  block_comment = False

  while i < len(FILE):
    ch = FILE[i]

    if ch == "\n":
      line += 1
      char_pos = 1
    else:
      char_pos += 1

    if ch == '/' and i+1 < len(FILE) and FILE[i+1] == '*' and not block_comment:
      block_comment = True
      should_ignore = True
      i += 2
      continue
    elif ch == '*' and i+1 < len(FILE) and FILE[i+1] == '/' and block_comment:
      block_comment = False
      should_ignore = False
      i += 2
      continue

    if in_string:
      buffer += ch
      if escape:
        escape = False
      elif ch == '\\':
        escape = True
      elif ch == string_quote:
        tmpTokens.append(MI.Validate(buffer, line, char_pos - len(buffer), GLOBALS, GLOBALS["LINES"], DEPTH))
        buffer = ""
        in_string = False
        string_quote = None
    elif should_ignore or block_comment:
      if ch == '\n':
        should_ignore = False
    elif ch == '/' and i+1 < len(FILE) and FILE[i+1] == '/':
      should_ignore = True
    else:
      if ch in ('"', "'"):
        if buffer:
          tmpTokens.append(MI.Validate(buffer, line, char_pos - len(buffer), GLOBALS, GLOBALS["LINES"], DEPTH))
          buffer = ""
        in_string = True
        string_quote = ch
        buffer = ch
      elif ch in ['{', '[', '(']:
        if buffer:
          tmpTokens.append(MI.Validate(buffer, line, char_pos - len(buffer), GLOBALS, GLOBALS["LINES"], DEPTH))
          buffer = ""

        tok = MI.Validate(ch, line, char_pos, GLOBALS, GLOBALS["LINES"], DEPTH)
        tmpTokens.append(tok)
        DEPTH+=1
      elif ch in ['}', ']', ")"]:
        if buffer:
          tmpTokens.append(MI.Validate(buffer, line, char_pos - len(buffer), GLOBALS, GLOBALS["LINES"], DEPTH))
          buffer = ""
        DEPTH -= 1
        tok = MI.Validate(ch, line, char_pos, GLOBALS, GLOBALS["LINES"], DEPTH)
        tmpTokens.append(tok)
      elif ch.isspace():
        if buffer:
          tmpTokens.append(MI.Validate(buffer, line, char_pos - len(buffer), GLOBALS, GLOBALS["LINES"], DEPTH))
          buffer = ""
        tmpTokens.append(MI.Validate(ch, line, char_pos, GLOBALS, GLOBALS["LINES"], DEPTH))
      elif ch.isalnum() or ch == '_':
        buffer += ch
      elif ch == '.':
        try:
          if i + 1 >= len(FILE) or not FILE[i + 1].isdigit():
            raise ValueError
          float(buffer)
          buffer+=ch
        except ValueError:
          if buffer:
            tmpTokens.append(MI.Validate(buffer, line, char_pos - len(buffer), GLOBALS, GLOBALS["LINES"], DEPTH))
            buffer = ""
          tmpTokens.append(MI.Validate(ch, line, char_pos, GLOBALS, GLOBALS["LINES"], DEPTH))
      elif not buffer and ch == '\\':
        buffer += ch
      elif ch == '-' and not buffer and i+1 < len(FILE) and FILE[i+1].isdigit():
        prev_tok_type = None
        
        j = len(tmpTokens) - 1
        while j >= 0:
          if tmpTokens[j].type != "whitespace":
            prev_tok_type = tmpTokens[j].type
            break
          j -= 1

        if prev_tok_type is None or prev_tok_type in ("left_parenthesis", "left_bracket", "left_key", "comma", "assignment_operator", "arithmetic_operator", "relational_operator", "logical_operator"):
          buffer += ch
        else:
          tmpTokens.append(MI.Validate(ch, line, char_pos - len(buffer), GLOBALS, GLOBALS["LINES"], DEPTH))
      else:
        if buffer:
          tmpTokens.append(MI.Validate(buffer, line, char_pos - len(buffer), GLOBALS, GLOBALS["LINES"], DEPTH))
          buffer = ""
        
        next_ch = FILE[i+1] if i+1 < len(FILE) else ''
        two = ch + next_ch
        if two in ['<=', '>=', '==', '!=', '&&', '||']:
          tmpTokens.append(MI.Validate(two, line, char_pos - len(buffer), GLOBALS, GLOBALS["LINES"], DEPTH))
          i += 1
        else:
          tmpTokens.append(MI.Validate(ch, line, char_pos - len(buffer), GLOBALS, GLOBALS["LINES"], DEPTH))

    if len(tmpTokens) > 0 and tmpTokens[-1].type == "rawbyte":
      MI.ThrowSyntaxError("Maybe missing ';'?", tmpTokens[-1], GLOBALS)

    i += 1

  if buffer:
    tmpTokens.append(MI.Validate(buffer, line, char_pos - len(buffer), GLOBALS, GLOBALS["LINES"], DEPTH))
  
  tmpTokens.append(MI.Token("EOF", None, line, char_pos))

  return tmpTokens


def Run(Tokens: list[MI.Token] = [], custom_GLOBALS: dict = None):
  global MAKE_CONST, VAR_TYPE, CURRENT_TOKEN, DEPTH, GLOBALS
  
  if custom_GLOBALS is not None:
    GLOBALS = custom_GLOBALS
  
  # Check if this is the top-level call (has all tokens for labels)
  is_top_level = "MAIN_TOKENS" not in GLOBALS or Tokens is GLOBALS["MAIN_TOKENS"]
  if is_top_level and "MAIN_TOKENS" not in GLOBALS:
    GLOBALS["MAIN_TOKENS"] = Tokens
  
  i = 0

  while i < len(Tokens):
    try:
      token = Tokens[i]
      CURRENT_TOKEN = token
      i+=1
      
      if token.type == "EOF" and DEPTH == 0:
        break

      elif token.type == "EOF" and DEPTH > 0:
        MI.ThrowSyntaxError("Unmatched left parenthesis", Tokens[i-2], GLOBALS)

      elif token.type == "semicolon" and DEPTH == 0:
        continue

      elif token.type == "semicolon" and DEPTH > 0:
        MI.ThrowSyntaxError("Unlosed left parenthesis", token, GLOBALS)

      elif token.type == "keyword":
        if token.aux in (keywords[0], keywords[1]):  # PRINT
          nxt_line = token.aux[-1] == 'L'

          next_token = Tokens[i]
          i += 1
          if next_token.type == "left_parenthesis":
            expr_tokens = []
            while i < len(Tokens):
              token2 = Tokens[i]
              i+=1
              if token2.type == "right_parenthesis" and token2.depth == next_token.depth:
                break

              expr_tokens.append(token2)

            result = str(MI.EvalExpr(expr_tokens, GLOBALS, GLOBALS["LINES"])) if expr_tokens else ""
            print(MI.codecs.decode(result, 'unicode_escape'), end='\n' if nxt_line else '')
            try:
              semicolon_token = Tokens[i]
              if semicolon_token.type != "semicolon":
                MI.ThrowSyntaxError("Expected ';' after PRINT statement", token2, GLOBALS)
            except IndexError:
              MI.ThrowSyntaxError("Expected ';' after PRINT statement", token2, GLOBALS)
          else:
            MI.ThrowSyntaxError("Expected '(' after PRINT", token, GLOBALS)
          continue

        elif token.aux == keywords[2]:   # EXIT
          next_token = Tokens[i]
          i+=1

          if next_token.type == "left_parenthesis":
            try:
              next_token2 = Tokens[i]
              i+=1

              if next_token2.type == "numeric_literal":
                expr = [next_token2]
                depth = 0

                while i < len(Tokens):
                  next_token3 = Tokens[i]
                  i+=1
                  if next_token3.type == "left_parenthesis":
                    depth += 1
                    expr.append(next_token3)
                  elif next_token3.type == "right_parenthesis":
                    if depth == 0:
                      exit_code = MI.EvalExpr(expr, GLOBALS, LINES)
                      i-=1
                      break
                    depth -= 1
                    expr.append(next_token3)
                  else:
                    expr.append(next_token3)

              elif next_token2.type == "right_parenthesis":
                exit_code = 0
                MI.MowLangQuit("Program exited succesfully.", exit_code, GLOBALS, next_token2.line, next_token2.char_pos)
              elif next_token2.type == "identifier":
                try:
                  exit_code = int(GLOBALS["VARIABLES"][next_token2.aux].value)
                except KeyError:
                  MI.ThrowNameError(f"Undefined variable inside current scope: {next_token2.aux}", next_token2, GLOBALS)
                except ValueError:
                  MI.ThrowTypeError(f"Cannot convert variable '{next_token2.aux}' to integer for EXIT code", next_token2, GLOBALS)
              else:
                MI.ThrowTypeError("Expected numeric literal or integer variable for EXIT code", next_token2, GLOBALS)

              try:
                next_token3 = Tokens[i]
                if next_token3.type == "right_parenthesis":
                  MI.MowLangQuit("Program exited succesfully.", exit_code, GLOBALS, next_token3.line, next_token3.char_pos)
                else:
                  MI.ThrowSyntaxError("Expected ')' after EXIT code", next_token3, GLOBALS)
              except Exception as e:
                MI.ThrowSyntaxError("Expected ')' after EXIT code", next_token2, GLOBALS)
            except IndexError:
              MI.ThrowTypeError("Expected numeric literal, variable or left parenthesis for EXIT code", next_token, GLOBALS)
            continue
          else:
            MI.ThrowSyntaxError("Expected '(' after EXIT", next_token, GLOBALS)
            continue

        elif token.aux == keywords[3]:   # LABEL
          next_token: MI.Token = Tokens[i]
          i+=1
          if next_token.type == "left_parenthesis":
            expr: list[MI.Token] = []
            while i < len(Tokens):
              next_token2: MI.Token = Tokens[i]
              i+=1
              if next_token2.type == "right_parenthesis" and next_token2.depth == next_token.depth:
                if len(expr) == 0:
                  MI.ThrowTypeError("LABEL takes 1 argument 0 recieved", next_token2, GLOBALS)
                elif len(expr) == 1:
                  i_s = MI.IsString(expr[0].aux)
                  if not i_s:
                    result = MI.EvalExpr(expr, GLOBALS, GLOBALS["LINES"])
                  else:
                    result = expr[0].value
                else:
                  result = MI.EvalExpr(expr, GLOBALS, GLOBALS["LINES"])
                
                tr = type(result)
                if tr in [bool, int, float, dict, list]:
                  MI.ThrowTypeError(f"Cannot use {'BOOL' if tr == bool else ('INT' if tr == float else ('FLOAT' if tr == float else ('DICT' if tr == dict else 'LIST')))} to name LABELS", next_token, GLOBALS)

                next_token3 = Tokens[i]
                i+=1
                if next_token3.type != "semicolon":
                  MI.ThrowSyntaxError("Expected semicolon after ')'", next_token2, GLOBALS)
                
                GLOBALS["LABELS"][result] = MI.Label(result, i)
                break
              expr.append(next_token2)
          else:
            MI.ThrowSyntaxError("Expected '(' after LABEL statement", next_token, GLOBALS)

        elif token.aux == keywords[4]:   # FUNCTION
          ret_type = "VOID"
          is_const = False
          if Tokens[i].type == "data_type":
            ret_type = Tokens[i].aux
            i += 1

          if i < len(Tokens) and Tokens[i].type == "const":
            is_const = True
            i += 1
          
          if i < len(Tokens) and Tokens[i].type == "static":
            is_const = True
            i += 1
      
          name_tok: MI.Token = Tokens[i]
          i += 1
          if name_tok.type != "identifier":
            MI.ThrowSyntaxError("Expected function name after FUNCTION (and optional type/CONST)", name_tok, GLOBALS)

          if i >= len(Tokens) or Tokens[i].type != "left_parenthesis":
            MI.ThrowSyntaxError("Expected '(' after function name", Tokens[i] if i < len(Tokens) else name_tok, GLOBALS)
          
          i += 1
          params: list[MI.FunctionParam] = []
          param_buf: list[MI.Token] = []
          depth = 0
          def flush_param(buf: list[MI.Token]):
            if not buf:
              return
            
            toklist = [t for t in buf if t.type != "whitespace"]
            if not toklist:
              return
            
            if toklist[0].type != "identifier":
              MI.ThrowSyntaxError("Parameter must start with identifier", toklist[0], GLOBALS)
            pname = toklist[0].aux
            ptype = "*"
            pdefault = MI.NotNull()
            
            colon_idx = next((idx for idx,t in enumerate(toklist) if t.type == "colon"), None)
            eq_idx = next((idx for idx,t in enumerate(toklist) if t.type == "assignment_operator"), None)
            if colon_idx is not None:
              if colon_idx+1 >= len(toklist) or toklist[colon_idx+1].type != "data_type":
                MI.ThrowSyntaxError("Expected type after ':' in parameter", toklist[colon_idx], GLOBALS)
              ptype = toklist[colon_idx+1].aux
            if eq_idx is not None:
              def_tokens = toklist[eq_idx+1:]
              if not def_tokens:
                MI.ThrowSyntaxError("Expected default value after '='", toklist[eq_idx], GLOBALS)
                  
              try:
                val = MI.EvalExpr(def_tokens, GLOBALS, GLOBALS["LINES"])
              except Exception as e:
                MI.ThrowRuntimeError(str(e), def_tokens[0], GLOBALS)
                  
              if ptype != "*":
                val, ok = MI.Convert(val, ptype, True, name_tok.line, name_tok.char_pos, GLOBALS, def_tokens[0])
              pdefault = val
            params.append(MI.FunctionParam(pname, ptype, pdefault))

          while i < len(Tokens):
            t = Tokens[i]
            i += 1
            if t.type == "left_parenthesis":
              depth += 1
              param_buf.append(t)
            elif t.type == "right_parenthesis":
              if depth == 0:
                flush_param(param_buf)
                param_buf = []
                break
              depth -= 1
              param_buf.append(t)
            elif t.type == "comma" and depth == 0:
              flush_param(param_buf)
              param_buf = []
            else:
              if t.type != "whitespace":
                param_buf.append(t)

          body_start = Tokens[i]
          i += 1
          if body_start.type != "left_key":
            MI.ThrowSyntaxError("Expected '{' to start function body", body_start, GLOBALS)

          body_tokens: list[MI.Token] = []
          while i < len(Tokens):
            t2 = Tokens[i]
            i += 1
            if t2.type == "right_key" and t2.depth == body_start.depth:
              break
            body_tokens.append(t2)

          GLOBALS["FUNCTIONS"][name_tok.aux] = MI.Function(name_tok.aux, params, body_tokens, ret_type, is_const)
          continue

        elif token.aux == keywords[5]:   # GOTO
          next_token = Tokens[i]
          i+=1
          if next_token.type != "left_parenthesis":
            MI.ThrowSyntaxError("Expected '(' after GOTO statement", next_token, GLOBALS)

          expr: list[MI.Token] = []
          while i < len(Tokens):
            next_token2 = Tokens[i]
            i+=1
            if next_token2.type == "right_parenthesis" and next_token2.depth == next_token.depth:
              if not expr:
                MI.ThrowSyntaxError("Label identifier must not me empty", next_token2, GLOBALS)
              break

            expr.append(next_token2)

          result = MI.EvalExpr(expr, GLOBALS, GLOBALS["LINES"])
          result, s = MI.Convert(result, "STR", True, next_token2.line, next_token2.char_pos, GLOBALS, next_token2)
          if result not in GLOBALS["LABELS"]:
              MI.ThrowRuntimeError(f"Label named '{result}' is not defined inside current scope", next_token2, GLOBALS)
          
          target_pos = GLOBALS["LABELS"][result].pos
          next_token3 = Tokens[i]
          i+=1
          if next_token3.type != "semicolon":
            MI.ThrowSyntaxError("Expected ';' after GOTO statement", next_token2, GLOBALS)

          # Raise exception to jump out of nested calls (IF, WHILE, etc.)
          raise MI.GotoException(result, target_pos)
        
        elif token.aux == keywords[6]:   # RETURN
          next_token = Tokens[i]
          i += 1
          if next_token.type != "left_parenthesis":
            MI.ThrowSyntaxError("Expected '(' after RETURN", next_token, GLOBALS)

          expr_tokens: list[MI.Token] = []
          while i < len(Tokens):
            t = Tokens[i]
            i += 1
            if t.type == "right_parenthesis" and t.depth == next_token.depth:
              break
            expr_tokens.append(t)

          if expr_tokens:
            result = MI.EvalExpr(expr_tokens, GLOBALS, GLOBALS["LINES"])
          else:
            result = None

          if i >= len(Tokens):
            MI.ThrowSyntaxError("Expected ';' after RETURN", Tokens[i-1] if i-1 < len(Tokens) else next_token, GLOBALS)
          sem_tok = Tokens[i]
          i += 1
          if sem_tok.type != "semicolon":
            MI.ThrowSyntaxError("Expected ';' after RETURN", sem_tok, GLOBALS)

          if not GLOBALS.get("_in_function", False):
            MI.ThrowRuntimeError("RETURN can only be used inside a function", token, GLOBALS)

          raise ReturnException(result)

        elif token.aux == keywords[7]:   # CLASS
          if i >= len(Tokens):
            MI.ThrowSyntaxError("Expected class name", token, GLOBALS)

          class_name_token = Tokens[i]
          i += 1
          if class_name_token.type != "identifier":
            MI.ThrowSyntaxError(f"Class name must be an identifier, not {class_name_token.type.upper()}", class_name_token, GLOBALS)
          
          class_name = class_name_token.aux
          if i >= len(Tokens):
            MI.ThrowSyntaxError("Expected '{' after class name", class_name_token, GLOBALS)

          if Tokens[i].type != "left_key":
              MI.ThrowSyntaxError(f"Expected '{{', got '{Tokens[i].value}' ({Tokens[i].type})", Tokens[i], GLOBALS)
          
          body_start_token = Tokens[i]
          i += 1
          class_body_tokens = []
          depth = 1
          while i < len(Tokens):
            current_token = Tokens[i]
            i += 1
            if current_token.type == "right_key":
              depth -= 1
              if depth == 0:
                break
              class_body_tokens.append(current_token)
            elif current_token.type == "left_key":
              depth += 1
              class_body_tokens.append(current_token)
            else:
              class_body_tokens.append(current_token)
          
          if depth != 0:
            MI.ThrowSyntaxError("Unmatched '{' in class definition", body_start_token, GLOBALS)

          methods = {}
          properties = {}
          j = 0
          while j < len(class_body_tokens):
            if j >= len(class_body_tokens):
              break
                
            member_token = class_body_tokens[j]
            j += 1
            
            if member_token.type == "keyword" and member_token.aux == "FUNCTION":
              if j >= len(class_body_tokens):
                break
                  
              ret_type = "VOID"
              is_const = False
              
              if j < len(class_body_tokens) and class_body_tokens[j].type == "data_type":
                ret_type = class_body_tokens[j].aux
                j += 1
              
              if j >= len(class_body_tokens) or class_body_tokens[j].type != "identifier":
                MI.ThrowSyntaxError("Expected method name", class_body_tokens[j-1] if j > 0 else member_token, GLOBALS)
              
              method_name_token = class_body_tokens[j]
              method_name = method_name_token.aux
              j += 1
              if j >= len(class_body_tokens) or class_body_tokens[j].type != "left_parenthesis":
                MI.ThrowSyntaxError("Expected '(' after method name", method_name_token, GLOBALS)
              
              param_start = class_body_tokens[j]
              j += 1
              params = []
              param_buf = []
              param_depth = 0
              def flush_param(buf):
                if not buf:
                  return
                
                toklist = [t for t in buf if t.type != "whitespace"]
                if not toklist:
                  return
                
                if toklist[0].type != "identifier":
                  MI.ThrowSyntaxError("Parameter must start with identifier", toklist[0], GLOBALS)
                
                pname = toklist[0].aux
                ptype = "*"
                pdefault = MI.NotNull()
                colon_idx = next((idx for idx,t in enumerate(toklist) if t.type == "colon"), None)
                eq_idx = next((idx for idx,t in enumerate(toklist) if t.type == "assignment_operator"), None)
                if colon_idx is not None:
                  if colon_idx+1 >= len(toklist) or toklist[colon_idx+1].type != "data_type":
                    MI.ThrowSyntaxError("Expected type after ':' in parameter", toklist[colon_idx], GLOBALS)
                  ptype = toklist[colon_idx+1].aux
                
                if eq_idx is not None:
                  def_tokens = toklist[eq_idx+1:]
                  if not def_tokens:
                    MI.ThrowSyntaxError("Expected default value after '='", toklist[eq_idx], GLOBALS)
                  
                  try:
                    val = MI.EvalExpr(def_tokens, GLOBALS, GLOBALS["LINES"])
                  except Exception as e:
                    MI.ThrowRuntimeError(str(e), def_tokens[0], GLOBALS)
                  
                  if ptype != "*":
                    val, ok = MI.Convert(val, ptype, True, method_name_token.line, method_name_token.char_pos, GLOBALS, def_tokens[0])
                  pdefault = val
                
                params.append(MI.FunctionParam(pname, ptype, pdefault))
              
              while j < len(class_body_tokens):
                t = class_body_tokens[j]
                j += 1
                
                if t.type == "left_parenthesis":
                  param_depth += 1
                  param_buf.append(t)
                elif t.type == "right_parenthesis":
                  if param_depth == 0:
                    flush_param(param_buf)
                    param_buf = []
                    break
                  param_depth -= 1
                  param_buf.append(t)
                elif t.type == "comma" and param_depth == 0:
                  flush_param(param_buf)
                  param_buf = []
                else:
                  if t.type != "whitespace":
                    param_buf.append(t)
              
              if j >= len(class_body_tokens):
                MI.ThrowSyntaxError("Expected '{' to start method body", class_body_tokens[j-1] if j > 0 else param_start, GLOBALS)
              
              body_start = class_body_tokens[j]
              j += 1
              if body_start.type != "left_key":
                MI.ThrowSyntaxError("Expected '{' to start method body", body_start, GLOBALS)
              
              method_body_tokens = []
              method_depth = 1
              while j < len(class_body_tokens):
                t2 = class_body_tokens[j]
                j += 1
                
                if t2.type == "right_key":
                  method_depth -= 1
                  if method_depth == 0:
                    break
                  method_body_tokens.append(t2)
                elif t2.type == "left_key":
                  method_depth += 1
                  method_body_tokens.append(t2)
                else:
                  method_body_tokens.append(t2)
              
              if method_depth != 0:
                MI.ThrowSyntaxError("Unmatched '{' in method definition", body_start, GLOBALS)
              
              method_func = MI.Function(method_name, params, method_body_tokens, ret_type, is_const)
              methods[method_name] = method_func
                
            elif member_token.type == "data_type":
              prop_type = member_token.aux
              if j >= len(class_body_tokens):
                MI.ThrowSyntaxError("Expected property name", member_token, GLOBALS)
              
              prop_name_token = class_body_tokens[j]
              j += 1
              if prop_name_token.type != "identifier":
                MI.ThrowSyntaxError("Property name must be an identifier", prop_name_token, GLOBALS)
              
              prop_name = prop_name_token.aux
              is_const = False
              if j < len(class_body_tokens) and class_body_tokens[j].type == "const":
                is_const = True
                j += 1
              
              if j < len(class_body_tokens) and class_body_tokens[j].type == "assignment_operator":
                j += 1
                while j < len(class_body_tokens) and class_body_tokens[j].type != "semicolon":
                  j += 1
                if j < len(class_body_tokens):
                  j += 1
              
              elif j < len(class_body_tokens) and class_body_tokens[j].type == "semicolon":
                j += 1
              else:
                MI.ThrowSyntaxError("Expected ';' after property declaration", class_body_tokens[j-1] if j > 0 else prop_name_token, GLOBALS)
              
              properties[prop_name] = (prop_type, is_const)
            
            elif member_token.type == "semicolon":
              continue
                  
          new_class = MI.Class(class_name, methods, properties, None)
          GLOBALS["CLASSES"][class_name] = new_class
          continue

        elif token.aux == keywords[8]:   # FOR
          if i >= len(Tokens):
            MI.ThrowSyntaxError("Expected '(' after FOR", token, GLOBALS)

          next_token = Tokens[i]
          i += 1
          if next_token.type != "left_parenthesis":
            MI.ThrowSyntaxError("Expected '(' after FOR", next_token, GLOBALS)
          expr_tokens = []
          while i < len(Tokens):
            t = Tokens[i]
            i += 1
            if t.type == "right_parenthesis" and t.depth == next_token.depth:
              break
            expr_tokens.append(t)

          if i >= len(Tokens):
            MI.ThrowSyntaxError("Expected '{' after FOR(...)", token, GLOBALS)

          body_start = Tokens[i]
          i += 1
          if body_start.type != "left_key":
            MI.ThrowSyntaxError("Expected '{' after FOR(...)", body_start, GLOBALS)

          body_tokens = []
          depth = 1
          while i < len(Tokens):
            t = Tokens[i]
            i += 1
            if t.type == "left_key":
              depth += 1
              body_tokens.append(t)
              continue
            if t.type == "right_key":
              depth -= 1
              if depth == 0:
                break
              body_tokens.append(t)
              continue
            body_tokens.append(t)

          has_semicolon = any(t.type == "semicolon" for t in expr_tokens)
          has_colon = any(t.type == "colon" for t in expr_tokens)
          if has_semicolon and not has_colon:
            MI.RunFor3Parts(expr_tokens, body_tokens, GLOBALS, GLOBALS["LINES"])
          elif has_colon and not has_semicolon:
            MI.RunForIterable(expr_tokens, body_tokens, GLOBALS, GLOBALS["LINES"])
          else:
            MI.ThrowSyntaxError("Ambiguous or invalid FOR syntax", token, GLOBALS)
          continue

        elif token.aux == keywords[9]:   # WHILE
          if i >= len(Tokens):
            MI.ThrowSyntaxError("Expected '(' after WHILE", token, GLOBALS)

          next_token = Tokens[i]
          i += 1
          if next_token.type != "left_parenthesis":
            MI.ThrowSyntaxError("Expected '(' after WHILE", next_token, GLOBALS)

          condition_tokens = []
          while i < len(Tokens):
            t = Tokens[i]
            i += 1
            if t.type == "right_parenthesis" and t.depth == next_token.depth:
              break
            condition_tokens.append(t)

          if i >= len(Tokens):
            MI.ThrowSyntaxError("Expected '{' after WHILE(...)", token, GLOBALS)

          body_start = Tokens[i]
          i += 1
          if body_start.type != "left_key":
            MI.ThrowSyntaxError("Expected '{' after WHILE(...)", body_start, GLOBALS)

          body_tokens = []
          depth = 1
          while i < len(Tokens):
            t = Tokens[i]
            i += 1
            if t.type == "left_key":
              depth += 1
              body_tokens.append(t)
              continue
            if t.type == "right_key":
              depth -= 1
              if depth == 0:
                break
              body_tokens.append(t)
              continue
            body_tokens.append(t)

          MI.RunWhile(condition_tokens, body_tokens, GLOBALS, GLOBALS["LINES"])
          continue

        elif token.aux == keywords[15]:  # IF
          if i >= len(Tokens):
            MI.ThrowSyntaxError("Expected '(' after IF", token, GLOBALS)

          next_token = Tokens[i]
          i += 1
          if next_token.type != "left_parenthesis":
            MI.ThrowSyntaxError("Expected '(' after IF", next_token, GLOBALS)

          condition_tokens = []
          while i < len(Tokens):
            t = Tokens[i]
            i += 1
            if t.type == "right_parenthesis" and t.depth == next_token.depth:
              break
            condition_tokens.append(t)

          if i >= len(Tokens):
            MI.ThrowSyntaxError("Expected '{' after IF(...)", token, GLOBALS)

          body_start = Tokens[i]
          i += 1
          if body_start.type != "left_key":
            MI.ThrowSyntaxError("Expected '{' after IF(...)", body_start, GLOBALS)

          body_tokens = []
          depth = 1
          while i < len(Tokens):
            t = Tokens[i]
            i += 1
            if t.type == "left_key":
              depth += 1
              body_tokens.append(t)
              continue
            if t.type == "right_key":
              depth -= 1
              if depth == 0:
                break
              body_tokens.append(t)
              continue
            body_tokens.append(t)

          elseif_parts = []
          else_tokens = None
          while i < len(Tokens):
            while i < len(Tokens) and Tokens[i].type in ("whitespace", "semicolon"):
              i += 1
            
            if i >= len(Tokens):
              break

            if Tokens[i].type == "keyword" and Tokens[i].aux == keywords[17]:  # ELSEIF
              elseif_token = Tokens[i]
              i += 1
              if i >= len(Tokens):
                MI.ThrowSyntaxError("Expected '(' after ELSEIF", elseif_token, GLOBALS)

              elseif_paren = Tokens[i]
              i += 1
              if elseif_paren.type != "left_parenthesis":
                MI.ThrowSyntaxError("Expected '(' after ELSEIF", elseif_paren, GLOBALS)

              elseif_condition = []
              while i < len(Tokens):
                t = Tokens[i]
                i += 1
                if t.type == "right_parenthesis" and t.depth == elseif_paren.depth:
                  break
                elseif_condition.append(t)

              if i >= len(Tokens):
                MI.ThrowSyntaxError("Expected '{' after ELSEIF(...)", elseif_token, GLOBALS)

              elseif_body_start = Tokens[i]
              i += 1
              if elseif_body_start.type != "left_key":
                MI.ThrowSyntaxError("Expected '{' after ELSEIF(...)", elseif_body_start, GLOBALS)

              elseif_body = []
              elseif_depth = 1
              while i < len(Tokens):
                t = Tokens[i]
                i += 1
                if t.type == "left_key":
                  elseif_depth += 1
                  elseif_body.append(t)
                  continue
                if t.type == "right_key":
                  elseif_depth -= 1
                  if elseif_depth == 0:
                    break
                  elseif_body.append(t)
                  continue
                elseif_body.append(t)

              elseif_parts.append((elseif_condition, elseif_body))

            elif Tokens[i].type == "keyword" and Tokens[i].aux == keywords[16]:  # ELSE
              else_token = Tokens[i]
              i += 1
              if i >= len(Tokens):
                MI.ThrowSyntaxError("Expected '{' after ELSE", else_token, GLOBALS)

              else_body_start = Tokens[i]
              i += 1
              if else_body_start.type != "left_key":
                MI.ThrowSyntaxError("Expected '{' after ELSE", else_body_start, GLOBALS)

              else_body = []
              else_depth = 1
              while i < len(Tokens):
                t = Tokens[i]
                i += 1
                if t.type == "left_key":
                  else_depth += 1
                  else_body.append(t)
                  continue
                if t.type == "right_key":
                  else_depth -= 1
                  if else_depth == 0:
                    break
                  else_body.append(t)
                  continue
                else_body.append(t)

              else_tokens = else_body
              break
            else:
              break

          MI.RunIf(condition_tokens, body_tokens, elseif_parts, else_tokens, GLOBALS, GLOBALS["LINES"])
          continue

        elif token.aux == keywords[10]:  # BREAK
          raise MI.BreakException(token)

        elif token.aux == keywords[11]:  # CONTINUE
          raise MI.ContinueException(token)

        elif token.aux == keywords[12]:  # BREAKPOINT
          if i >= len(Tokens):
            MI.ThrowSyntaxError("Expected '(' after BREAKPOINT", token, GLOBALS)

          next_token = Tokens[i]
          i += 1
          if next_token.type != 'left_parenthesis':
            MI.ThrowSyntaxError("Expected '(' after BREAKPOINT", next_token, GLOBALS)

          if i >= len(Tokens):
            MI.ThrowSyntaxError("Expected ')' or expression", next_token, GLOBALS)

          next_token = Tokens[i]
          i += 1
          if next_token.type == 'right_parenthesis':
            should_break = False

          else:
            if next_token.type == 'boolean_literal':
              should_break = next_token.aux == "TRUE"
            elif next_token.type == 'identifier':
              should_break = MI.EvalExpr(Tokens[i-1:], GLOBALS, GLOBALS["LINES"] )
            else:
              MI.ThrowSyntaxError("BREAKPOINT takes an optional boolean or expression", next_token, GLOBALS)

            if i >= len(Tokens):
              MI.ThrowSyntaxError("Expected ')'", next_token, GLOBALS)

            closing = Tokens[i]
            i += 1
            if closing.type != 'right_parenthesis':
              MI.ThrowSyntaxError("Expected ')'", closing, GLOBALS)

          if i >= len(Tokens):
            MI.ThrowSyntaxError("Expected ';' after BREAKPOINT", token, GLOBALS)

          end_token = Tokens[i]
          i += 1
          if end_token.type != 'semicolon':
            MI.ThrowSyntaxError("Expected ';' after BREAKPOINT", end_token, GLOBALS)

          MI.TriggerBreakpoint(token, GLOBALS, should_break or DEBUG)
          continue

        elif token.aux == keywords[13]:  # DEFINE
          if i >= len(Tokens):
            MI.ThrowSyntaxError("Expected identifier after DEFINE command", token, GLOBALS)

          name = Tokens[i]
          i+=1
          if name.type != "identifier":
            MI.ThrowSyntaxError("Expected identifier after DEFINE command", token, GLOBALS)
          elif i >= len(Tokens):
            MI.ThrowSyntaxError("Expected value after identifier", token, GLOBALS)
          
          value = Tokens[i]
          i+=1
          value, s = MI.Convert(value.value, '*', False, token.line, token.char_pos, GLOBALS)
          MI.SetVariable(GLOBALS, name.value, value, False, type(value).__name__.upper(), token.line, token.char_pos, token)
          continue

        elif token.aux == keywords[14]:  # READ
          if i >= len(Tokens):
            MI.ThrowSyntaxError("Expected '(' after READ", token, GLOBALS)

          left_paren = Tokens[i]
          i += 1
          if left_paren.type != "left_parenthesis":
            MI.ThrowSyntaxError("Expected '(' after READ", left_paren, GLOBALS)

          expr = []
          depth = 0
          while i < len(Tokens):
            t = Tokens[i]
            i += 1
            if t.type == "left_parenthesis":
              depth += 1
              expr.append(t)
            elif t.type == "right_parenthesis":
              if depth == 0:
                break
              depth -= 1
              expr.append(t)
            else:
              expr.append(t)

          if expr:
            try:
              prompt_val = MI.EvalExpr(expr, GLOBALS, GLOBALS["LINES"])
            except Exception as e:
              MI.ThrowRuntimeError(str(e), left_paren, GLOBALS)
            prompt, ok = MI.Convert(prompt_val, "STR", True, left_paren.line, left_paren.char_pos, GLOBALS, left_paren)
            if not ok:
              MI.ThrowTypeError("READ prompt must be a string", left_paren, GLOBALS)
          else:
            prompt = ""

          try:
            try:
              if prompt is not None:
                MI.sys.stdout.write(str(prompt))
                MI.sys.stdout.flush()
            except Exception:
              pass
            line = MI.sys.stdin.readline()
            if line is None:
              _ = ""
            else:
              _ = line.rstrip('\r\n')
          except Exception as e:
            MI.ThrowRuntimeError(f"Error reading input: {str(e)}", left_paren, GLOBALS)

          if i >= len(Tokens):
            MI.ThrowSyntaxError("Expected ';' after READ", left_paren, GLOBALS)
          sem_tok = Tokens[i]
          i += 1
          if sem_tok.type != "semicolon":
            MI.ThrowSyntaxError("Expected ';' after READ", sem_tok, GLOBALS)

          continue

        elif token.aux == keywords[18]:  # IMPORT
          if i >= len(Tokens):
            MI.ThrowSyntaxError("Expected '(' after IMPORT", token, GLOBALS)

          left_paren = Tokens[i]
          i += 1
          if left_paren.type != "left_parenthesis":
            MI.ThrowSyntaxError("Expected '(' after IMPORT", left_paren, GLOBALS)

          expr = []
          depth = 0
          while i < len(Tokens):
            t = Tokens[i]
            i += 1
            if t.type == "left_parenthesis":
              depth += 1
              expr.append(t)
            elif t.type == "right_parenthesis":
              if depth == 0:
                break
              depth -= 1
              expr.append(t)
            else:
              expr.append(t)

          if expr:
            try:
              modname_val = MI.EvalExpr(expr, GLOBALS, GLOBALS["LINES"])
            except Exception as e:
              MI.ThrowRuntimeError(str(e), left_paren, GLOBALS)
            modname, ok = MI.Convert(modname_val, "STR", True, left_paren.line, left_paren.char_pos, GLOBALS, left_paren)
            if not ok:
              MI.ThrowTypeError("IMPORT module name must be a string", left_paren, GLOBALS)
          else:
            MI.ThrowSyntaxError("Expected module name in IMPORT", left_paren, GLOBALS)

          # implement built-in MATH module
          if modname == "MATH":
            m = MI.math
            def _wrap_max(*a):
              if len(a) == 1 and isinstance(a[0], (list, tuple)):
                return max(a[0])
              return max(a)

            def _wrap_min(*a):
              if len(a) == 1 and isinstance(a[0], (list, tuple)):
                return min(a[0])
              return min(a)

            def _wrap_sqrt(x):
              return m.sqrt(x)

            def _wrap_log(x, base=None):
              return m.log(x) if base is None else m.log(x, base)

            def _wrap_neg(x):
              return -x
            
            def _wrap_inc(x):
              return x+1
            
            def _wrap_dec(x):
              return x-1

            math_attrs = {
              "MAX": _wrap_max,
              "MIN": _wrap_min,
              "SQRT": _wrap_sqrt,
              "ABS": abs,
              "POW": m.pow,
              "CEIL": m.ceil,
              "FLOOR": m.floor,
              "ROUND": round,
              "SIN": m.sin,
              "COS": m.cos,
              "TAN": m.tan,
              "LOG": _wrap_log,
              "EXP": m.exp,
              "NEG": _wrap_neg,
              "INC": _wrap_inc,
              "DEC": _wrap_dec
            }

            class _ModuleObj:
              def __init__(self, attrs):
                self.attributes = attrs

            # create variable directly to avoid strict type enforcement for module objects
            GLOBALS["VARIABLES"][modname] = MI.Variable(modname, _ModuleObj(math_attrs), False, "MODULE")
          elif modname == "RANDOM":
            r = MI.random
            rnd_attrs = {
              "RANDINT": r.randint,
              "RANDOM": r.random,
              "RANDFLOAT": r.uniform,
              "CHOICE": r.choice
            }
            class _ModuleObj:
              def __init__(self, attrs):
                self.attributes = attrs

            # create variable directly to avoid strict type enforcement for module objects
            GLOBALS["VARIABLES"][modname] = MI.Variable(modname, _ModuleObj(rnd_attrs), False, "MODULE")
          elif modname == "TIME":
            GLOBALS["VARIABLES"][modname] = MI.Variable(modname, MI.TimeModule(), False, "MODULE")
          else:
            base_dir = MI.os.path.dirname(GLOBALS.get("FILE", MI.os.getcwd())) if GLOBALS.get("FILE") else MI.os.getcwd()
            candidates = [modname, f"{modname}.mow", f"{modname.lower()}.mow", f"{modname.upper()}.mow"]
            found_path = None
            for c in candidates:
              p = c if MI.os.path.isabs(c) else MI.os.path.join(base_dir, c)
              if MI.os.path.exists(p):
                found_path = p
                break

            if not found_path:
              MI.ThrowRuntimeError(f"Module '{modname}' not found", left_paren, GLOBALS)

            try:
              with open(found_path, 'r', encoding='utf-8') as mf:
                module_src = mf.read()
            except Exception as e:
              MI.ThrowRuntimeError(f"Error reading module file: {str(e)}", left_paren, GLOBALS)

            module_lines = module_src.splitlines()
            module_globals = {
              "FILE": MI.os.path.abspath(found_path),
              "LINES": module_lines,
              "LABELS": {},
              "VARIABLES": {},
              "FUNCTIONS": {},
              "CLASSES": {},
              "FILE_PATHS": []
            }
            # tokenize and run module code in isolated globals
            try:
              module_tokens = Tokenize(module_src)
              module_tokens = MI.ClearWhitespace(module_tokens)

              old_globals = GLOBALS
              try:
                Run(module_tokens, custom_GLOBALS=module_globals)
              finally:
                # restore host globals
                GLOBALS = old_globals
            except Exception as e:
              MI.ThrowRuntimeError(f"Error executing module '{modname}': {str(e)}", left_paren, GLOBALS)

            # expose module members as attributes
            attrs = {}
            # functions: wrap to call within module_globals
            for fn_name, fn_obj in module_globals.get("FUNCTIONS", {}).items():
              def make_wrapper(n):
                def _w(*a):
                  try:
                    from MowUtils import CallFunction
                    return CallFunction(n, list(a), MI.Token("identifier", n, left_paren.line, left_paren.char_pos), module_globals)
                  except Exception as ee:
                    raise
                return _w
              attrs[fn_name] = make_wrapper(fn_name)

            # variables: expose values
            for vname, vobj in module_globals.get("VARIABLES", {}).items():
              try:
                attrs[vname] = vobj.value
              except Exception:
                attrs[vname] = None

            class _ModuleObjFromFile:
              def __init__(self, attrs):
                self.attributes = attrs

            GLOBALS["VARIABLES"][modname] = MI.Variable(modname, _ModuleObjFromFile(attrs), False, "MODULE")

          if i >= len(Tokens):
            MI.ThrowSyntaxError("Expected ';' after IMPORT", left_paren, GLOBALS)
          sem_tok = Tokens[i]
          i += 1
          if sem_tok.type != "semicolon":
            MI.ThrowSyntaxError("Expected ';' after IMPORT", sem_tok, GLOBALS)

          continue

        elif token.aux == keywords[19]:  # EVAL
          if i >= len(Tokens):
            MI.ThrowSyntaxError("Expected '(' after EVAL", token, GLOBALS)

          left_paren = Tokens[i]
          i += 1
          if left_paren.type != "left_parenthesis":
            MI.ThrowSyntaxError("Expected '(' after EVAL", left_paren, GLOBALS)

          expr = []
          depth = 0
          while i < len(Tokens):
            t = Tokens[i]
            i += 1
            if t.type == "left_parenthesis":
              depth += 1
              expr.append(t)
            elif t.type == "right_parenthesis":
              if depth == 0:
                  break
              depth -= 1
              expr.append(t)
            else:
              expr.append(t)

          if expr:
              try:
                code_val = MI.EvalExpr(expr, GLOBALS, GLOBALS["LINES"])
              except Exception as e:
                MI.ThrowRuntimeError(str(e), left_paren, GLOBALS)
              code_str, ok = MI.Convert(code_val, "STR", True, left_paren.line, left_paren.char_pos, GLOBALS, left_paren)
              if not ok:
                MI.ThrowTypeError("EVAL argument must be a string", left_paren, GLOBALS)
          else:
            MI.ThrowSyntaxError("Expected code string in EVAL", left_paren, GLOBALS)

          try:
            import math as _math
            result = eval(code_str, {"math": _math}, {})
          except Exception as e:
            MI.ThrowRuntimeError(f"EVAL error: {str(e)}", left_paren, GLOBALS)

          if i >= len(Tokens):
            MI.ThrowSyntaxError("Expected ';' after EVAL", left_paren, GLOBALS)
          sem_tok = Tokens[i]
          i += 1
          if sem_tok.type != "semicolon":
            MI.ThrowSyntaxError("Expected ';' after EVAL", sem_tok, GLOBALS)

          continue

        elif token.aux == keywords[20]:  # TRY
          # Find TRY block
          # Skip whitespace
          while i < len(Tokens) and Tokens[i].type == "whitespace":
            i += 1
          
          if i >= len(Tokens):
            MI.ThrowSyntaxError("Expected '{' after TRY", token, GLOBALS)
          
          left_brace = Tokens[i]
          i += 1
          if left_brace.type != "left_key":
            MI.ThrowSyntaxError("Expected '{' after TRY", left_brace, GLOBALS)
          
          # Collect TRY block body
          try_body = []
          brace_depth = 1
          while i < len(Tokens) and brace_depth > 0:
            t = Tokens[i]
            i += 1
            if t.type == "left_key":
              brace_depth += 1
              try_body.append(t)
            elif t.type == "right_key":
              brace_depth -= 1
              if brace_depth > 0:
                try_body.append(t)
            else:
              try_body.append(t)
          
          # Collect CATCH blocks (optional, can have multiple)
          catch_blocks = []
          while i < len(Tokens):
            # Skip whitespace
            while i < len(Tokens) and Tokens[i].type == "whitespace":
              i += 1
            
            if i >= len(Tokens):
              break
            
            next_tok = Tokens[i]
            if next_tok.type == "keyword" and next_tok.aux == keywords[21]:  # CATCH
              i += 1
              
              # Parse CATCH (ExceptionType varName) or CATCH (ExceptionType)
              if i >= len(Tokens):
                MI.ThrowSyntaxError("Expected '(' after CATCH", next_tok, GLOBALS)
              
              lp = Tokens[i]
              i += 1
              if lp.type != "left_parenthesis":
                MI.ThrowSyntaxError("Expected '(' after CATCH", lp, GLOBALS)
              
              exception_type = None
              var_name = None
              
              # Skip whitespace
              while i < len(Tokens) and Tokens[i].type == "whitespace":
                i += 1
              
              if i >= len(Tokens):
                MI.ThrowSyntaxError("Expected exception type in CATCH", lp, GLOBALS)
              
              # Get exception type
              exc_type_tok = Tokens[i]
              i += 1
              if exc_type_tok.type != "identifier":
                MI.ThrowSyntaxError("Expected exception type identifier in CATCH", exc_type_tok, GLOBALS)
              exception_type = exc_type_tok.aux
              
              # Skip whitespace
              while i < len(Tokens) and Tokens[i].type == "whitespace":
                i += 1
              
              if i >= len(Tokens):
                MI.ThrowSyntaxError("Expected ')' or variable name in CATCH", exc_type_tok, GLOBALS)
              
              # Check for variable name or closing paren
              next_tok2 = Tokens[i]
              if next_tok2.type == "identifier":
                var_name = next_tok2.aux
                i += 1
                
                # Skip whitespace
                while i < len(Tokens) and Tokens[i].type == "whitespace":
                  i += 1
              
              if i >= len(Tokens):
                MI.ThrowSyntaxError("Expected ')' after CATCH parameters", next_tok, GLOBALS)
              
              rp = Tokens[i]
              i += 1
              if rp.type != "right_parenthesis":
                MI.ThrowSyntaxError("Expected ')' after CATCH parameters", rp, GLOBALS)
              
              # Skip whitespace
              while i < len(Tokens) and Tokens[i].type == "whitespace":
                i += 1
              
              if i >= len(Tokens):
                MI.ThrowSyntaxError("Expected '{' after CATCH", rp, GLOBALS)
              
              lb2 = Tokens[i]
              i += 1
              if lb2.type != "left_key":
                MI.ThrowSyntaxError("Expected '{' after CATCH", lb2, GLOBALS)
              
              # Collect CATCH block body
              catch_body = []
              brace_depth = 1
              while i < len(Tokens) and brace_depth > 0:
                t = Tokens[i]
                i += 1
                if t.type == "left_key":
                  brace_depth += 1
                  catch_body.append(t)
                elif t.type == "right_key":
                  brace_depth -= 1
                  if brace_depth > 0:
                    catch_body.append(t)
                else:
                  catch_body.append(t)
              
              catch_blocks.append({
                "exception_type": exception_type,
                "var_name": var_name,
                "body": catch_body
              })
            else:
              break
          
          # Check for FINALLY block (optional)
          finally_body = None
          if i < len(Tokens):
            # Skip whitespace
            while i < len(Tokens) and Tokens[i].type == "whitespace":
              i += 1
            
            if i < len(Tokens):
              next_tok = Tokens[i]
              if next_tok.type == "keyword" and next_tok.aux == keywords[22]:  # FINALLY
                i += 1
                
                # Skip whitespace
                while i < len(Tokens) and Tokens[i].type == "whitespace":
                  i += 1
                
                if i >= len(Tokens):
                  MI.ThrowSyntaxError("Expected '{' after FINALLY", next_tok, GLOBALS)
                
                lb3 = Tokens[i]
                i += 1
                if lb3.type != "left_key":
                  MI.ThrowSyntaxError("Expected '{' after FINALLY", lb3, GLOBALS)
                
                # Collect FINALLY block body
                finally_body = []
                brace_depth = 1
                while i < len(Tokens) and brace_depth > 0:
                  t = Tokens[i]
                  i += 1
                  if t.type == "left_key":
                    brace_depth += 1
                    finally_body.append(t)
                  elif t.type == "right_key":
                    brace_depth -= 1
                    if brace_depth > 0:
                      finally_body.append(t)
                  else:
                    finally_body.append(t)
          
          # Execute TRY-CATCH-FINALLY
          caught_exception = None
          try:
            # Execute TRY block
            if try_body:
              try_body.append(MI.Token("EOF", None, token.line, token.char_pos))
              Run(try_body)
          except MI.MowException as mow_exc:
            caught_exception = mow_exc
            
            # Try to match with CATCH blocks
            matched = False
            for catch_block in catch_blocks:
              if catch_block["exception_type"] == mow_exc.exception_type or catch_block["exception_type"] == "Exception":
                matched = True
                
                # Set exception variable if specified
                if catch_block["var_name"]:
                  # Store exception message as string
                  MI.SetVariable(GLOBALS, catch_block["var_name"], mow_exc.message, False, "STR", token.line, token.char_pos, token)
                
                # Execute CATCH block
                if catch_block["body"]:
                  catch_block["body"].append(MI.Token("EOF", None, token.line, token.char_pos))
                  try:
                    Run(catch_block["body"])
                  except MI.MowException as nested_exc:
                    # Re-throw if exception occurs in CATCH
                    caught_exception = nested_exc
                    matched = False
                    break
                
                break
            
            if not matched:
                # No matching CATCH, will re-throw after FINALLY
                pass
          except KeyboardInterrupt:
            MI.ThrowKeyboardInterruptError("'CONTROL' + 'C' keys pressed, interrupting program...", token, GLOBALS)
          finally:
            # Always execute FINALLY block
            if finally_body:
              finally_body.append(MI.Token("EOF", None, token.line, token.char_pos))
              try:
                Run(finally_body)
              except Exception as finally_exc:
                # FINALLY exceptions override caught exceptions
                if isinstance(finally_exc, MI.MowException):
                  caught_exception = finally_exc
                else:
                  raise
          
          # Re-throw exception if not caught
          if caught_exception is not None:
            handled = False
            for catch_block in catch_blocks:
              if catch_block["exception_type"] == caught_exception.exception_type or catch_block["exception_type"] == "Exception":
                handled = True
                break
            
            if not handled:
              raise caught_exception
          
          continue

        elif token.aux == keywords[23]:  # THROW
          # Parse THROW ExceptionType("message")
          if i >= len(Tokens):
            MI.ThrowSyntaxError("Expected exception type after THROW", token, GLOBALS)
          
          # Skip whitespace
          while i < len(Tokens) and Tokens[i].type == "whitespace":
            i += 1
          
          if i >= len(Tokens):
            MI.ThrowSyntaxError("Expected exception type after THROW", token, GLOBALS)
          
          exc_type_tok = Tokens[i]
          i += 1
          if exc_type_tok.type != "identifier":
            MI.ThrowSyntaxError("Expected exception type identifier after THROW", exc_type_tok, GLOBALS)
          
          exception_type = exc_type_tok.aux
          
          # Parse message
          if i >= len(Tokens):
            MI.ThrowSyntaxError("Expected '(' after exception type", exc_type_tok, GLOBALS)
          
          lp = Tokens[i]
          i += 1
          if lp.type != "left_parenthesis":
            MI.ThrowSyntaxError("Expected '(' after exception type", lp, GLOBALS)
          
          # Collect message expression
          msg_expr = []
          depth = 0
          while i < len(Tokens):
            t = Tokens[i]
            i += 1
            if t.type == "left_parenthesis":
              depth += 1
              msg_expr.append(t)
            elif t.type == "right_parenthesis":
              if depth == 0:
                break
              depth -= 1
              msg_expr.append(t)
            else:
              msg_expr.append(t)
          
          # Evaluate message
          message = ""
          if msg_expr:
            try:
              msg_val = MI.EvalExpr(msg_expr, GLOBALS, GLOBALS["LINES"])
              message, ok = MI.Convert(msg_val, "STR", True, lp.line, lp.char_pos, GLOBALS, lp)
              if not ok:
                MI.ThrowTypeError("THROW message must be convertible to string", lp, GLOBALS)
            except Exception as e:
              MI.ThrowRuntimeError(f"Error evaluating THROW message: {str(e)}", lp, GLOBALS)
          
          # Expect semicolon
          if i >= len(Tokens):
            MI.ThrowSyntaxError("Expected ';' after THROW", exc_type_tok, GLOBALS)
          
          sem = Tokens[i]
          i += 1
          if sem.type != "semicolon":
            MI.ThrowSyntaxError("Expected ';' after THROW", sem, GLOBALS)
          
          # Throw the exception
          raise MI.MowException(exception_type, message, token)
          continue

      elif token.type == "const":
        MAKE_CONST = True
        continue
      
      elif token.type == "data_type":
        VAR_TYPE = token.aux
        continue

      elif token.type == "identifier":
        if i >= len(Tokens):
            break

        next_token = Tokens[i]
        if next_token.type == "left_bracket":
          bracket_depth = 1
          bracket_end = i + 1
          while bracket_end < len(Tokens) and bracket_depth > 0:
            if Tokens[bracket_end].type == "left_bracket":
              bracket_depth += 1
            elif Tokens[bracket_end].type == "right_bracket":
              bracket_depth -= 1
            bracket_end += 1
          
          if bracket_depth == 0:
            index_tokens = Tokens[i + 1:bracket_end - 1]
            i = bracket_end
            if i < len(Tokens) and Tokens[i].type == "assignment_operator":
              i += 1
              expr: list[MI.Token] = []
              while i < len(Tokens):
                next_token2 = Tokens[i]
                i += 1
                if next_token2.type == "semicolon":
                  index_value = MI.EvalExpr(index_tokens, GLOBALS, GLOBALS["LINES"]) if index_tokens else None
                  rhs_value = MI.EvalExpr(expr, GLOBALS, GLOBALS["LINES"]) if expr else None
                  if token.aux in GLOBALS["VARIABLES"]:
                    container = GLOBALS["VARIABLES"][token.aux].value
                    try:
                      if isinstance(container, list):
                        container[int(index_value)] = rhs_value
                      elif isinstance(container, dict):
                        key = str(index_value) if not isinstance(index_value, str) else index_value
                        container[key] = rhs_value
                      else:
                        MI.ThrowTypeError(f"Cannot index type {type(container).__name__}", token, GLOBALS)
                    except (IndexError, KeyError) as e:
                      MI.ThrowRuntimeError(f"Index/Key error: {str(e)}", token, GLOBALS)
                    except Exception as e:
                      MI.ThrowRuntimeError(f"Error during indexing assignment: {str(e)}", token, GLOBALS)
                  else:
                    MI.ThrowNameError(f"Variable '{token.aux}' not defined", token, GLOBALS)
                  
                  break
                
                expr.append(next_token2)
              
              VAR_TYPE = "VOID"
              MAKE_CONST = False
              continue
            else:
              continue
          else:
            MI.ThrowSyntaxError("Unmatched left bracket", next_token, GLOBALS)
        
        elif next_token.type == "assignment_operator":
          i += 1
          expr: list[MI.Token] = []
          val: any = None
          while i < len(Tokens):
            if i >= len(Tokens):
              break

            next_token2 = Tokens[i]
            if next_token2.type == "semicolon":
              is_function_call = False
              func_name_token = None
              for idx, tok in enumerate(expr):
                if (tok.type == "identifier" and
                  (idx == 0 or expr[idx - 1].type != "dot") and
                  tok.aux in GLOBALS["FUNCTIONS"]):
                  for j in range(idx + 1, len(expr)):
                    next_tok = expr[j]
                    if next_tok.type == "whitespace":
                      continue
                    elif next_tok.type == "left_parenthesis":
                      is_function_call = True
                      func_name_token = tok
                      break
                    else:
                      break
                  if is_function_call:
                    break

              if is_function_call and func_name_token:
                func = GLOBALS["FUNCTIONS"][func_name_token.aux]
                args_exprs = []
                current_expr = []
                depth = 0
                in_args = False
                found_opening_paren = False
                for idx, tok in enumerate(expr):
                  if tok.type == "left_parenthesis" and not found_opening_paren:
                    found_opening_paren = True
                    in_args = True
                    continue
                  
                  if not found_opening_paren:
                    continue
                      
                  if tok.type == "right_parenthesis" and depth == 0 and in_args:
                    if current_expr:
                      args_exprs.append(current_expr)
                    break
                  elif tok.type == "comma" and depth == 0 and in_args:
                    if current_expr:
                      args_exprs.append(current_expr)
                      current_expr = []
                  else:
                    if tok.type in ("left_parenthesis", "left_bracket", "left_key"):
                      depth += 1
                    elif tok.type in ("right_parenthesis", "right_bracket", "right_key"):
                      depth -= 1
                    
                    if in_args and tok.type != "whitespace":
                      current_expr.append(tok)

                args_values = []
                for ae in args_exprs:
                  if not ae:
                    args_values.append(None)
                  else:
                    args_values.append(MI.EvalExpr(ae, GLOBALS, GLOBALS["LINES"]))

                old_globals_vars = GLOBALS["VARIABLES"]
                GLOBALS["VARIABLES"] = {}
                old_in_func = GLOBALS.get("_in_function", False)
                retval = None
                try:
                  for idx, p in enumerate(func.parameters):
                    pname = p.name
                    ptype = p.type or "*"
                    if idx < len(args_values) and args_values[idx] is not None:
                      aval = args_values[idx]
                    else:
                      if hasattr(p, "default") and not isinstance(p.default, type(MI.NotNull())):
                        aval = p.default
                      else:
                        MI.ThrowRuntimeError(f"Missing argument for parameter '{pname}'", func_name_token, GLOBALS)

                    MI.SetVariable(GLOBALS, pname, aval, False, ptype, func_name_token.line, func_name_token.char_pos, func_name_token)

                  body_tokens = func.body.copy()
                  body_tokens.append(MI.Token("EOF", None, func_name_token.line, func_name_token.char_pos))
                  current_var_type = VAR_TYPE
                  current_make_const = MAKE_CONST
                  old_depth = DEPTH
                  GLOBALS["_in_function"] = True
                  exception_to_raise = None
                  try:
                    VAR_TYPE = "VOID"
                    MAKE_CONST = False
                    Run(body_tokens)
                  except ReturnException as rexc:
                    retval = rexc.value
                  except MI.MowException as mow_exc:
                    # Store exception to re-raise after cleanup
                    exception_to_raise = mow_exc
                  except KeyboardInterrupt:
                    MI.ThrowKeyboardInterruptError("'CONTROL' + 'C' keys pressed, interrupting program...", CURRENT_TOKEN, GLOBALS)
                  finally:
                    # Only check return type if no exception occurred
                    if exception_to_raise is None:
                      tret = type(retval).__name__.upper() if type(retval).__name__.upper() != "NONETYPE" else "VOID"
                      tretf = func.type.upper()
                      if tret != tretf:
                        MI.ThrowTypeError(f"Cannot return {type(retval).__name__.upper()} through {func.type.upper()} function", CURRENT_TOKEN, GLOBALS)

                    VAR_TYPE = current_var_type
                    MAKE_CONST = current_make_const
                    DEPTH = old_depth
                  
                  # Re-raise exception after cleanup
                  if exception_to_raise is not None:
                    raise exception_to_raise
                finally:
                  GLOBALS["VARIABLES"] = old_globals_vars
                  GLOBALS["_in_function"] = old_in_func

                if retval is not None:
                  converted_val, success = MI.Convert(retval, VAR_TYPE, True, token.line, token.char_pos, GLOBALS, func_name_token)
                  if success:
                    val = converted_val
                  else:
                    MI.ThrowTypeError(f"Cannot convert function return value to {VAR_TYPE}", func_name_token, GLOBALS)
                else:
                  val = None
                    
                MI.SetVariable(GLOBALS, token.aux, val, MAKE_CONST, VAR_TYPE, token.line, token.char_pos, func_name_token)
              else:
                try:
                  val = MI.EvalExpr(expr, GLOBALS, GLOBALS["LINES"])
                except (MI.MowException, RecursionError):
                  raise
                except Exception as e:
                  val, s = MI.Convert("".join([str(t.aux) for t in expr]), VAR_TYPE, False, token.line, token.char_pos, GLOBALS, expr[0] if expr else token)
                  if not s:
                    MI.ThrowRuntimeError(f"Error evaluating expression: {str(e)}", expr[0] if expr else token, GLOBALS)
                  
                MI.SetVariable(GLOBALS, token.aux, val, MAKE_CONST, VAR_TYPE, token.line, token.char_pos, expr[0] if expr else token)
              
              break

            expr.append(next_token2)
            i += 1
          
          VAR_TYPE = "VOID"
          MAKE_CONST = False
          continue

        if next_token.type == "left_parenthesis":
          func_name = token.aux
          func = GLOBALS["FUNCTIONS"].get(func_name)
          if func is None:
            MI.ThrowNameError(f"Function '{func_name}' not defined", token, GLOBALS)

          i += 1  # Skip the call's opening parenthesis before parsing arguments.
          args_exprs = []
          expr = []
          depth = 0
          while i < len(Tokens):
            t = Tokens[i]
            i += 1
            
            # Track nesting depth for brackets/parentheses
            if t.type in ("left_parenthesis", "left_bracket", "left_key"):
              depth += 1
              expr.append(t)
            elif t.type in ("right_parenthesis", "right_bracket", "right_key"):
              if depth > 0:
                depth -= 1
                expr.append(t)
              elif t.type == "right_parenthesis":
                # This is the closing paren of the function call
                if expr:
                  args_exprs.append(expr)
                break
            elif t.type == "comma" and depth == 0:
              # Comma at depth 0 means argument separator
              args_exprs.append(expr)
              expr = []
            elif t.type != "whitespace":
              expr.append(t)

          args_values = []
          for ae in args_exprs:
            if not ae:
              args_values.append(None)
            else:
              args_values.append(MI.EvalExpr(ae, GLOBALS, GLOBALS["LINES"]))

          old_globals_vars = MI.deepcopy(GLOBALS["VARIABLES"])
          GLOBALS["VARIABLES"] = {}
          old_in_func = GLOBALS.get("_in_function", False)
          retval = None
          try:
            for idx, p in enumerate(func.parameters):
              pname = p.name
              ptype = p.type or "*"
              if idx < len(args_values) and args_values[idx] is not None:
                aval = args_values[idx]
              else:
                if hasattr(p, "default") and not isinstance(p.default, type(MI.NotNull())):
                  aval = p.default
                else:
                  MI.ThrowRuntimeError(f"Missing argument for parameter '{pname}'", token, GLOBALS)

              MI.SetVariable(GLOBALS, pname, aval, False, ptype, token.line, token.char_pos, token)

            body_tokens = func.body.copy()
            body_tokens.append(MI.Token("EOF", None, token.line, token.char_pos))
            current_var_type = VAR_TYPE
            current_make_const = MAKE_CONST
            old_depth = DEPTH
            GLOBALS["_in_function"] = True
            exception_to_raise = None
            try:
              VAR_TYPE = "VOID"
              MAKE_CONST = False
              Run(body_tokens)
            except ReturnException as rexc:
              retval = rexc.value
            except MI.MowException as mow_exc:
              exception_to_raise = mow_exc
            finally:
              VAR_TYPE = current_var_type
              MAKE_CONST = current_make_const
              DEPTH = old_depth
            
            if exception_to_raise is not None:
              raise exception_to_raise
          finally:
            GLOBALS["VARIABLES"] = old_globals_vars
            GLOBALS["_in_function"] = old_in_func

          if VAR_TYPE != "VOID":
            if retval is not None:
              converted_val, success = MI.Convert(retval, VAR_TYPE, True, token.line, token.char_pos, GLOBALS, token)
              if success:
                MI.SetVariable(GLOBALS, token.aux, converted_val, MAKE_CONST, VAR_TYPE, token.line, token.char_pos, token)
              else:
                MI.ThrowTypeError(f"Cannot convert function return value to {VAR_TYPE}", token, GLOBALS)
            else:
              MI.SetVariable(GLOBALS, token.aux, None, MAKE_CONST, VAR_TYPE, token.line, token.char_pos, token)
          else:
            retval = None

          if i >= len(Tokens):
            MI.ThrowSyntaxError("Expected ';' after function call", token, GLOBALS)
          sem_tok = Tokens[i]
          i += 1
          if sem_tok.type != "semicolon":
            MI.ThrowSyntaxError("Expected ';' after function call", sem_tok, GLOBALS)

          VAR_TYPE = "VOID"
          MAKE_CONST = False
          continue

        elif token.aux in GLOBALS["CLASSES"]:
          class_name = token.aux
          class_def = GLOBALS["CLASSES"][class_name]
          if i >= len(Tokens):
            MI.ThrowSyntaxError("Expected identifier for instance name", token, GLOBALS)
          
          next_token = Tokens[i]
          i += 1
          instance_name_token = next_token
          if instance_name_token.type != "identifier":
            MI.ThrowSyntaxError("Instance name must be an identifier", instance_name_token, GLOBALS)
          
          instance_name = instance_name_token.aux
          if i >= len(Tokens):
            MI.ThrowSyntaxError("Expected ';' after instance declaration", instance_name_token, GLOBALS)
          
          if Tokens[i].type != "semicolon":
            MI.ThrowSyntaxError("Expected ';' after instance declaration", Tokens[i], GLOBALS)
          
          semicolon_token = Tokens[i]
          i += 1
          instance = MI.Instance(class_def, instance_name)
          GLOBALS["VARIABLES"][instance_name] = MI.Variable(instance_name, instance, False, f"INSTANCE_OF_{class_name}")
          continue

        elif token.type == "identifier" and token.aux in GLOBALS["VARIABLES"]:
          var = GLOBALS["VARIABLES"][token.aux]
          if i >= len(Tokens):
            break

          next_token = Tokens[i]
          i += 1
          if next_token.type == "dot":
            if i >= len(Tokens):
              MI.ThrowSyntaxError("Expected member name after '.'", next_token, GLOBALS)
            
            member_token = Tokens[i]
            i += 1
            if member_token.type != "identifier":
              MI.ThrowSyntaxError("Member name must be an identifier", member_token, GLOBALS)
            
            member_name = member_token.aux
            if i >= len(Tokens):
              MI.ThrowSyntaxError("Expected '(' for method call or ';' for property access", member_token, GLOBALS)
            
            next_member_token = Tokens[i]
            if next_member_token.type == "left_parenthesis":
              if hasattr(var.value, 'class_def') and member_name in var.value.class_def.methods:
                method = var.value.class_def.methods[member_name]
                call_start = Tokens[i]
                i += 1
                args_exprs = []
                expr = []
                depth = 0
                while i < len(Tokens):
                  t = Tokens[i]
                  i += 1
                  if t.type == "right_parenthesis" and t.depth == call_start.depth:
                    if expr:
                      args_exprs.append(expr)
                    break
                  elif t.type == "comma" and t.depth == call_start.depth:
                    args_exprs.append(expr)
                    expr = []
                  elif t.type != "whitespace":
                    expr.append(t)
                
                args_values = []
                for ae in args_exprs:
                  if not ae:
                    args_values.append(None)
                  else:
                    args_values.append(MI.EvalExpr(ae, GLOBALS, GLOBALS["LINES"]))
                
                old_vars = GLOBALS["VARIABLES"].copy()
                old_globals_vars = GLOBALS["VARIABLES"]
                GLOBALS["VARIABLES"] = {}
                old_in_func = GLOBALS.get("_in_function", False)
                retval = None
                try:
                  class_type = f"INSTANCE_OF_{var.value.class_def.name}"
                  MI.SetVariable(GLOBALS, "this", var.value, True, class_type, token.line, token.char_pos, token)
                  for idx, p in enumerate(method.parameters):
                    pname = p.name
                    ptype = p.type or "*"
                    
                    if idx < len(args_values) and args_values[idx] is not None:
                      aval = args_values[idx]
                    else:
                      if hasattr(p, "default") and not isinstance(p.default, type(MI.NotNull())):
                        aval = p.default
                      else:
                        MI.ThrowRuntimeError(f"Missing argument for parameter '{pname}'", token, GLOBALS)
                    
                    MI.SetVariable(GLOBALS, pname, aval, False, ptype, token.line, token.char_pos, token)
                  
                  body_tokens = method.body.copy()
                  body_tokens.append(MI.Token("EOF", None, token.line, token.char_pos))
                  current_var_type = VAR_TYPE
                  current_make_const = MAKE_CONST
                  old_depth = DEPTH
                  GLOBALS["_in_function"] = True
                  exception_to_raise = None
                  try:
                    VAR_TYPE = "VOID"
                    MAKE_CONST = False
                    Run(body_tokens)
                  except ReturnException as rexc:
                    retval = rexc.value
                  except MI.MowException as mow_exc:
                    exception_to_raise = mow_exc
                  finally:
                    VAR_TYPE = current_var_type
                    MAKE_CONST = current_make_const
                  
                  if exception_to_raise is not None:
                    raise exception_to_raise
                    DEPTH = old_depth
                finally:
                  GLOBALS["VARIABLES"] = old_globals_vars
                  GLOBALS["_in_function"] = old_in_func
                
                if VAR_TYPE != "VOID":
                  if retval is not None:
                    converted_val, success = MI.Convert(retval, VAR_TYPE, True, token.line, token.char_pos, GLOBALS, token)
                    if success:
                      MI.SetVariable(GLOBALS, token.aux, converted_val, MAKE_CONST, VAR_TYPE, token.line, token.char_pos, token)
                    else:
                      MI.ThrowTypeError(f"Cannot convert method return value to {VAR_TYPE}", token, GLOBALS)
                  else:
                    MI.SetVariable(GLOBALS, token.aux, None, MAKE_CONST, VAR_TYPE, token.line, token.char_pos, token)
                else:
                  retval = None
                
                if i >= len(Tokens):
                  MI.ThrowSyntaxError("Expected ';' after method call", token, GLOBALS)
                
                sem_tok = Tokens[i]
                i += 1
                if sem_tok.type != "semicolon":
                  MI.ThrowSyntaxError("Expected ';' after method call", sem_tok, GLOBALS)
                
                VAR_TYPE = "VOID"
                MAKE_CONST = False
                continue
              
              else:
                # Try built-in methods for native types (LIST, STR, DICT, etc.)
                # Build expression: var.method(args)
                # next_member_token is the '(' and i is pointing to it
                left_paren = next_member_token
                expr_for_builtin = [token, MI.Token("dot", ".", member_token.line, member_token.char_pos), member_token, left_paren]
                i += 1  # Move past the '('
                
                # Collect all tokens until matching right paren (relative to left_paren.depth)
                target_depth = left_paren.depth
                while i < len(Tokens):
                  t = Tokens[i]
                  i += 1
                  expr_for_builtin.append(t)
                  if t.type == "right_parenthesis" and t.depth == target_depth:
                    break
                
                # Evaluate the expression (EvalExpr will handle built-in methods)
                try:
                  result = MI.EvalExpr(expr_for_builtin, GLOBALS, GLOBALS["LINES"])
                  if VAR_TYPE != "VOID":
                    MI.SetVariable(GLOBALS, token.aux, result, MAKE_CONST, VAR_TYPE, token.line, token.char_pos, token)
                except Exception as e:
                  MI.ThrowNameError(f"Method '{member_name}' not found or error calling it: {str(e)}", member_token, GLOBALS)
                
                if i >= len(Tokens):
                  MI.ThrowSyntaxError("Expected ';' after method call", member_token, GLOBALS)
                
                sem_tok = Tokens[i]
                i += 1
                if sem_tok.type != "semicolon":
                  MI.ThrowSyntaxError("Expected ';' after method call", sem_tok, GLOBALS)
                
                VAR_TYPE = "VOID"
                MAKE_CONST = False
                continue
            
            elif next_member_token.type == "assignment_operator":
              i += 1
              if hasattr(var.value, 'attributes') and member_name in var.value.attributes:
                expr = []
                while i < len(Tokens):
                  if i >= len(Tokens):
                    break
                  
                  next_token2 = Tokens[i]
                  if next_token2.type == "semicolon":
                    val = MI.EvalExpr(expr, GLOBALS, GLOBALS["LINES"])
                    prop_info = var.value.class_def.properties.get(member_name)
                    if prop_info:
                      prop_type, _ = prop_info
                      val, success = MI.Convert(val, prop_type, True, token.line, token.char_pos, GLOBALS, token)
                    var.value.attributes[member_name] = val
                    break
                  expr.append(next_token2)
                  i += 1
                
                i += 1
                continue
              else:
                MI.ThrowNameError(f"Property '{member_name}' not found in instance", member_token, GLOBALS)
            
            else:
              if hasattr(var.value, 'attributes') and member_name in var.value.attributes:
                prop_value = var.value.attributes[member_name]
                if VAR_TYPE != "VOID":
                  MI.SetVariable(GLOBALS, token.aux, prop_value, MAKE_CONST, VAR_TYPE, token.line, token.char_pos, token)
                  VAR_TYPE = "VOID"
                  MAKE_CONST = False
                continue
              else:
                MI.ThrowNameError(f"Property '{member_name}' not found in instance", member_token, GLOBALS)
          
          elif next_token.type == "left_bracket":
            bracket_depth = 1
            bracket_end = i
            while bracket_end < len(Tokens) and bracket_depth > 0:
              if Tokens[bracket_end].type == "left_bracket":
                bracket_depth += 1
              elif Tokens[bracket_end].type == "right_bracket":
                bracket_depth -= 1
              bracket_end += 1
            
            if bracket_depth == 0:
              index_tokens = Tokens[i:bracket_end - 1]
              i = bracket_end
              if i < len(Tokens) and Tokens[i].type == "assignment_operator":
                i += 1
                expr: list[MI.Token] = []
                while i < len(Tokens):
                  next_token2 = Tokens[i]
                  i += 1
                  if next_token2.type == "semicolon":
                    index_value = MI.EvalExpr(index_tokens, GLOBALS, GLOBALS["LINES"]) if index_tokens else None
                    rhs_value = MI.EvalExpr(expr, GLOBALS, GLOBALS["LINES"]) if expr else None
                    container = GLOBALS["VARIABLES"][token.aux].value
                    try:
                      if isinstance(container, list):
                        container[int(index_value)] = rhs_value
                      elif isinstance(container, dict):
                        key = str(index_value) if not isinstance(index_value, str) else index_value
                        container[key] = rhs_value
                      else:
                        MI.ThrowTypeError(f"Cannot index type {type(container).__name__}", token, GLOBALS)
                    except (IndexError, KeyError) as e:
                      MI.ThrowRuntimeError(f"Index/Key error: {str(e)}", token, GLOBALS)
                    except Exception as e:
                      MI.ThrowRuntimeError(f"Error during indexing assignment: {str(e)}", token, GLOBALS)
                    
                    break
                  
                  expr.append(next_token2)
                
                VAR_TYPE = "VOID"
                MAKE_CONST = False
                continue
              else:
                continue
            else:
              MI.ThrowSyntaxError("Unmatched left bracket", next_token, GLOBALS)
          
          elif next_token.type == "assignment_operator":
            expr: list[MI.Token] = []
            val: any = None
            while i < len(Tokens):
              if i >= len(Tokens):
                break

              next_token2 = Tokens[i]
              if next_token2.type == "semicolon":
                is_function_call = False
                func_name_token = None
                for idx, tok in enumerate(expr):
                  if (tok.type == "identifier" and
                    (idx == 0 or expr[idx - 1].type != "dot") and
                    tok.aux in GLOBALS["FUNCTIONS"]):
                    for j in range(idx + 1, len(expr)):
                      next_tok = expr[j]
                      if next_tok.type == "whitespace":
                        continue
                      elif next_tok.type == "left_parenthesis":
                        is_function_call = True
                        func_name_token = tok
                        break
                      else:
                        break
                    if is_function_call:
                      break

                if is_function_call and func_name_token:
                  func = GLOBALS["FUNCTIONS"][func_name_token.aux]
                  args_exprs = []
                  current_expr = []
                  depth = 0
                  in_args = False
                  found_opening_paren = False
                  for idx, tok in enumerate(expr):
                    if tok.type == "left_parenthesis" and not found_opening_paren:
                      found_opening_paren = True
                      in_args = True
                      continue
                    
                    if not found_opening_paren:
                      continue
                        
                    if tok.type == "right_parenthesis" and depth == 0 and in_args:
                      if current_expr:
                        args_exprs.append(current_expr)
                      break
                    elif tok.type == "comma" and depth == 0 and in_args:
                      if current_expr:
                        args_exprs.append(current_expr)
                        current_expr = []
                    else:
                      if tok.type == "left_parenthesis":
                        depth += 1
                      elif tok.type == "right_parenthesis":
                        depth -= 1
                      
                      if in_args and tok.type != "whitespace":
                        current_expr.append(tok)

                  args_values = []
                  for ae in args_exprs:
                    if not ae:
                      args_values.append(None)
                    else:
                      args_values.append(MI.EvalExpr(ae, GLOBALS, GLOBALS["LINES"]))

                  old_vars = GLOBALS["VARIABLES"].copy()
                  old_globals_vars = GLOBALS["VARIABLES"]
                  GLOBALS["VARIABLES"] = {}
                  old_in_func = GLOBALS.get("_in_function", False)
                  retval = None
                  try:
                    for idx, p in enumerate(func.parameters):
                      pname = p.name
                      ptype = p.type or "*"
                      if idx < len(args_values) and args_values[idx] is not None:
                        aval = args_values[idx]
                      else:
                        if hasattr(p, "default") and not isinstance(p.default, type(MI.NotNull())):
                          aval = p.default
                        else:
                          MI.ThrowRuntimeError(f"Missing argument for parameter '{pname}'", func_name_token, GLOBALS)

                      MI.SetVariable(GLOBALS, pname, aval, False, ptype, func_name_token.line, func_name_token.char_pos, func_name_token)

                    body_tokens = func.body.copy()
                    body_tokens.append(MI.Token("EOF", None, func_name_token.line, func_name_token.char_pos))
                    current_var_type = VAR_TYPE
                    current_make_const = MAKE_CONST
                    old_depth = DEPTH
                    GLOBALS["_in_function"] = True
                    exception_to_raise = None
                    try:
                      VAR_TYPE = "VOID"
                      MAKE_CONST = False
                      Run(body_tokens)
                    except ReturnException as rexc:
                      retval = rexc.value
                    except MI.MowException as mow_exc:
                      exception_to_raise = mow_exc
                    except KeyboardInterrupt:
                      MI.ThrowKeyboardInterruptError("'CONTROL' + 'C' keys pressed, interrupting program...", CURRENT_TOKEN, GLOBALS)
                    finally:
                      if exception_to_raise is None:
                        tret = type(retval).__name__.upper() if type(retval).__name__.upper() != "NONETYPE" else "VOID"
                        tretf = func.type.upper()
                        if tret != tretf:
                          MI.ThrowTypeError(f"Cannot return {type(retval).__name__.upper()} through {func.type.upper()} function", CURRENT_TOKEN, GLOBALS)

                      VAR_TYPE = current_var_type
                      MAKE_CONST = current_make_const
                      DEPTH = old_depth
                    
                    if exception_to_raise is not None:
                      raise exception_to_raise
                  finally:
                    GLOBALS["VARIABLES"] = old_globals_vars
                    GLOBALS["_in_function"] = old_in_func

                  if retval is not None:
                    converted_val, success = MI.Convert(retval, VAR_TYPE, True, token.line, token.char_pos, GLOBALS, func_name_token)
                    if success:
                      val = converted_val
                    else:
                      MI.ThrowTypeError(f"Cannot convert function return value to {VAR_TYPE}", func_name_token, GLOBALS)
                  else:
                    val = None
                      
                  MI.SetVariable(GLOBALS, token.aux, val, MAKE_CONST, VAR_TYPE, token.line, token.char_pos, func_name_token)
                else:
                  try:
                    val = MI.EvalExpr(expr, GLOBALS, GLOBALS["LINES"])
                  except (MI.MowException, RecursionError):
                    raise
                  except Exception as e:
                    val, s = MI.Convert("".join([str(t.aux) for t in expr]), VAR_TYPE, False, token.line, token.char_pos, GLOBALS, expr[0] if expr else token)
                    if not s:
                      MI.ThrowRuntimeError(f"Error evaluating expression: {str(e)}", expr[0] if expr else token, GLOBALS)
                  
                  MI.SetVariable(GLOBALS, token.aux, val, MAKE_CONST, VAR_TYPE, token.line, token.char_pos, expr[0] if expr else token)
                
                break

              expr.append(next_token2)
              i += 1
            
            VAR_TYPE = "VOID"
            MAKE_CONST = False
            continue
          
          else:
            MI.GetVariable(GLOBALS, token.aux, token)
            continue
    
    except (MI.BreakException, MI.ContinueException) as control_exc:
      if not is_top_level:
        raise
      keyword = "BREAK" if isinstance(control_exc, MI.BreakException) else "CONTINUE"
      MI.ThrowSyntaxError(f"{keyword} outside loop", control_exc.args[0], GLOBALS)
    except RecursionError:
      if not is_top_level:
        raise
      MI.ThrowRuntimeError("Maximum recursion depth exceeded", CURRENT_TOKEN, GLOBALS)
    except MI.GotoException as goto_exc:
      # Only catch GOTO if we're at top level (where labels were registered)
      if is_top_level:
        i = goto_exc.target_position
        continue
      else:
        # Not at top level, re-raise to propagate to top
        raise


def ConsoleMode():
  global LINES
  GLOBALS["FILE"] = __file__
  GLOBALS["FILE_PATHS"] = [__file__]
  now = MI.datetime.now().strftime("%Y-%m-%d %H:%M:%S")
  platform = MI.sys.platform
  plat = "Unknown"
  plats = {"win": "Windows", "cygwin": "Windows", "msys": "Windows", "darwin": "MacOS", "linux": "Linux", "os": "OS", "riscos": "RiscOS", "atheos": "AtheOS", "freebsd": "FreeBSD", "openbsd": "OpenBSD", "aix": "AIX"}

  for k in plats.keys():
    if platform.startswith(k):
      plat = plats[k]
      break

  print(f"MowLang v{LanguageInfo.VERSION} (BUILD {LanguageInfo.BUILD}) ({now}) [platform: {plat} || sys: {platform} || type: {MI.os.name}]")
  while True:
    line = ' '
    try:
      line = input("> ")
      path = line.strip()
      if len(path) >= 2 and path[0] in ('"', "'") and path[-1] == path[0]:
        path = path[1:-1]
      if path and (MI.os.path.isfile(path) or path.lower().endswith(".mow")):
        file_path = MI.os.path.abspath(path)
        if not MI.os.path.isfile(file_path):
          print(f"File not found: {path}")
          continue
        try:
          source = OpenFile(file_path)
        except (OSError, UnicodeError) as error:
          print(f"Could not open file '{path}': {error}")
          GLOBALS["FILE"] = __file__
          continue
        LINES = source.splitlines()
        GLOBALS["LINES"] = LINES
        GLOBALS.pop("MAIN_TOKENS", None)
        GLOBALS["LABELS"] = {}
        Tokens = MI.ClearWhitespace(Tokenize(source))
        Run(Tokens)
        GLOBALS["FILE"] = __file__
        GLOBALS.pop("MAIN_TOKENS", None)
        GLOBALS["LABELS"] = {}
        continue
      GLOBALS["LINES"] = [line]
      GLOBALS.pop("MAIN_TOKENS", None)
      GLOBALS["LABELS"] = {}
      Tokens = Tokenize(line)
      Tokens = MI.ClearWhitespace(Tokens)
      Run(Tokens)
    except KeyboardInterrupt:
      t = MI.Token("empty", ' ', 1, 1, 0, ' ')
      GLOBALS["LINES"] = [line]
      MI.ThrowKeyboardInterruptError("Keyboard forced interruption.", t, {"FILE": __file__, "LINES": [line]})
    except EOFError:
      return


def Main():
  global LINES, CURRENT_TOKEN, GLOBALS
  DefineDefaultVariables()
  try:
    if len(GLOBALS["FILE_PATHS"]) < 1:
      ConsoleMode()
      return
    for FILE in GLOBALS["FILE_PATHS"]:
      FILE = MI.os.path.abspath(FILE)
      FILE = OpenFile(FILE)
      LINES = FILE.splitlines()
      GLOBALS["LINES"] = LINES
      Tokens = Tokenize(FILE)
      Tokens = MI.ClearWhitespace(Tokens)
      
      Run(Tokens)
                  
  except MI.MowException as mow_exc:
    MI.MowLangException(mow_exc.exception_type, mow_exc.message, mow_exc.token or CURRENT_TOKEN, GLOBALS["FILE"], GLOBALS["LINES"])
  except KeyboardInterrupt:
    token = CURRENT_TOKEN or MI.Token("empty", " ", 1, 1, 0, " ")
    lines = GLOBALS["LINES"] or [" "]
    MI.MowLangException("KeyboardInterruptError", "Keyboard forced interruption.", token, GLOBALS["FILE"], lines)


if __name__ == "__main__":
  Main()
