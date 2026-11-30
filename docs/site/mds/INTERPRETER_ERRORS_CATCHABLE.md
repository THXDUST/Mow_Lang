# Interpreter Errors Now Catchable with TRY-CATCH

## What Changed

Agora todos os erros do interpretador podem ser capturados com TRY-CATCH! Isso inclui:

- **TypeError** - Erros de conversão de tipo (ex: STRING para INT)
- **NameError** - Variáveis não definidas
- **RuntimeError** - Erros em tempo de execução
- **ValueError** - Valores inválidos
- **SyntaxError** - Erros de sintaxe
- **KeyboardInterruptError** - Interrução por teclado

## How It Works

Anteriormente, quando ocorria um erro, o programa terminava imediatamente. Agora:

```mowlang
TRY {
    INT x = "abc";  // TypeError
} CATCH (TypeError e) {
    PRINTL("Erro: " + e);  // Agora isso funciona!
}
```

## Practical Examples

### 1. Safe Type Conversion

```mowlang
FUNCTION INT stringToInt(val: STR) {
    TRY {
        INT result = val;
        RETURN(result);
    } CATCH (TypeError e) {
        PRINTL("Conversao falhou: " + e);
        RETURN(0);  // Valor padrao
    }
}

PRINTL(stringToInt("123"));    // 123
PRINTL(stringToInt("abc"));    // 0 (conversao falhou)
```

### 2. Safe Variable Access

```mowlang
TRY {
    PRINTL(undefined_var);
} CATCH (NameError e) {
    PRINTL("Variavel nao existe: " + e);
}
```

### 3. Safe Integer Input (com READ)

```mowlang
FUNCTION INT safeReadInt(prompt: STR) {
    WHILE (TRUE) {
        STR input = READ(prompt);
        
        TRY {
            INT value = input;
            RETURN(value);
        } CATCH (TypeError e) {
            PRINTL("Erro: voce digitou algo que nao eh numero!");
            PRINTL("Tente novamente...");
        }
    }
}

INT age = safeReadInt("Sua idade: ");
```

## Implementation Details

### Modified File: src/MowErrors.py

As funcoes de erro agora lançam `MowException` em vez de chamar `sys.exit()`:

```python
def ThrowTypeError(Message: str, Token: Token, Globals: dict):
    raise MowException("TypeError", Message.strip(), Token)

def ThrowNameError(Message: str, Token: Token, Globals: dict):
    raise MowException("NameError", Message.strip(), Token)
```

### Exception Types Available

Os tipos de exceção do interpretador correspondem aos nomes das funcoes:

| Funcao | Tipo de Excecao |
|--------|-----------------|
| ThrowTypeError | TypeError |
| ThrowNameError | NameError |
| ThrowRuntimeError | RuntimeError |
| ThrowValueError | ValueError |
| ThrowSyntaxError | SyntaxError |
| ThrowKeyboardInterruptError | KeyboardInterruptError |

## Catching with Generic Exception

Voce pode pegar qualquer erro do interpretador com `Exception`:

```mowlang
TRY {
    // Qualquer operacao que possa falhar
} CATCH (Exception e) {
    PRINTL("Algo deu errado: " + e);
}
```

## Differences from User-Thrown Exceptions

- **User exceptions (THROW)**: Para erros de logica de negocio que voce espera
- **Interpreter errors**: Para bugs/problemas no codigo que podem ser recuperaveis

## Test Files

- **tests/test_interpreter_errors.mow** - Testa captura de vários tipos de erro
- **tests/safe_input_example.mow** - Exemplos práticos de uso real

## Backwards Compatibility

✅ Todos os programas existentes continuam funcionando igual
✅ Nenhuma mudança na sintaxe
✅ Se nao houver TRY-CATCH, erros sao exibidos normalmente e sao fatal

## Summary

Agora voce tem controle total sobre erros em seu codigo MowLang:

```mowlang
TRY {
    // Seu codigo aqui
} CATCH (SpecificError e) {
    // Trata erros especificos
} CATCH (Exception e) {
    // Fallback para qualquer outro erro
} FINALLY {
    // Cleanup sempre executado
}
```
