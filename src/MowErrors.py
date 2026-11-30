from MowDebug import MowLangError
from MowTypes import Token, MowException

def ThrowRuntimeError(Message: str, Token: Token, Globals: dict):
    raise MowException("RuntimeError", Message.strip(), Token)

def ThrowValueError(Message: str, Token: Token, Globals: dict):
    raise MowException("ValueError", Message.strip(), Token)

def ThrowTypeError(Message: str, Token: Token, Globals: dict):
    raise MowException("TypeError", Message.strip(), Token)

def ThrowNameError(Message: str, Token: Token, Globals: dict):
    raise MowException("NameError", Message.strip(), Token)

def ThrowSyntaxError(Message: str, Token: Token, Globals: dict):
    raise MowException("SyntaxError", Message.strip(), Token)

def ThrowNotImplementedError(Message: str, Token: Token, Globals):
    raise MowException("NotImplementedError", Message.strip(), Token)

def ThrowKeyboardInterruptError(Message: str, Token: Token, Globals):
    raise MowException("KeyboardInterruptError", Message.strip(), Token)