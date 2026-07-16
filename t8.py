# basic features
# 1. Syntax Validation 
# 2. Print 
# 3. Numerical Operations
# 4. Logical Operations
# 5. if Expression
# 6. Variable Definition
# 7. Function
# 8. Named Function
import ply.lex as lex
import ply.yacc as yacc
# 保留字
reserved = {
    'mod': 'MOD',
    'and': 'AND',
    'or': 'OR',
    'not': 'NOT',
    'define': 'DEFINE',
    'fun': 'FUN',
    'if': 'IF',
    'print-num': 'PRINTNUM',
    'print-bool': 'PRINTBOOL',
}

tokens = [
    'NUMBER',
    'BOOLVAL',
    'ID',
    'LPAREN',
    'RPAREN',
    'PLUS',
    'MINUS',
    'TIMES',
    'DIVIDE',
    'LT', 'GT', 'EQ'
] + list(reserved.values())

t_LPAREN = r'\('
t_RPAREN = r'\)'
t_PLUS = r'\+'
t_MINUS = r'-'
t_TIMES = r'\*'
t_DIVIDE = r'/'
t_LT = r'<'
t_GT = r'>'
t_EQ = r'='

def t_BOOLVAL(t):
    r'(\#t)|(\#f)'
    t.value = True if t.value == '#t' else False
    return t

def t_NUMBER(t):
    r'0|[1-9][0-9]*|\-[1-9][0-9]*'
    t.value = int(t.value)
    return t

def t_ID(t):
    r'[a-zA-Z][a-zA-Z0-9\-]*'
    #print(t.value)
    t.type = reserved.get(t.value, 'ID')
    return t

t_ignore = ' \t\n\r'    # 忽略空格和換行符

def t_error(t):
    print(f"Illegal character '{t.value[0]}'")
    t.lexer.skip(1)                         # 跳過錯誤字符

lexer = lex.lex()

variables = {}      # 變數字典  {變數: (變數, 值)}
functions = {}      # 函數字典  {函數名: 函數}

class FunNode:
    def __init__(self, param_names, body):
        self.param_names = [str(name) for name in param_names]
        self.body = body

    def eval(self, args, parent_env):
        # 檢查參數數量
        if len(self.param_names) != len(args):
            raise ValueError(f"Incorrect number of arguments for function")
        
        # 創建新的局部環境
        local_env = parent_env.copy()
        #print(local_env)
        # 先評估所有參數並綁定
        evaluated_args = [eval_exp(arg, parent_env) for arg in args]

        # 在local env中綁定參數
        for name, value in zip(self.param_names, evaluated_args):
            local_env[name] = value
            #print(f"Debug: Local binding {name} = {value}")
        # print(local_env)
        #print(f"Debug: Local environment: {local_env}")
        #print(f"Debug: Function body: {self.body}")
        
        # 在本地環境中評估函數主體
        result = eval_exp(self.body, local_env)  # 使用 local_env 傳遞局部環境
        #print(f"Debug: Evaluation result: {result}")
        return result

# 程式開始
def p_PROGRAM(p):
    'PROGRAM : STMT_LIST'
    p[0] = ('PROGRAM', p[1])


# 語句列表
def p_STMT_LIST(p):
    '''STMT_LIST : STMT STMT_LIST
                 | STMT'''
    if len(p) == 3:
        p[0] = [p[1]] + p[2]
    else:
        p[0] = [p[1]]

def p_STMT(p):
    '''STMT : EXP
            | DEF_STMT
            | PRINT_STMT
            | FUN_DEF'''
    p[0] = p[1]

# 處理列印
def p_PRINT_STMT(p):
    '''PRINT_STMT : LPAREN PRINTNUM EXP RPAREN
                  | LPAREN PRINTBOOL EXP RPAREN'''
    exp_val = eval_exp(p[3])
    if p[2] == 'print-num' and isinstance(exp_val, int):
        print(exp_val)
    elif p[2] == 'print-bool' and isinstance(exp_val, bool):
        if exp_val:
            print("#t")
        else:
            print("#f")
    else:
        print(f"Syntax error")

def p_EXP(p):
    '''EXP : NUMBER
           | BOOLVAL
           | ID
           | NUM_OP
           | LOGICAL_OP
           | COMPARE_OP
           | IF_EXP
           | FUN_CALL'''
    if isinstance(p[1], str) and p[1] not in variables:
        p[0] = p[1]  # 保留為 ID
    else:
        p[0] = p[1]


# 處理變數定義
def p_DEF_STMT(p):
    'DEF_STMT : LPAREN DEFINE ID EXP RPAREN'
    if p[3] in variables:
        print(f"Variable {p[3]} already defined")
    else:
        variables[p[3]] = (p[3], eval_exp(p[4]))  # 存儲變數的名字和值
        p[0] = ('DEF_STMT', p[3], p[4])

# 處理函數定義
def p_FUN_DEF(p):
    'FUN_DEF : LPAREN DEFINE ID FUN_EXP RPAREN'
    if p[3] in functions:
        print(f"Function {p[3]} already defined")
    else:
        functions[p[3]] = p[4]
        p[0] = ('FUN_DEF', p[3], p[4])

def p_FUN_EXP(p):
    '''
    FUN_EXP : LPAREN FUN LPAREN FUN_ID_LIST RPAREN EXP RPAREN
    '''
    # 保留 body 的原始結構，避免立即解析
    #print(p[6])
    p[0] = FunNode(p[4], p[6])


def p_FUN_ID_LIST(p):
    '''
    FUN_ID_LIST : ID FUN_ID_LIST
                | ID
                | empty
    '''
    if len(p) == 3:
        p[0] = [p[1]] + p[2]
    else:
        p[0] = [p[1]]

def p_empty(p): 
    'empty :' 
    pass

def p_FUN_CALL(p):
    '''FUN_CALL : LPAREN FUN_EXP PARAM_LIST RPAREN
                | LPAREN FUN_NAME PARAM_LIST RPAREN
                | LPAREN FUN_NAME RPAREN'''
    if isinstance(p[2], FunNode):
        func = p[2]
        param_values = [eval_exp(param) for param in p[3]]
    elif len(p) == 5:
        func_name = variables[p[2]][0] if p[2] in variables else p[2]
        func = functions[func_name]
        param_values = [eval_exp(param) for param in p[3]]
    else:
        func_name = variables[p[2]][0] if p[2] in variables else p[2]
        func = functions[func_name]
        param_values = [1]
    p[0] = func.eval(param_values, variables)

def p_FUN_NAME(p):
    'FUN_NAME : ID'
    p[0] = p[1]

def p_PARAM_LIST(p):
    '''PARAM_LIST : EXP PARAM_LIST
                  | EXP
                  '''
    if len(p) == 3:
        p[0] = [p[1]] + p[2]
    elif p[1] != None:
        p[0] = [p[1]]


def eval_exp(exp, local_vars=None):
    if local_vars is None:
        local_vars = {}
    
    # 處理字符串（可能是變數或保留字）
    if isinstance(exp, str):
        if exp in local_vars:
            return local_vars[exp]
        elif exp in variables:
            return variables[exp][1]
        return exp
        
    # 處理元組類型
    elif isinstance(exp, tuple):
        # print(exp)
        if exp[0] == 'IF_EXP':
            condition = eval_exp(exp[1], local_vars)
            if condition:
                return eval_exp(exp[2], local_vars)
            else:
                return eval_exp(exp[3], local_vars)
        elif exp[0] == 'NUM_OP':
            op = exp[1]
            numbers = [eval_exp(arg, local_vars) for arg in exp[2:]]
            if op == '+': 
                return sum(numbers)
            elif op == '-': 
                if(len(numbers)>2) :
                    return
                return numbers[0] - sum(numbers[1:])
            elif op == '*': 
                result = 1
                for num in numbers: 
                    result *= num
                return result
            elif op == '/': 
                if len(numbers) > 2:
                    return
                result = numbers[0]
                return result//numbers[1]
            elif op == 'mod': 
                return numbers[0] % numbers[1]
        elif exp[0] == 'COMPARE_OP':
            op = exp[1]
            left = eval_exp(exp[2], local_vars)
            right = eval_exp(exp[3], local_vars)
            if op == '<': 
                return left < right
            elif op == '>': 
                return left > right
            elif op == '=': 
                return left == right
        elif exp[0] == 'LOGICAL_OP':
            op = exp[1]
            if op == 'and': 
                return all(eval_exp(arg, local_vars) for arg in exp[2:])
            elif op == 'or': 
                return any(eval_exp(arg, local_vars) for arg in exp[2:])
            elif op == 'not': 
                return not eval_exp(exp[2], local_vars)
    # 處理整數和布林值
    elif isinstance(exp, (int, bool)):
        return exp
        
    # 其他情況直接返回
    return exp

def p_NUM_OP(p):
    '''NUM_OP : LPAREN PLUS PARAM_LIST RPAREN
              | LPAREN MINUS PARAM_LIST RPAREN
              | LPAREN TIMES PARAM_LIST RPAREN
              | LPAREN DIVIDE PARAM_LIST RPAREN
              | LPAREN MOD PARAM_LIST RPAREN'''
    p[0] = ('NUM_OP', p[2]) + tuple(p[3])


def p_LOGICAL_OP(p):
    '''LOGICAL_OP : LPAREN AND PARAM_LIST RPAREN
                  | LPAREN OR PARAM_LIST RPAREN
                  | LPAREN NOT EXP RPAREN'''
    if p[2] == 'not':  # NOT 運算只接受一個參數
        p[0] = ('LOGICAL_OP', p[2], p[3])
    else:  # AND 和 OR 接受多個參數
        p[0] = ('LOGICAL_OP', p[2]) + tuple(p[3])


def p_COMPARE_OP(p):
    '''COMPARE_OP : LPAREN LT EXP EXP RPAREN
                  | LPAREN GT EXP EXP RPAREN
                  | LPAREN EQ EXP EXP RPAREN'''
    
    p[0] = ('COMPARE_OP', p[2], p[3], p[4])


def p_IF_EXP(p):
    'IF_EXP : LPAREN IF EXP EXP EXP RPAREN'
    p[0] = ('IF_EXP', p[3], p[4], p[5])  # 保留條件、分支1和分支2


def p_error(p):
    print("Syntax error ")

parser = yacc.yacc()


import sys
input_data = sys.stdin.read()
result = parser.parse(input_data)