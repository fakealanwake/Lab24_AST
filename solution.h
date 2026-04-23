#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <math.h>

typedef enum { NUM, VAR, OP } Type;
typedef struct Node {
    Type type;
    union { double num; char var[32]; char op; } val;
    struct Node *l, *r;
} Node;

Node* new_num(double v) { Node* n = malloc(sizeof(Node)); n->type = NUM; n->val.num = v; n->l = n->r = NULL; return n; }
Node* new_var(const char* v) { Node* n = malloc(sizeof(Node)); n->type = VAR; strcpy(n->val.var, v); n->l = n->r = NULL; return n; }
Node* new_op(char op, Node* l, Node* r) { Node* n = malloc(sizeof(Node)); n->type = OP; n->val.op = op; n->l = l; n->r = r; return n; }
void free_tree(Node* n) { if (!n) return; free_tree(n->l); free_tree(n->r); free(n); }

static const char* src;
static int pos;
static char cur_tok_type;
static double cur_num;
static char cur_var[32];
static char cur_op;

void next_token() {
    while (src[pos] && isspace(src[pos])) pos++;
    if (!src[pos]) { cur_tok_type = 0; return; }
    char c = src[pos];
    if (c == '(') { cur_tok_type = '('; pos++; return; }
    if (c == ')') { cur_tok_type = ')'; pos++; return; }
    if (strchr("+-*/^", c)) { cur_tok_type = 'o'; cur_op = c; pos++; return; }
    if (isdigit(c) || c == '.') {
        char buf[64]; int i = 0;
        while (pos + i < (int)strlen(src) && (isdigit(src[pos+i]) || src[pos+i]=='.')) i++;
        strncpy(buf, src+pos, i); buf[i]=0; cur_num = atof(buf); pos+=i; cur_tok_type = 'n'; return;
    }
    if (isalpha(c)) {
        int i=0;
        while (pos+i < (int)strlen(src) && isalnum(src[pos+i])) i++;
        strncpy(cur_var, src+pos, i); cur_var[i]=0; pos+=i; cur_tok_type = 'v'; return;
    }
    fprintf(stderr,"Bad char %c\n",c); exit(1);
}

Node* parse_expr();
Node* parse_term();
Node* parse_factor();
Node* parse_primary();

Node* parse_expr() {
    Node* n = parse_term();
    while (cur_tok_type == 'o' && (cur_op == '+' || cur_op == '-')) {
        char op = cur_op; next_token();
        Node* r = parse_term();
        n = new_op(op, n, r);
    }
    return n;
}

Node* parse_term() {
    Node* n = parse_factor();
    while (cur_tok_type == 'o' && (cur_op == '*' || cur_op == '/')) {
        char op = cur_op; next_token();
        Node* r = parse_factor();
        n = new_op(op, n, r);
    }
    return n;
}

Node* parse_factor() {
    Node* n = parse_primary();
    if (cur_tok_type == 'o' && cur_op == '^') {
        next_token();
        Node* r = parse_factor();
        n = new_op('^', n, r);
    }
    return n;
}

Node* parse_primary() {
    if (cur_tok_type == 'n') { double v = cur_num; next_token(); return new_num(v); }
    if (cur_tok_type == 'v') { char v[32]; strcpy(v, cur_var); next_token(); return new_var(v); }
    if (cur_tok_type == '(') {
        next_token();
        Node* n = parse_expr();
        if (cur_tok_type != ')') { fprintf(stderr,"Expected )\n"); exit(1); }
        next_token();
        return n;
    }
    fprintf(stderr,"Parse error\n"); exit(1);
}

Node* parse_str(const char* s) { src = s; pos = 0; next_token(); return parse_expr(); }

int is_div(Node* n) { return n && n->type == OP && n->val.op == '/'; }

Node* copy(Node* n) {
    if (!n) return NULL;
    if (n->type == NUM) return new_num(n->val.num);
    if (n->type == VAR) return new_var(n->val.var);
    return new_op(n->val.op, copy(n->l), copy(n->r));
}

int transform(Node** root) {
    if (!root || !*root) return 0;
    Node* cur = *root;
    int ch = 0;
    if (cur->l && transform(&cur->l)) ch = 1;
    if (cur->r && transform(&cur->r)) ch = 1;
    if (cur->type == OP && cur->val.op == '*' && is_div(cur->l) && is_div(cur->r)) {
        Node* a = cur->l->l; Node* b = cur->l->r;
        Node* c = cur->r->l; Node* d = cur->r->r;
        Node* num = new_op('*', copy(a), copy(c));
        Node* den = new_op('*', copy(b), copy(d));
        Node* newn = new_op('/', num, den);
        free_tree(*root);
        *root = newn;
        return 1;
    }
    return ch;
}

void apply(Node** root) { while (transform(root)); }

int prec(char op) {
    switch(op) { case '+': case '-': return 1; case '*': case '/': return 2; case '^': return 3; default: return 0; }
}
int need_paren(Node* n, char parent, int left) {
    if (!n || n->type != OP) return 0;
    int p = prec(n->val.op), pp = prec(parent);
    if (p < pp) return 1;
    if (p == pp && ((parent == '-' && !left) || (parent == '/' && !left))) return 1;
    return 0;
}
void to_str(Node* n, char parent, int left, char* buf, int* i) {
    if (!n) return;
    if (n->type == NUM) { *i += sprintf(buf+*i, "%g", n->val.num); return; }
    if (n->type == VAR) { *i += sprintf(buf+*i, "%s", n->val.var); return; }
    int need = need_paren(n, parent, left);
    if (need) *i += sprintf(buf+*i, "(");
    to_str(n->l, n->val.op, 1, buf, i);
    *i += sprintf(buf+*i, " %c ", n->val.op);
    to_str(n->r, n->val.op, 0, buf, i);
    if (need) *i += sprintf(buf+*i, ")");
}
char* print_node(Node* n) { static char buf[1024]; int i=0; to_str(n,0,1,buf,&i); buf[i]=0; return buf; }
void print_tree(Node* n, int last, const char* pref) {
    if (!n) return;
    printf("%s%s", pref, last ? "└── " : "├── ");
    if (n->type == NUM) printf("%g\n", n->val.num);
    else if (n->type == VAR) printf("%s\n", n->val.var);
    else printf("%c\n", n->val.op);
    char newpref[256];
    sprintf(newpref, "%s%s", pref, last ? "    " : "│   ");
    if (n->l) print_tree(n->l, n->r == NULL, newpref);
    if (n->r) print_tree(n->r, 1, newpref);
}

void test(const char* expr) {
    printf("\n========== %s ==========\n", expr);
    Node* tree = parse_str(expr);
    printf("Исходное:\n"); print_tree(tree, 1, ""); printf("Текст: %s\n", print_node(tree));
    apply(&tree);
    printf("Результат:\n"); print_tree(tree, 1, ""); printf("Текст: %s\n", print_node(tree));
    free_tree(tree);
}

int main() {
    test("(a/b)*(c/d)");
    test("(a/b)*(c/d)*(e/f)");
    test("((a/b)*(c/d))*((e/f)*(g/h))");
    test("2*(a/b)");
    test("(a/b)*c");
    test("(a/b)*(c/d)+x");
    test("a/b");
    printf("\nИнтерактив: введите выражение (exit для выхода)\n");
    char line[256];
    while (1) {
        printf("> ");
        if (!fgets(line,256,stdin)) break;
        line[strcspn(line,"\n")]=0;
        if (strcmp(line,"exit")==0) break;
        if (strlen(line)==0) continue;
        Node* t = parse_str(line);
        printf("До:\n"); print_tree(t,1,""); printf("%s\n", print_node(t));
        apply(&t);
        printf("После:\n"); print_tree(t,1,""); printf("%s\n", print_node(t));
        free_tree(t);
    }
    return 0;
}