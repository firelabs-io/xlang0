#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>
#include <string.h>

void expect(int a, char* debug){
	if (!a){ printf("[ERROR] %s\n", debug); exit(1);}
}

typedef enum {
	T_PLUSSIGN,
	T_DIPHON,
	T_ASTERISK,
	T_LEFTBAR,
	T_RIGHTBAR,
	T_OPENPAR,
	T_CLOSEDPAR,
	T_SEMICOLON,
	T_COLON,
	T_COMMA,
	T_EQUAL,
	T_COMMENT,
	T_NUMBER,
	T_STRING,
	T_STRINGLIT,
	T_OTHER
} token_type;

typedef enum {
	I_RETURN,
	I_CALL,
	I_PARAS,
	I_FUNCTION,
	I_FUNCTIONAME,
	I_FUNCTIONARG,
	I_ASSIGN,
	I_TYPEASSIGN,
	I_IF,
	I_ELSE,
	I_VALUE,
} ir_type;

typedef struct {
	int t_type; 
	char* t_value;
	size_t t_strlen;
} token;

typedef struct ast_node {
	token t;
	struct ast_node *parent;
	struct ast_node **next;
	
	size_t node_total; size_t node_cap;
} ast_node;

typedef struct ir_code {
	ir_type itype;
	int t_type; 
	char* t_value;
	size_t t_strlen;
} ir_code;


void t_append(token **tokens, int* t_len, int t_type, char* t_value, size_t t_strlen, size_t *cap){
	if (*t_len >= *cap){*cap *= 2; *tokens = realloc(*tokens, *cap*sizeof(token));}
	(*tokens)[*t_len].t_type = t_type;
	(*tokens)[*t_len].t_value = t_value;
	(*tokens)[*t_len].t_strlen = t_strlen;
	(*t_len)++;
}
void SetChildNode(ast_node *parent, ast_node* child){
	if (parent->node_total == parent->node_cap){
		parent->node_cap *= 2;
	
		parent->next = realloc(parent->next, sizeof(ast_node*)*parent->node_cap);	
	}
	parent->next[parent->node_total] = child;
	child->parent = parent;
	parent->node_total++;
}

void DelNode(ast_node **node){
	free(*node);
	*node = NULL;	
}
void destroylexer(token **tokens, int* tokens_len){
	free(*tokens);
	*tokens = NULL; *tokens_len = 0;
}
void lexer(const char* program, token **tokens, int *tokens_len){
	*tokens_len = 0; *tokens = malloc(sizeof(token) * 64); size_t cap = 64;
	size_t i = 0;
	while(program[i]){
		if (program[i] == '+'){t_append(tokens, tokens_len, T_PLUSSIGN, (char*)&program[i], 1, &cap);}
		if (program[i] == '-'){t_append(tokens, tokens_len, T_DIPHON, (char*)&program[i], 1, &cap);}
		if (program[i] == '*'){t_append(tokens, tokens_len, T_ASTERISK, (char*)&program[i], 1, &cap);}
		if (program[i] == '/'){t_append(tokens, tokens_len, T_RIGHTBAR, (char*)&program[i], 1, &cap);}
		if (program[i] =='\\'){t_append(tokens, tokens_len, T_LEFTBAR, (char*)&program[i], 1, &cap);}
		if (program[i] == '('){t_append(tokens, tokens_len, T_OPENPAR, (char*)&program[i], 1, &cap);}
		if (program[i] == ')'){t_append(tokens, tokens_len, T_CLOSEDPAR, (char*)&program[i], 1, &cap);}
		if (program[i] == '{'){t_append(tokens, tokens_len, T_OPENPAR, (char*)&program[i], 1, &cap);}
		if (program[i] == '}'){t_append(tokens, tokens_len, T_CLOSEDPAR, (char*)&program[i], 1, &cap);}
		if (program[i] == ';'){t_append(tokens, tokens_len, T_SEMICOLON, (char*)&program[i], 1, &cap);}
		if (program[i] == ':'){t_append(tokens, tokens_len, T_COLON, (char*)&program[i], 1, &cap);}
		if (program[i] == ','){t_append(tokens, tokens_len, T_COMMA, (char*)&program[i], 1, &cap);}
		if (program[i] == '='){t_append(tokens, tokens_len, T_EQUAL, (char*)&program[i], 1, &cap);}
		if (program[i] == '@'){i++; while(program[i] != '@'){i++;}}
		if (program[i] >= '0' && program[i] <= '9'){
			int j = i;
			while (program[i] >= '0' && program[i] <= '9'){
				i++;
			}
			t_append(tokens, tokens_len, T_NUMBER, (char*)&program[j], i-j, &cap);
			continue;
		}
		if ((program[i] >= 'A' && program[i] <= 'Z') || (program[i] >= 'a' && program[i] <= 'z') || (program[i] >= '0' && program[i] <= '0')){
			int j = i;
		while ((program[i] >= 'A' && program[i] <= 'Z') || (program[i] >= 'a' && program[i] <= 'z') || (program[i] >= '0' && program[i] <= '0')){
				i++;
			}
			t_append(tokens, tokens_len, T_STRING, (char*)&program[j], i-j, &cap);
			continue;
		}
		if (program[i] == '\''){
			int j = i; i++;
			while (program[i] != '\''){
				i++;
			}
			t_append(tokens, tokens_len, T_STRINGLIT, (char*)&program[j], i-j+1, &cap);
		}
		i++;
	}

}
void printbylen(char* str, size_t n){
	for (int i = 0; i < n; i++){
		putchar(str[i]);
	}
}
void make_ast_list(ast_node **ast_list, token *tokens, int *ast_len, int tok_len){	
	*ast_list = malloc(sizeof(ast_node)*tok_len);
	*ast_len = tok_len;
	for (int i = 0; i < tok_len; i++){
		(*ast_list)[i].t.t_type = tokens[i].t_type;
		(*ast_list)[i].t.t_value = tokens[i].t_value;
		(*ast_list)[i].t.t_strlen = tokens[i].t_strlen;
		(*ast_list)[i].next = malloc(sizeof(ast_node*));
		(*ast_list)[i].node_total = 0;
		(*ast_list)[i].node_cap = 1;
		(*ast_list)[i].parent = NULL;
	}
}

void ast_buildup(ast_node **ast_list, int ast_len){
	size_t bracket_count = 0; size_t bracket[16] = {0};
	int *arr = malloc(sizeof(int)*ast_len);
	for (int i = 0; i < ast_len; i++){arr[i] = 0;}
	int i = -1;
	while (i < ast_len){
		i++;
		if ((*ast_list)[i].t.t_type == T_OPENPAR){
			bracket[bracket_count++] = i;
			continue;
		} else if ((*ast_list)[i].t.t_type == T_CLOSEDPAR){
			bracket[bracket_count--] = 0;
			continue;
		} else if (bracket_count >= 1){
			SetChildNode(&(*ast_list)[bracket[bracket_count-1]], &(*ast_list)[i]);
			continue;
		} 
	}
	expect(bracket_count == 0, "mismatched brackets!");
	i = -1;
	while (i < ast_len-1){
		i++;
		if ((*ast_list)[i].t.t_type == T_PLUSSIGN && arr[i] != 0){
			SetChildNode(&(*ast_list)[i],&(*ast_list)[i-1]);
			SetChildNode(&(*ast_list)[i],&(*ast_list)[i+1]);
			arr[i] = 1; arr[i-1] = 1; arr[i+1] = 1;
			continue;
		} else if ((*ast_list)[i].t.t_type == T_DIPHON && arr[i] != 0){
			SetChildNode(&(*ast_list)[i],&(*ast_list)[i-1]);
			SetChildNode(&(*ast_list)[i],&(*ast_list)[i+1]);
			arr[i] = 1; arr[i-1] = 1; arr[i+1] = 1;
			continue;
		} else if ((*ast_list)[i].t.t_type == T_ASTERISK && arr[i] != 0){
			SetChildNode(&(*ast_list)[i],&(*ast_list)[i-1]);
			SetChildNode(&(*ast_list)[i],&(*ast_list)[i+1]);
			arr[i] = 1; arr[i-1] = 1; arr[i+1] = 1;
			continue;
		} else if ((*ast_list)[i].t.t_type == T_RIGHTBAR && arr[i] != 0){
			SetChildNode(&(*ast_list)[i],&(*ast_list)[i-1]);
			SetChildNode(&(*ast_list)[i],&(*ast_list)[i+1]);
			arr[i] = 1; arr[i-1] = 1; arr[i+1] = 1;
			continue;
		} else if ((*ast_list)[i].t.t_type == T_COLON && arr[i] != 0){
			SetChildNode(&(*ast_list)[i],&(*ast_list)[i-1]);
			SetChildNode(&(*ast_list)[i],&(*ast_list)[i+1]);
			arr[i] = 1; arr[i-1] = 1; arr[i+1] = 1;
			continue;
		}
	}
	
	i = -1;
	while (i < ast_len-1){
		i++;
		if ((*ast_list)[i].t.t_type == T_STRING && arr[i] != 0){
			SetChildNode(&(*ast_list)[i], &(*ast_list)[i+1]);
			arr[i] = 1; arr[i-1] = 1; arr[i+1] = 1;
			continue;
		} else if ((*ast_list)[i].t.t_type == T_STRINGLIT && arr[i] != 0){
			SetChildNode(&(*ast_list)[i], &(*ast_list)[i+1]);
			arr[i] = 1; arr[i-1] = 1; arr[i+1] = 1;
			continue;
		}	
	}
	free(arr);
}
void clean_up_ast(ast_node **ast_list, ast_node *rootofall, int ast_len){
	for (int i = 0; i < ast_len; i++){
		if ((*ast_list)[i].parent == NULL && (*ast_list)[i].t.t_type != T_SEMICOLON){
			SetChildNode(rootofall, &(*ast_list)[i]);
		} 
	}
}
void ast_print(ast_node *ast, int si){
	for (int j = 0; j < si; j++){putchar('=');}
	if (ast->t.t_value){
		printbylen(ast->t.t_value, ast->t.t_strlen);
	} else {
		printf("[ROOT]\n");	
	}
	if (ast->next != NULL){
		for (int i = 0; i < ast->node_total; i++){
			ast_print(ast->next[i], si*2);
		}
	}
}
void free_ast_list(ast_node **ast_list, int *ast_len){
	for (int i = 0; i < *ast_len; i++){
		free((*ast_list)[i].next);
	}
	free(*ast_list);
	*ast_list = NULL;
	*ast_len = 0;
}

void set_node(ast_node *old, ast_node *new){
	old->t.t_type = new->t.t_type;
	old->t.t_value = new->t.t_value;
	old->t.t_strlen = new->t.t_strlen;
	old->next = new->next;
	old->node_total = new->node_total;
	old->node_cap = new->node_cap;
	old->parent = new->parent;
}

void ir_append(ir_code **icode, size_t *icode_size, size_t *icode_cap, ir_type irtype, char* t_value, size_t t_strlen, int t_type){
	if (*icode_size == *icode_cap){
		*icode_cap *= 2;
		*icode = realloc(*icode, *icode_cap);
	}
	(*icode)[*icode_size].itype = irtype;
	(*icode)[*icode_size].t_value = t_value;
	(*icode)[*icode_size].t_strlen = t_strlen;
	(*icode)[*icode_size].t_type = t_type;
	(*icode_size)++;
}

void produce_ir(ast_node* root, ir_code *icode, size_t *icode_size, size_t *icode_cap){
	int i = 0;
	int ind = 0;
	ast_node *current = malloc(sizeof(ast_node));
	set_node(current, root);
	while (i < current->node_total){
		if (!memcmp(current->next[i]->t.t_value, "fc", 2)){
		ir_append(&icode, icode_size, icode_cap, I_FUNCTION, current->next[i]->t.t_value, current->next[i]->t.t_strlen, current->next[i]->t.t_type);
		ir_append(&icode, icode_size, icode_cap, I_FUNCTIONAME, current->next[i+1]->t.t_value, current->next[i+1]->t.t_strlen, current->next[i+1]->t.t_type);
		ir_append(&icode, icode_size, icode_cap, I_FUNCTIONARG, current->next[i+2]->t.t_value, current->next[i+2]->t.t_strlen, current->next[i+2]->t.t_type);
			i += 2;	
		} else if (!memcmp(current->next[i]->t.t_value, "return", 6)){
		ir_append(&icode, icode_size, icode_cap, I_RETURN, current->next[i]->t.t_value, current->next[i]->t.t_strlen, current->next[i]->t.t_type);
		ir_append(&icode, icode_size, icode_cap, I_VALUE, current->next[i+1]->t.t_value, current->next[i+1]->t.t_strlen, current->next[i+1]->t.t_type);
		} else if (!memcmp(current->next[i]->t.t_value, "{", 1)){
			produce_ir(current->next[i], icode, icode_size, icode_cap);
		} else if (!memcmp(current->next[i]->t.t_value, "(", 1)){
			produce_ir(current->next[i], icode, icode_size, icode_cap);
		} else if (!memcmp(current->next[i]->t.t_value, ":", 1)){
			ir_append(&icode, icode_size, icode_cap, I_TYPEASSIGN, current->next[i]->t.t_value, current->next[i]->t.t_strlen, current->next[i]->t.t_type);
			ir_append(&icode, icode_size, icode_cap, I_VALUE, current->next[i+2]->t.t_value, current->next[i+1]->t.t_strlen, current->next[i+1]->t.t_type);
			ir_append(&icode, icode_size, icode_cap, I_VALUE, current->next[i+2]->t.t_value, current->next[i+2]->t.t_strlen, current->next[i+2]->t.t_type);
			i++;	
		} else if (!memcmp(current->next[i]->t.t_value, "=", 1)){
			ir_append(&icode, icode_size, icode_cap, I_ASSIGN, current->next[i]->t.t_value, current->next[i]->t.t_strlen, current->next[i]->t.t_type);
			ir_append(&icode, icode_size, icode_cap, I_VALUE, current->next[i+1]->t.t_value, current->next[i+1]->t.t_strlen, current->next[i+1]->t.t_type);
			ir_append(&icode, icode_size, icode_cap, I_VALUE, current->next[i+2]->t.t_value, current->next[i+2]->t.t_strlen, current->next[i+2]->t.t_type);
			i++;	
		} else if (!memcmp(current->next[i]->t.t_value, "call", 4)){
			ir_append(&icode, icode_size, icode_cap, I_CALL, current->next[i]->t.t_value, current->next[i]->t.t_strlen, current->next[i]->t.t_type);
			ir_append(&icode, icode_size, icode_cap, I_FUNCTIONAME, current->next[i+1]->t.t_value, current->next[i+1]->t.t_strlen, current->next[i+1]->t.t_type);
			ir_append(&icode, icode_size, icode_cap, I_FUNCTIONARG, current->next[i+2]->t.t_value, current->next[i+2]->t.t_strlen, current->next[i+2]->t.t_type);
			i += 2;
		} else {
			ir_append(&icode, icode_size, icode_cap, I_VALUE, current->next[i]->t.t_value, current->next[i]->t.t_strlen, current->next[i]->t.t_type);
		}
		i++;
	}
	free(current);
}

void hash_str(const char *s, uint32_t strlen, uint32_t *out){
	const uint8_t *p = (const uint8_t *)s;
	uint32_t h = 2166136261u;
	for (size_t i = 0; i < strlen; i++) {
		h ^= p[i];
		h *= 16777619u;
	}
	*out = h;    
}
void addstackvar(uint32_t **track_stackvar, int* track_len, int* track_cap, const char* varname, size_t varlen){
	if (*track_len >= *track_cap){
		*track_cap *= 2;
		*track_stackvar = malloc(sizeof(uint32_t) * *track_cap);	
	}
	/* assume it occupies 8 bytes or smt */
	uint32_t temp; hash_str(varname, varlen, &temp);
	(*track_stackvar)[*track_len] = temp;
	(*track_len)++;
}
void isvar(uint32_t *track_stackvar, int track_len, const char* varname, size_t varlen, int* index){
	uint32_t temp;
	hash_str(varname, varlen, &temp);
	for (int i = 0; i < track_len; i++){
		if (track_stackvar[i] == temp){
			*index = i;
			return;
		}
	}
	*index = -1;
}
int main(int argc, char* argv[]){
	if (argc < 3){
		return 2;
	}
//	const char* program = "10 * (20 + 30); @ THIS IS A COMMENT @\n'{lol}'(a);";
	const char* program = "fc main(){x:int = 69; call test(); return x;} fc test(){return 10;}\n";
	int tok_len;
	token *tok_list;
	lexer(program, &tok_list, &tok_len);
	expect(tok_len > 0, "No Tokens Found!");
//	printf("[total token count]: %d\n", tok_len);
/*	for (int i = 0; i < tok_len; i++){
		printbylen(tok_list[i].t_value, tok_list[i].t_strlen);
		putchar('|');
	}
*/	ast_node *ast_list;
	int ast_len;
	make_ast_list(&ast_list, tok_list, &ast_len, tok_len);
	ast_buildup(&ast_list, ast_len);
	/*ast_print(&ast_list[1], 1);*/

	ast_node *root = malloc(sizeof(ast_node)); root->parent = NULL; root->next = malloc(sizeof(ast_node*)); 
	root->node_cap = 1; root->node_total = 0; root->t.t_type = T_OTHER; root->t.t_strlen = 0; root->t.t_value = NULL;
	clean_up_ast(&ast_list, root, ast_len);

	destroylexer(&tok_list, &tok_len);
//	ast_print(root, 1);

	ir_code *icode = malloc(sizeof(ir_code)*64);;
	size_t icode_size = 0; size_t icode_cap = 64;
	produce_ir(root, icode, &icode_size, &icode_cap);
	
//	printf("%d\n", icode_size);

	free_ast_list(&ast_list, &ast_len);
	FILE *f = fopen(argv[2], "w");

	if (!f){
	free(root->next);
	free(root);
	free(icode);
	return 1;
	}
	
	fprintf(f, "section .text\nglobal _start\n_start:\ncall main\nmov rdi, rax\nmov rax, 60\nsyscall\n");
	int hash;
	uint32_t *track_stackvar = malloc(sizeof(uint32_t)*8); int track_len = 0; int track_cap = 8;

	for (int i = 0; i < icode_size; i++){
		if (icode[i].itype == I_FUNCTION){
			fwrite(icode[i+1].t_value, 1, icode[i+1].t_strlen, f);		       
			fprintf(f, ":\n");
			fprintf(f, "push rbp\nmov rbp, rsp\n");
		} else if (icode[i].itype == I_TYPEASSIGN){
			/* no need for now */
		} else if (icode[i].itype == I_ASSIGN){
			fprintf(f, "sub rsp, 8\nmov qword [rsp], ");
			fwrite(icode[i+1].t_value, 1, icode[i+1].t_strlen, f);
			fputc(10, f);
			addstackvar(&track_stackvar, &track_len, &track_cap, icode[i-4].t_value, icode[i-4].t_strlen);
		} else if (icode[i].itype == I_RETURN){
			/* TODO: add variable support */
			if (icode[i+1].t_type == T_NUMBER){
				fprintf(f, "mov rax, ");
				fwrite(icode[i+1].t_value, 1, icode[i+1].t_strlen, f);		       
				fprintf(f, "\nmov rsp, rbp\npop rbp\n");
				fprintf(f, "ret\n");
			} else if (icode[i+1].t_type == T_STRING){
				int index;
				isvar(track_stackvar, track_len, icode[i+1].t_value, icode[i+1].t_strlen, &index);
				if (index == -1){
					printf("[ERROR]: variable dosent exist\n");
					free(track_stackvar);
					free(root->next);
					free(root);
					free(icode);
					return 1;
				}
				fprintf(f, "mov rax, [rsp-%d]\nmov rsp, rbp\npop rbp\nret\n", index*8);
			}

		} else if (icode[i].itype == I_CALL){
			int ind = (track_len+7) % 16;
			fprintf(f, "sub rsp, %d\n", ind);
			fprintf(f, "call ");
			fwrite(icode[i+1].t_value, 1, icode[i+1].t_strlen, f);
			fprintf(f, "\nadd rsp, %d\n", ind);
		}
	}
	free(track_stackvar);
	free(root->next);
	free(root);
	free(icode);
	return 0;

}

