#include "face.h"
#include "type.h"
#include "datx.h"
#include "luax.h"
#include <string.h>
#include <stdlib.h>
#include <stdio.h>
#include <sys/stat.h>
#include <stdint.h>
#include <signal.h>
#include <sys/wait.h>
#include <ctype.h>

int note = 0;
struct Wrap {
	enum Stream tag;
	int nxt; // next if this is on wake list
	int sub; // dst subscript
	int siz; // dst size
	struct Wrap **dst; // where to write for tag==Fanout,Combine
	int vld; // tag==Fanout,Buffer idx(2) inp(1) out(4) valid
	int idx; // tag==Fanout,Buffer reads from here
	int inp; // type to read from here
	int out; // type to write to here
	struct Express *exp; // for tag==Combine
	char *str; // for tag==Buffer
} *wrap = 0; // per argv that is a Valve
char *buffer = 0; // reallocatable packed of nestRepl
int args = 0;
int **back = 0; // per value lists to add to wake
int *refs = 0; // per value list length
int vals = 0; // number of values in expressions
int wake = 0; // first to process before waiting for readable pipe
int vlds = 0;
int nxts = 0;
void *peek = 0;
const char *err1 = "ERROR: argument after Combine should be Fanout or Buffer\n";
const char *err2 = "ERROR: argument after Execute should be Fanout or Buffer\n";
const char *err3 = "ERROR: argument after Constant should be Fanout or Buffer\n";

void shareExit(int sig)
{
	int stat = 0; pid_t pid = wait(&stat);
	if (pid != -1 && WIFEXITED(stat) && WEXITSTATUS(stat) != 0) exit(-1);
}
void shareNote(int idx)
{
	note = 1;
}
int shareExec(const char *exe, struct Argument *arg)
{
	int idx = openFork();
	char *str = 0;
	struct stat new;
	if (openCheck(idx) == -1) return idx;
	arg->inp = openRdfd(idx);
	arg->out = openWrfd(idx);
	int tmp = datxClr(0); writeArgument(arg,tmp);
	showType(&str,TYPEArgument,tmp);
	int ret = openExec(exe,str); free(str);
	return ret;
}
void shareArgs(int sub, const char *str)
{
	args++;
}
void shareVals(int sub, const char *str)
{
	struct Wrap *ptr = &wrap[sub];
	struct Wrap *nxt = (sub+1 < args ? &wrap[sub+1] : 0);
	struct Valve arg = {0}; int len = 0; hideValve(&arg,str,&len);
	switch (arg.tag) {
	case (Fanout): { // allocate links; map name; set type; take name
		ptr->siz = arg.siz; ptr->dst = (struct Wrap**)malloc(arg.siz*sizeof(struct Wrap *));
		void *dat = 0; datxInt(&dat,sub); datxInserts("P",arg.str,dat,TYPEInt); free(dat);
		ptr->vld |= 1; ptr->inp = identType(arg.typ);
		ptr->str = arg.str; arg.str = 0;
		break;}
	case (Combine): // index variables; allocate link; take expression
		if (!nxt) {fprintf(stderr,"%s",err1); exit(-1);} // writes to pipe in next wrap
		else {for (int i = 0; i < arg.num; i++) {
		void *dat = 0; int typ = datxFinds(&dat,"R",arg.dep[i]); if (typ < 0) {
		datxInt(dat,vals++); datxInserts("R",arg.dep[i],dat,TYPEInt);}
		else if (typ != TYPEInt) ERROR(); free(dat);}
		ptr->siz = 1; ptr->dst = (struct Wrap **)malloc(sizeof(struct Wrap *));
		ptr->exp = arg.exp; arg.exp = 0;
		break;}
	case (Buffer): { // map name; set type; take name
		void *dat = 0; datxInt(&dat,sub); datxInserts("P",arg.str,dat,TYPEInt); free(dat);
		ptr->vld |= 1; ptr->inp = identType(arg.typ);
		ptr->str = arg.str; arg.str = 0;
		break;}
	case (Execute): // filter to next
		if (!nxt) {fprintf(stderr,"%s",err2); exit(-1);} // writes to pipe in next wrap
		else {nxt->idx = shareExec(arg.url,arg.arg);
		*userIdent(nxt->idx) = (void*)(intptr_t)(sub+1);
		nxt->vld |= 6; nxt->out = identType(arg.typ);
		break;}
	default: ERROR();}
	freeValve(&arg);
}
void shareRefs(int sub, const char *str)
{
	struct Wrap *ptr = &wrap[sub];
	struct Wrap *nxt = (sub+1 < args ? &wrap[sub+1] : 0);
	struct Valve arg = {0}; int len = 0; hideValve(&arg,str,&len);
	switch (arg.tag) {
	case (Fanout): { // open pipe; register wake; lookup links
		if (ptr->vld != 1 && ptr->vld != 7) {ERROR();} else if (ptr->vld == 1) {
		ptr->vld |= 6; ptr->idx = openPipe(); ptr->out = identType(arg.typ);}
		*userIdent(ptr->idx) = (void*)(intptr_t)sub;
		for (int i = 0; i < ptr->siz; i++) {
		void *dat = 0; int typ = datxFinds(&dat,"P",arg.dst[i]);
		if (typ != TYPEInt) ERROR();
		ptr->dst[i] = &wrap[*datxIntz(0,dat)]; free(dat);}
		break;}
	case (Combine): // link next; count references
		if (ptr->vld != 0) {fprintf(stderr,"%s",err2); exit(-1);}
		else if (!nxt) {fprintf(stderr,"%s",err1); exit(-1);}
		else if (nxt->vld == 0) {fprintf(stderr,"%s",err1); exit(-1);}
		else {ptr->dst[0] = nxt;
		for (int i = 0; i < arg.num; i++) {
		void *dat = 0; int typ = datxFinds(&dat,"R",arg.dep[i]);
		if (typ != TYPEInt) ERROR();
		refs[*datxIntz(0,dat)] += 1; free(dat);}
		break;}
	case (Buffer): { // open pipe; register wake
		if (ptr->vld != 1 && ptr->vld != 7) {ERROR();} else if (ptr->vld == 1) {
		ptr->vld |= 6; ptr->idx = openPipe(); ptr->out = identType(arg.typ);
		*userIdent(ptr->idx) = (void*)(intptr_t)sub;}
		break;}
	case (Execute):
		if (ptr->vld != 0) {fprintf(stderr,"%s",err2); exit(-1);} else {
		break;}
	default: ERROR();}
	freeValve(&arg); vlds++;
}
void shareBack(int sub, const char *str)
{
	struct Wrap *ptr = &wrap[sub];
	struct Valve arg = {0}; int len = 0; hideValve(&arg,str,&len);
	switch (arg.tag) {
	case (Fanout): break;
	case (Combine): { // add backrefs
		for (int i = 0; i < arg.num; i++) {
		void *dat = 0; int typ = datxFinds(&dat,"R",arg.dep[i]);
		if (typ != TYPEInt) ERROR();
		back[*datxIntz(0,dat)][refs[*datxIntz(0,dat)]] = sub;
		refs[*datxIntz(0,dat)] += 1; free(dat);}
		break;}
	case (Buffer): break;
	case (Execute): break;
	default: ERROR();}
	freeValve(&arg); nxts++;
}
void shareNone(int typ, const char *str)
{
	// printf("shareNone %d %s\n",typ,str);
}
void shareConst(int typ, const char *str)
{ // note argument constants cannot be Valve
	if (nxts == args || !wrap[nxts].vld) {
	fprintf(stderr,"%s",err3);
	exit(-1);} else {
	int len = 0; hideType(str,&len,typ,wrap[nxts].idx);}
}
void shareSyntax(int len, const char *str)
{
	fprintf(stderr,"ERROR: invalid type: %s\n",str);
	fprintf(stderr,"---------------------");
	for (int j = 0; j < len; j++) fprintf(stderr,"-");
	fprintf(stderr,"^\n");
	exit(-1);
}
void shareError(int len, const char *str)
{
	ERROR();
}
int identUnion(enum Tag tag)
{
	switch (tag) {default: break;
	case (Persistz): return TYPEPersist;
	case (Eventz): return TYPEEvent;
	case (Centerz): return TYPECenter;
	case (Changez): return TYPEChange;
	// TODO video little language
	case (Valvez): return TYPEValve;
	case (Strz): return TYPEStr;
	}
	return -1;
}
int sharePeek(const char *str, int *len)
{
	for (enum Tag tag = 0; tag < Tags; tag++) {
		int typ = identUnion(tag); int tmp = 0; note = 0;
		hideType(str,&tmp,typ,datxClr(0));
		if (tmp > *len) *len = tmp;
		if (strchr(str+tmp,'(') != 0) continue;
		if (note == 0) return typ;}
	return -1;
}
// call err if invalid tag, arg if not Valve, stg if Valve
void shareParse(int argc, char **argv, hktype err, hktype arg, hktype stg)
{
	for (int i = 1, sub = 0; i < argc; i++) {
		int len = 0; int typ = sharePeek(argv[i],&len);
		if (typ < 0) err(len,argv[i]);
		else if (typ != TYPEValve) arg(typ,argv[i]);
		else {stg(sub,argv[i]); sub += 1;}}
}
void shareCallback(void *key)
{
	void *dat = 0; int ref = 0; int typ = 0;
	if (*datxChrz(0,key) != 'V') return;
	typ = datxFinds(&dat,"R",datxChrz(1,key));
	if (dat == 0) return;
	if (typ != TYPEInt) ERROR();
	ref = *datxIntz(0,dat); free(dat);
	// set up linked list of wrap dependent upon key
	for (int i = 0; i < refs[ref]; i++) {
	int sub = back[ref][i];
	struct Wrap *ptr = &wrap[sub];
	if (ptr->nxt == args) {ptr->nxt = wake; wake = sub;}}
}
void shareLoop(int src, int dst, int stp, int dtp)
{
	if (stp == dtp) {loopType(stp,src,dst); return;}
	if (stp == TYPEDat && dtp == TYPEStr) ERROR();
	if (stp == TYPEDat) {void *dat = 0; readDat(&dat,src); loopType(dtp,datxPut(0,dat),dst); free(dat); return;}
	if (stp == TYPEStr && dtp == TYPEDat) {char *str = 0; int len = 0; int typ = 0; readStr(&str,src); typ = sharePeek(str,&len); len = 0; hideType(str,&len,typ,datxClr(0)); void *dat = 0; datxGet(0,&dat); writeDat(dat,dst); free(dat); free(str); return;}
	if (stp == TYPEStr) {char *str = 0; int len = 0; readStr(&str,src); hideType(str,&len,dtp,dst); free(str); return;}
	if (dtp == TYPEDat) {loopType(stp,src,datxClr(0)); void *dat = 0; datxGet(0,&dat); writeDat(dat,dst); free(dat); return;}
	if (dtp == TYPEStr) {char *str = 0; showType(&str,stp,src); writeStr(str,dst); free(str); return;}
	// TODO convert between Tag types
	ERROR();
}
void shareWrap(struct Wrap *ptr)
{
	switch (ptr->tag) {
	case (Fanout): { // read from pipe and write to others
		note = 0; shareLoop(ptr->idx,ptr->dst[ptr->sub]->idx,ptr->inp,ptr->dst[ptr->sub]->out);
		if (note == 0) {if (++ptr->sub == ptr->siz) ptr->sub = 0;} else {
		void *dat0 = 0; datxStr(&dat0,""); void *dat1 = 0; datxStr(&dat1,ptr->str);
		datxInsert(dat0,dat1,TYPEStr); free(dat0); free(dat1);}
		break;}
	case (Combine): { // evaluate expression and write to other
		void *dat = 0; int typ = datxEval(&dat,ptr->exp,ptr->dst[0]->out);
		shareLoop(datxPut(0,dat),ptr->dst[0]->idx,TYPEDat,ptr->dst[0]->out); free(dat);
		if (note != 0) {void *dat0 = 0; datxStr(&dat0,""); void *dat1 = 0; datxStr(&dat1,ptr->str);
		datxInsert(dat0,dat1,TYPEStr); free(dat0); free(dat1);}
		break;}
	case (Buffer): { // read from pipe and set variable
		note = 0; loopType(ptr->inp,ptr->idx,datxClr(0));
		if (note == 0) {void *dat0 = 0; datxStr(&dat0,ptr->str); void *dat1 = 0; datxGet(0,&dat1);
		datxInsert(dat0,dat1,ptr->inp); free(dat0); free(dat1);} else {
		void *dat0 = 0; datxStr(&dat0,""); void *dat1 = 0; datxStr(&dat1,ptr->str);
		datxInsert(dat0,dat1,TYPEStr); free(dat0); free(dat1);}
		break;}
	case (Execute): ERROR();
	default: ERROR();}
}
void shareAppend(char **buf, char **nxt, int *lim, int *tot, int siz)
{
	int goon = 1; while (goon) {
	goon = nestPass();
	for (int i = 0; i < siz; i++) {
	const char *str = nestRepl(i);
	int len = strlen(str)+1;
	int ofs = *nxt-*buf;
	while (ofs+len > *lim) {
	if (*lim == 0) *lim = 1; else *lim *= 2;
	*buf = (char*)realloc(*buf,(*lim)*sizeof(char)); *nxt = *buf + ofs;}
	strcpy(*nxt,str); *nxt += len; *tot += 1;}}
}
void shareStdin(int *argc, char ***argv)
{
	int inpc = 0;
	char **inpv = 0;
	if (!isatty(STDIN_FILENO)) {
	char chr; int val; int dep = 0; int len = 0;
	while (1) {
	char chr; int val = read(STDIN_FILENO,&chr,1);
	if (val == 1 && (dep > 0 || !isspace(chr))) {
	if (len == 0) {inpv = (char**)realloc(inpv,(inpc+=1)*sizeof(char*)); inpv[inpc-1] = 0;}
	inpv[inpc-1] = (char*)realloc(inpv[inpc-1],((len+=1)+1)*sizeof(char));
	inpv[inpc-1][len-1] = chr;}
	else if (len > 0) {
	inpv[inpc-1][len] = 0; len = 0;}
	if (val == 1 && chr == '(') dep += 1;
	if (val == 1 && dep > 0 && chr == ')') dep -= 1;
	if (val != 1) break;}}
	char **temp = (char**)malloc((*argc+inpc)*sizeof(char*));
	for (int i = 0; i < *argc; i++) temp[i] = (*argv)[i];
	for (int i = 0; i < inpc; i++) temp[*argc+i] = inpv[i];
	*argv = temp; *argc += inpc; free(inpv);
}
void shareArgv(int *argc, char ***argv)
{
	int chunks = 0;
	int *sizes = 0; // given strings per chunk
	char *space = 0; // usable portion of buffer
	int limit = 0; // total size of buffer
	int total = 0; // number of strings in buffer
	char *save = (*argv)[0];
	for (int i = 1; i < *argc; i++) if (strcmp((*argv)[i],"--") == 0) chunks += 1; chunks += 1;
	sizes = (int*)malloc(chunks*sizeof(int)); memset(sizes,0,chunks*sizeof(int)); chunks = 0;
	for (int i = 1; i < *argc; i++) if (strcmp((*argv)[i],"--") == 0) chunks += 1; else sizes[chunks] += 1;
	chunks = 0; nestInit(sizes[chunks]); sizes[chunks] = 0;
	for (int i = 1; i < *argc; i++) if (strcmp((*argv)[i],"--") == 0) {
	shareAppend(&buffer,&space,&limit,&total,sizes[chunks]); chunks += 1; nestInit(sizes[chunks]); sizes[chunks] = 0;} else {
	nestElem(sizes[chunks],(*argv)[i]); sizes[chunks] += 1;}
	for (int i = 1; i < *argc; i++) free((*argv)[i]); free(*argv);
	shareAppend(&buffer,&space,&limit,&total,sizes[chunks]); chunks += 1;
	buffer = (char*)realloc(buffer,(space-buffer)*sizeof(char)); *argc = total + 1;
	char **temp = (char **)malloc(*argc*sizeof(char*)); temp[0] = save; space = buffer;
	for (int i = 1; i < *argc; i++) {temp[i] = space; space += strlen(space)+1;}
	*argv = temp; free(sizes);
}

int main(int argc, char **argv)
{
	struct sigaction act;
	act.sa_handler = shareExit;
	if (sigaction(SIGCHLD,&act,0) < 0) ERROR();
	noteFunc(shareNote); datxSingle(); shareStdin(&argc,&argv); shareArgv(&argc,&argv);
	shareParse(argc,argv,shareSyntax,shareNone,shareArgs); // initialize args
	wrap = (struct Wrap*)malloc((args+1)*sizeof(struct Wrap)); memset(wrap,0,(args+1)*sizeof(struct Wrap));
	wrap[args].idx = openPipe(); wrap[args].out = TYPEStr;
	*userIdent(wrap[args].idx) = (void*)(intptr_t)args;
	void *dat0 = 0; datxInt(&dat0,args); datxInserts("P","_",dat0,TYPEInt); free(dat0);
	shareParse(argc,argv,shareError,shareNone,shareVals); // map strings to subscripts; open filters
	back = (int**)malloc(vals*sizeof(int*)); refs = (int*)malloc(vals*sizeof(int));
	for (int i = 0; i < vals; i++) {back[i] = 0; refs[i] = 0;}
	shareParse(argc,argv,shareError,shareNone,shareRefs); // count back list sizes; open pipes
	for (int i = 0; i < vals; i++) {back[i] = (int*)malloc(refs[i]*sizeof(int)); refs[i] = 0;}
	shareParse(argc,argv,shareError,shareConst,shareBack); // fill in back lists
	datxPrefix("V"); datxChanged(shareCallback);
	for (int i = 0; i < vals; i++) free(back[i]); free(refs); free(back); free(argv); free(buffer);
	wake = args; for (int i = 0; i < args; i++) wrap[i].nxt = args;
	while (1) {int sub = 0; int idx = 0;
	if (wake < args) { // walk through linked list
	sub = wake; wake = wrap[sub].nxt; wrap[sub].nxt = args;}
	else {idx = waitRead(0,-1); // wait for pipe readable
	if (idx == wrap[args].idx) { // special case for standard output
	char *str = 0; readStr(&str,wrap[args].idx); printf("%s\n",str); free(str); break;}
	sub = (int)(intptr_t)*userIdent(idx);}
	// process from linked list or from readable pipe
	shareWrap(&wrap[sub]);}
	for (int i = 0; i < args+1; i++) {free(wrap[i].str); free(wrap[i].dst);} free(wrap);
	datxNon();
	return 0;
}
