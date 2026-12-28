#include "face.h"
#include "type.h"
#include "datx.h"
#include "luax.h"
#include "sugx.h"
#include <string.h>
#include <stdlib.h>
#include <stdio.h>
#include <sys/stat.h>
#include <stdint.h>
#include <signal.h>
#include <sys/wait.h>
#include <ctype.h>
#include <limits.h>

int note = 0;
struct Valve *vlvs = 0;
struct Wrap {
	int nxt; // next if this is on wake list
	int msk; // mask of events
	int siz; // dst size
	struct Wrap **dst; // where to write
	int idx; // pipe for writing here
	int typ; // type for writing here
	struct Express *exp; // where and what to write
	char *str; // variable name for mask or value
} *wrap = 0; // per argv that is a Valve
int args = 0; // number of Valve arguments
int **back = 0; // per value lists to add to wake
int **mask = 0; // per value lists of mask of value in list
int *refs = 0; // per value list length
int vals = 0; // number of values in expressions
int wake = 0; // first to process before waiting for readable pipe
int nxts = 0; // for writing constants to
void *peek = 0;
const char *err1 = "ERROR: invalid Valve format";
const char *err2 = "ERROR: invalid type of write to pipe";
const char *err3 = "ERROR: argument after constant must have proper typ";
const char *err4 = "ERROR: hide type should be Valve";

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
	struct stat new;
	if (openCheck(idx) == -1) return idx;
	arg->inp = openRdfd(idx);
	arg->out = openWrfd(idx);
	char *str = 0; showArgument(arg,&str);
	int ret = openExec(exe,str); free(str);
	return ret;
}
void shareWrite(const char *str, int wfd)
{
    struct Express **exp = 0;
    int dim = sugarHide(&exp,str);
    for (int i = 0; i < dim; i++) {
    writeExpress(exp[i],wfd);
    freeExpress(exp[i]);
    allocExpress(&exp[i],0); exp[i] = 0;}
    free(exp);
}
void shareSide(const char *str)
{
    struct Express **exp = 0;
    int dim = sugarHide(&exp,str);
    for (int i = 0; i < dim; i++) {
    void *dat = 0; int typ = datxEval(&dat,exp[i],-1); free(dat);
    freeExpress(exp[i]);
    allocExpress(&exp[i],0); exp[i] = 0;}
    free(exp);
}
void shareHash(int val, int wfd)
{
	char *exp = 0;
	asprintf(&exp,"#%d",val);
	shareWrite(exp,wfd);
	free(exp);
}
void shareAtval(const char *str, int wfd)
{
	char *exp = 0;
	asprintf(&exp,"@%s",str);
	shareWrite(exp,wfd);
	free(exp);
}
void shareRobin(const char *str, int siz, int wfd)
{
	char *exp = 0; int max = siz-1; char *pre = 0;
	asprintf(&exp,"Cnd #0 == LO @%s_ #%d Cmp , Non %s_ = Add @%s_ #1 Op ; Sub @%s_ #1 Op Op ; #0 == #1 Non %s_ = #0 ; %d Op Op",str,max,str,str,str,str,max);
	asprintf(&pre,"%s_ = #0",str);
	shareWrite(exp,wfd);
	shareSide(pre);
	free(exp); free(pre);
}
void shareHide(struct Valve *ptr, const char *str)
{
	struct Valve tmp = {0}; int len = 0; hideValve(&tmp,str,&len);
	struct Argument arg = {0}; arg.typ = arg.oth = Sharez;
	int wfd = datxClr(0);
	switch (tmp.tag) {default: fprintf(stderr,"%s\n",err4); exit(-1);
	break; case (General):
	writeValve(&tmp,wfd);
	break; case (Fanout):
	writeInt(General,wfd); // tag
	writeInt(tmp.siz,wfd); // siz
	for (int i = 0; i < tmp.siz; i++) writeStr(tmp.dst[i],wfd); // dst
	writeStr(tmp.typ,wfd); // typ
	writeStr(tmp.str,wfd); // str
	writeStr("",wfd); // url
	writeArgument(&arg,wfd); // arg
	shareHash(1,wfd); // exp[0]
	shareRobin(tmp.str,tmp.siz,wfd); // exp[1]
	shareAtval(tmp.str,wfd); // exp[2]
	writeInt(0,wfd); // num
	break; case (Demux):
	writeInt(General,wfd); // tag
	writeInt(tmp.siz,wfd); // siz
	for (int i = 0; i < tmp.siz; i++) writeStr(tmp.dst[i],wfd); // dst
	writeStr(tmp.typ,wfd); // typ
	writeStr(tmp.str,wfd); // str
	writeStr("",wfd); // url
	writeArgument(&arg,wfd); // arg
	writeExpress(&tmp.exp[0],wfd); // exp[0]
	writeExpress(&tmp.exp[1],wfd); // exp[1]
	writeExpress(&tmp.exp[2],wfd); // exp[2]
	writeInt(0,wfd); // num
	break; case (Combine):
	writeInt(General,wfd); // tag
	writeInt(1,wfd); // siz
	writeStr("",wfd); // dst
	writeStr("",wfd); // typ
	writeStr("",wfd); // str
	writeStr("",wfd); // url
	writeArgument(&arg,wfd); // arg
	writeExpress(&tmp.exp[0],wfd); // exp[0]
	writeExpress(&tmp.exp[1],wfd); // exp[1]
	writeExpress(&tmp.exp[2],wfd); // exp[2]
	writeInt(tmp.num,wfd); // num
	for (int i = 0; i < tmp.num; i++) writeStr(tmp.dep[i],wfd); // dep
	break; case (Buffer):
	writeInt(General,wfd); // tag
	writeInt(0,wfd); // siz
	writeStr(tmp.typ,wfd); // typ
	writeStr(tmp.str,wfd); // str
	writeStr("",wfd); // url
	writeArgument(&arg,wfd); // arg
	shareHash(0,wfd); // exp[0]
	shareHash(0,wfd); // exp[1]
	shareHash(0,wfd); // exp[2]
	writeInt(0,wfd); // num
	break; case (Filter):
	writeInt(General,wfd); // tag
	writeInt(1,wfd); // siz
	writeStr("",wfd); // dst
	writeStr(tmp.typ,wfd); // typ
	writeStr(tmp.str,wfd); // str
	writeStr(tmp.url,wfd); // url
	writeArgument(&arg,wfd); // arg
	shareHash(1,wfd); // exp[0]
	shareHash(0,wfd); // exp[1]
	shareAtval(tmp.str,wfd); // exp[2]
	writeInt(0,wfd); // num
	}
	freeValve(&tmp); freeValve(ptr); readValve(ptr,wfd);
}

void shareVals(int sub)
{
	struct Valve *arg = &vlvs[sub];
	struct Wrap *ptr = &wrap[sub];
	// allocate links;
		ptr->siz = arg->siz; ptr->dst = (struct Wrap**)malloc(arg->siz*sizeof(struct Wrap *));
	// map name;
		void *dat = 0; datxInt(&dat,sub); datxInserts("P",arg->str,dat,TYPEInt); free(dat);
	// set type;
		ptr->typ = identType(arg->typ);
	// index variables;
		for (int i = 0; i < arg->num; i++) {
		void *dat = 0; int typ = datxFinds(&dat,"R",arg->dep[i]); if (typ < 0) {
		datxInt(&dat,vals); datxInserts("R",arg->dep[i],dat,TYPEInt); vals += 1;}
		else if (typ != TYPEInt) ERROR(); free(dat);}
	// take expression;
		allocExpress(&ptr->exp,3);
		for (int i = 0; i < 3; i++) copyExpress(&ptr->exp[i],&arg->exp[i]);
		ptr->str = 0; assignStr(&ptr->str,arg->str);
}
void shareRefs(int sub)
{
	struct Valve *arg = &vlvs[sub];
	struct Wrap *ptr = &wrap[sub];
	// open pipe;
		if (*arg->url) ptr->idx = shareExec(arg->url,arg->arg);
		else if (ptr->typ >= 0) ptr->idx = openPipe();
		if (*arg->url || ptr->typ >= 0) *userIdent(ptr->idx) = (void*)(intptr_t)sub;
	// lookup links;
		for (int i = 0; i < ptr->siz; i++) if (*arg->dst[i]) {
		void *dat = 0; int typ = datxFinds(&dat,"P",arg->dst[i]);
		if (typ != TYPEInt) ERROR();
		ptr->dst[i] = &wrap[*datxIntz(0,dat)]; free(dat);}
		else {ptr->dst[i] = &wrap[sub+1];}
	// count references;
		for (int i = 0; i < arg->num; i++) {
		void *dat = 0; int typ = datxFinds(&dat,"R",arg->dep[i]);
		if (typ != TYPEInt) ERROR();
		refs[*datxIntz(0,dat)] += 1; free(dat);}
}
void shareBack(int sub)
{
	struct Valve *arg = &vlvs[sub];
	struct Wrap *ptr = &wrap[sub];
	// add backrefs;
		for (int i = 0; i < arg->num; i++) {
		void *dat = 0; int typ = datxFinds(&dat,"R",arg->dep[i]);
		if (typ != TYPEInt) ERROR();
		back[*datxIntz(0,dat)][refs[*datxIntz(0,dat)]] = sub;
		mask[*datxIntz(0,dat)][refs[*datxIntz(0,dat)]] = (1<<i?1<<i:INT_MIN);
		refs[*datxIntz(0,dat)] += 1; free(dat);}
}
void shareConst(int typ, const char *str)
{
	int len = 0; hideType(str,&len,wrap[nxts].typ,wrap[nxts].idx);
	if (note != 0) {fprintf(stderr,"%s\n",err3); exit(-1);}
}
void shareSyntax(int len, const char *str)
{
	fprintf(stderr,"ERROR: invalid type: %s\n",str);
	fprintf(stderr,"---------------------");
	for (int j = 0; j < len; j++) fprintf(stderr,"-");
	fprintf(stderr,"^\n");
	exit(-1);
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
	int msk = mask[ref][i];
	struct Wrap *ptr = &wrap[sub];
	if (ptr->nxt == args) {ptr->nxt = wake; wake = sub;}
	ptr->msk |= msk;}
}
void shareWrap(int sub, int msk)
{
	struct Wrap *ptr = &wrap[sub];
	if (msk == 0) { // read from pipe; put in ptr->str
		loopType(ptr->typ,ptr->idx,datxClr(0));
	    void *dat0 = 0; datxStr(&dat0,(*ptr->str?ptr->str:"_"));
	    void *dat1 = 0; datxGet(0,&dat1);
	    datxInsert(dat0,dat1,ptr->typ);
	    free(dat0); free(dat1);
	} else { // put msk in ptr->str
	    void *dat0 = 0; datxStr(&dat0,(*ptr->str?ptr->str:"_"));
	    void *dat1 = 0; datxInt(&dat1,msk);
	    datxInsert(dat0,dat1,ptr->typ);
	    free(dat0); free(dat1);
	}
	// evaluate for how many to write
		void *dat = 0; int typ = datxEval(&dat,&ptr->exp[0],TYPEInt);
		if (typ != TYPEInt) ERROR();
		int siz = *datxIntz(0,dat); free(dat);
	for (int i = 0; i < siz; i++) {
	// set loop index into @_
	    void *dat0 = 0; datxStr(&dat0,"_");
	    void *dat1 = 0; datxInt(&dat1,i);
	    datxInsert(dat0,dat1,TYPEInt);
	    free(dat0); free(dat1);
	// evaluate for which pipe to write to
		void *dat = 0; int typ = datxEval(&dat,&ptr->exp[1],TYPEInt);
		if (typ != TYPEInt) ERROR();
		int idx = *datxIntz(0,dat); free(dat);
		if (idx >= ptr->siz) ERROR();
	// if valid pipe index, evaluate for what to write
		if (idx >= 0) {
		void *dat = 0; int typ = datxEval(&dat,&ptr->exp[2],-1);
		if (typ != ptr->dst[idx]->typ) {fprintf(stderr,"%s\n",err2); exit(-1);}
		loopType(ptr->dst[idx]->typ,datxPut(0,dat),ptr->dst[idx]->idx); free(dat);}
	}
}

void shareAppend(char ***buf, int *tot, int siz)
{
	int goon = 1; while (goon) {
	goon = nestPass();
	*buf = (char**) realloc(*buf,((*tot)+siz)*sizeof(char*));
	for (int i = 0; i < siz; i++, *tot += 1) {
	const char *str = nestRepl(i);
	(*buf)[*tot] = (char*) malloc(strlen(str)+1);
	strcpy((*buf)[*tot],str);}}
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
	int total = 1; // number of strings in temp
	char **temp = (char**) malloc(sizeof(char*)); temp[0] = (*argv)[0]; // expanded list of strings
	for (int i = 1; i < *argc; i++) if (strcmp((*argv)[i],"--") == 0) chunks += 1; chunks += 1;
	sizes = (int*)malloc(chunks*sizeof(int)); memset(sizes,0,chunks*sizeof(int)); chunks = 0;
	for (int i = 1; i < *argc; i++) if (strcmp((*argv)[i],"--") == 0) chunks += 1; else sizes[chunks] += 1;
	chunks = 0; nestInit(sizes[chunks]); sizes[chunks] = 0;
	for (int i = 1; i < *argc; i++) if (strcmp((*argv)[i],"--") == 0) {
	shareAppend(&temp,&total,sizes[chunks]); chunks += 1; nestInit(sizes[chunks]); sizes[chunks] = 0;} else {
	nestElem(sizes[chunks],(*argv)[i]); sizes[chunks] += 1;}
	for (int i = 1; i < *argc; i++) free((*argv)[i]); free(*argv);
	shareAppend(&temp,&total,sizes[chunks]); chunks += 1; free(sizes);
	*argc = total; *argv = temp;
}
void shareSugar(const char *str)
{
    struct Express **exp = 0;
    int dim = sugarHide(&exp,str);
    for (int i = 0; i < dim; i++) {
    void *dat = 0; int typ = datxEval(&dat,exp[i],-1); free(dat);
    freeExpress(exp[i]);
    allocExpress(&exp[i],0); exp[i] = 0;}
    free(exp);
}

int main(int argc, char **argv)
{
	struct sigaction act;
	act.sa_handler = shareExit;
	if (sigaction(SIGCHLD,&act,0) < 0) ERROR();
	noteFunc(shareNote); datxSingle(); datxPrefix("V");
	shareStdin(&argc,&argv);
	shareArgv(&argc,&argv);
    for (int i = 1; i < argc; i++) {
    sugarRepl(&argv[i],'$'); // replace $() by Express
    sugarEval(shareSugar,argv[i],'!'); // evaluate !() in the embedding
    sugarFilt(&argv[i],'!');} // filter out !() before hide and process below
    // count Valve args
    for (int i = 1; i < argc; i++) {int len = 0; note = 0; int idx = datxClr(0);
    hideType(argv[i],&len,TYPEValve,idx); if (note == 0) args += 1;}
	wrap = (struct Wrap*)malloc((args+1)*sizeof(struct Wrap)); memset(wrap,0,(args+1)*sizeof(struct Wrap));
	wrap[args].typ = TYPEStr; wrap[args].idx = openPipe(); *userIdent(wrap[args].idx) = (void*)(intptr_t)args;
	void *dat0 = 0; datxInt(&dat0,args); datxInserts("P","_",dat0,TYPEInt); free(dat0);
	allocValve(&vlvs,args);
	// hide Valve args
	args = 0; for (int i = 1; i < argc; i++) {
	int len = 0; note = 0; int idx = datxClr(0); hideType(argv[i],&len,TYPEValve,idx);
	if (note == 0) {shareHide(&vlvs[args],argv[i]); args += 1;}}
	// map destination names to Wrap subscripts; count variable names
	for (int i = 0; i < args; i++) shareVals(i);
	back = (int**)malloc(vals*sizeof(int*)); mask = (int**)malloc(vals*sizeof(int*)); refs = (int*)malloc(vals*sizeof(int));
	for (int i = 0; i < vals; i++) {back[i] = 0; mask[i] = 0; refs[i] = 0;}
	// count Wrap subscripts per variable name; convert per variable Wrap subscripts to pointers
	for (int i = 0; i < args; i++) shareRefs(i);
	for (int i = 0; i < vals; i++) {back[i] = (int*)malloc(refs[i]*sizeof(int)); mask[i] = (int*)malloc(refs[i]*sizeof(int)); refs[i] = 0;}
	// fill in Wrap subscripts in lists per variable
	for (int i = 0; i < args; i++) shareBack(i);
	// write constants to subsequent Wrap pipes
	args = 0; for (int i = 1; i < argc; i++) {
	int len = 0; note = 0; int idx = datxClr(0);
    hideType(argv[i],&len,TYPEValve,idx);
    if (note == 0) args += 1; else {
    int tmp = 0; note = 0; hideType(argv[i],&tmp,wrap[args].typ,datxClr(0)); if (tmp > len) len = tmp;
	if (note == 0) shareConst(wrap[args].typ,argv[i]); else shareSyntax(len,argv[i]);}}
	for (int i = 1; i < argc; i++) free(argv[i]); free(argv);
	wake = args; for (int i = 0; i < args; i++) wrap[i].nxt = args;
	// list Wrap structs that depend upon changed variables
	datxChanged(shareCallback);
	while (1) {int sub = 0; int idx = 0; int msk = 0;
	if (wake < args) { // walk through linked list
	sub = wake; wake = wrap[sub].nxt; wrap[sub].nxt = args;
	msk = wrap[sub].msk; wrap[sub].msk = 0;}
	else {idx = waitRead(0,-1); // wait for pipe readable
	if (idx == wrap[args].idx) { // special case for standard output
	char *str = 0; readStr(&str,wrap[args].idx); printf("%s\n",str); free(str); break;}
	// single threaded and variable callbacks are higher priority, so wake is args and msk is zero
	sub = (int)(intptr_t)*userIdent(idx);}
	// process from linked list or from readable pipe
	shareWrap(sub,msk);}
	return 0;
}
