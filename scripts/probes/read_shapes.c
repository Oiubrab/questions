/* Can this kind of brain tell a mouse from a dog by the picture alone? (vision plan V.S1; no learning rule, no game)

   Finds, by gradient ascent on the move itself, the best weights a brain could have for: go towards a mouse, away from a
   dog, both seen only as what they fill of each eye's receptors. The propagation is brain.q stepNeuron and
   brain_side.q brainThink, unit by unit: units that meet share a cell's choice, full cells turn others away. A score is
   certainly possible for this brain; a low one may only mean a harder search.

     gcc -O3 -march=native -ffast-math -fopenmp -o read_shapes scripts/probes/read_shapes.c -lm
     ./read_shapes eyes=2 n=16 apart=4 meet=1 secs=50 threads=4 seed=1 [rule=0 steps=17 rows=5 srows=3 outs=8 dog=3 heading=1 only=0|1 batch=2000 rate=0.1 save=FILE]
   eyes: 1 or 2, a sight brain each. n: receptors an eye. apart: distance between the eyes, across the last heading.
   outs: outputs an eye, each with a cell of its own in the centre.
   blocks: walls in view, as many random blocks as in the game's worlds (0: none); ramp=1 brings them in one by one.
   meet=0: the control, every unit alone in the brain. rule: what a receptor sends (see()).
   reader=1: no brain. An ordinary network learns to read the same pictures, scored the same way. It knows that a turned
   scene is the same scene turned. What it reaches is certainly in the picture: where the brain falls short of it, the brain is the limit.
   credit=1: the search judges each unit by its own way out, as the cat's learning does (--credit own); 0: every unit by the move.
   rest=1: outputs that move nothing, one a direction, so that energy can leave without a pull. course: moves in one scene added up.
   Prints the mean cosine of the move to what is wanted, over fresh random scenes: mouse, dog, and by distance. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
#include <time.h>
#include <omp.h>
#define MAXC 112
#define MAXR 12
#define MAXB 4
#define MAXEV 6000
#define LNLO log(100.0)
#define RANGE log(20000.0)
static const int DR[8]={-1,-1,-1,0,0,1,1,1}, DC[8]={-1,0,1,-1,1,-1,0,1};
static const float BIAS[8]={.5,.5,.5,1,1,1.5,1.8,1.5};
typedef struct{int nr,nc,p0; int out[MAXC];} Brain;          /* out: bottom column -> output number, -1 none */
typedef struct{int br[MAXR][MAXC],i0[MAXR][MAXC],i1[MAXR][MAXC],o[MAXC],id[MAXR][MAXC][2],oid[MAXC][2];} State;
typedef struct{int a,b,c,u; float w1[8],w2[8],P[8];} Ev;
static int eyes=2,N=16,meet=1,rule=0,steps=17,crows=5,srows=3,threads=4,useh=1,only=-1,batch=2000,outs=8; static double rate=.1; static double apart=4,dogr=3,secs=50,jump=.25,small=15; static int blocks=0,ramp=0,ways=1,reader=0; static double walls_now=0; static long seed=1; static char*save=0;
static Brain B[MAXB]; static int nb,np_; static float*W; static int SENS=3;
static inline double U(unsigned long long*s){*s^=*s<<13;*s^=*s>>7;*s^=*s<<17;return (*s>>11)*(1.0/9007199254740992.0);}
static void step(Brain*b,State*s,Ev*ev,int*ne,unsigned long long*rs){
  int act[MAXR*MAXC],na=0; memset(s->o,0,sizeof s->o);
  for(int r=0;r<b->nr;r++)for(int c=0;c<b->nc;c++)if(s->br[r][c])act[na++]=r*MAXC+c;
  for(int k=0;k<na;k++){int r=act[k]/MAXC,c=act[k]%MAXC,v=s->br[r][c]; if(!v)continue; int d1=s->i0[r][c],d2=s->i1[r][c]; if(!d1)continue;
    int base=b->p0+(r*b->nc+c)*64,a=base+(d1-1)*8,bb=(v==2&&d2)?base+(d2-1)*8:-1; float wb[8],T=0; Ev e; e.a=a;e.b=bb;
    for(int m=0;m<8;m++){int nr=r+DR[m],nc=c+DC[m],ok=0;
      if(nr>=0&&nr<b->nr&&nc>=0&&nc<b->nc)ok=s->br[nr][nc]<2; else if(nr==b->nr&&nc>=0&&nc<b->nc&&b->out[nc]>=0)ok=s->o[b->out[nc]]<2;
      e.w1[m]=W[a+m]; e.w2[m]=bb>=0?W[bb+m]:0; wb[m]=ok?(bb>=0?.5f*(e.w1[m]+e.w2[m]):e.w1[m])*BIAS[m]:0; T+=wb[m];}
    if(T<=0)continue;
    float u=U(rs)*T,cs=0; int ch=-1; for(int m=0;m<8;m++){if(wb[m]>0){cs+=wb[m];ch=m;if(cs>=u)break;}}
    for(int m=0;m<8;m++)e.P[m]=wb[m]/T;
    int me=s->id[r][c][v-1]; e.u=me; e.c=ch; if(ev&&*ne<MAXEV)ev[(*ne)++]=e;
    int nr=r+DR[ch],nc=c+DC[ch];
    if(nr<b->nr){int t=s->br[nr][nc]++; s->id[nr][nc][t]=me; if(t==0)s->i0[nr][nc]=8-ch; else s->i1[nr][nc]=8-ch;} else {int q=b->out[nc]; s->oid[q][s->o[q]++]=me;}
    if(--s->br[r][c]==0){s->i0[r][c]=s->i1[r][c]=0;} else s->i1[r][c]=0; }}
/* A scene: discs (x,y,radius) and blocks of wall, as seen from the cat at (0,0) of a field that wraps every F units */
#define F 100.0
typedef struct{int nd,nr; double d[4][3],r[200][4],dc[4][3],rc[200][3];} Scene;
static double vary=0; static int same=0,rest=0,course=5; static __thread int again=1;
/* what a surface sends back to the three kinds of cone: its kind's usual colour, and each one a little (vary) different */
static const double USUAL[2][3][3]={{{1,.5,0},{.5,1,0},{0,.5,1}},{{1,.2,.2},{.2,1,.2},{.2,.2,1}}}; static int palette=0; /* mouse, dog, wall */
static void paint(double*c,int kind,unsigned long long*rs){for(int k=0;k<3;k++){c[k]=USUAL[palette][same?0:kind][k]+vary*(2*U(rs)-1); c[k]=c[k]<0?0:c[k]>1?1:c[k];}}
static double turn(double a){return a-2*M_PI*floor(.5+a/(2*M_PI));}
/* how far along (dx,dy) from (px,py) the first block is; 1 for a clear path */
static double clearto(Scene*q,double px,double py,double dx,double dy){double first=1; for(int i=0;i<q->nr;i++){double*r=q->r[i],in=0,out=1;
    if(fabs(dx)<1e-12){if(px<=r[0]||px>=r[2])continue;} else {double a=(r[0]-px)/dx,b=(r[2]-px)/dx; in=fmax(in,fmin(a,b)); out=fmin(out,fmax(a,b));}
    if(fabs(dy)<1e-12){if(py<=r[1]||py>=r[3])continue;} else {double a=(r[1]-py)/dy,b=(r[3]-py)/dy; in=fmax(in,fmin(a,b)); out=fmin(out,fmax(a,b));}
    if(in<out&&in<first)first=in;} return first;}
/* What an eye at (ex,ey) sees: units in its N receptors. Every surface covers an exact span of angles; in each receptor the
   nearest one counts, with the share of the receptor it covers (rule 2) or all of them together (rule 0).
   rule 0, filled: 1 unit for anything, 2 when over half covered. rule 1: where that share differs from a neighbour's.
   rule 3, spots and edges: as 2, in one cell when nearer than both neighbours, in another when nearer than one.
   rule 4, two widths: as 2, in one cell for a thing narrower than `small` degrees, in another for a wider one.
   rule 5, movement: as 2, in one cell for a thing that moves, in another for one that stands still.
   rule 6, movement only: as 2, for things that move; still ones are silent (the whiskers feel them).
   rule 7, colour: as 2, with a cell for each of three kinds of cone, as strong as the surface's colour there. rule 8: the same, filled.
   rule 9, colour and width: 4 and 7 together, six cells a receptor. rule 10: the same, filled.
   palette 0: colours that overlap; 1: clearer ones. vary: how far each animal and block strays from its kind's. same=1: all one colour.
   eyes=3: a third eye between the two, with a sight brain of its own, that reports only things that move (whatever the rule of the others).
   rule 2, outline: as 0, but only where the thing in front is nearer than what a neighbour sees by the share `jump`. */
static __thread int rule_;
static void see(Scene*q,double ex,double ey,int*in){ int rule=rule_;
  double w=2*M_PI/N,fill[MAXC]={0},near[MAXC],cover[MAXC]={0},span[MAXC]={0}; int moves[MAXC]={0}; double*hue[MAXC]={0}; for(int i=0;i<N;i++)near[i]=1e9;
  static __thread double lo_[MAXC][64],hi_[MAXC][64]; int m[MAXC]={0};
  for(int i=0;i<q->nd+q->nr;i++){double mid,a0,a1,dist=0,*r=0;
    if(i<q->nd){double dx=q->d[i][0]-ex,dy=q->d[i][1]-ey,rad=q->d[i][2]; dist=sqrt(dx*dx+dy*dy); double h=dist>rad?asin(rad/dist):M_PI/2; mid=atan2(dy,dx); a0=mid-h; a1=mid+h;}
    else {r=q->r[i-q->nd]; mid=atan2((r[1]+r[3])/2-ey,(r[0]+r[2])/2-ex); a0=a1=0; for(int k=0;k<4;k++){double t=turn(atan2(r[k&1?3:1]-ey,r[k&2?2:0]-ex)-mid); a0=fmin(a0,t); a1=fmax(a1,t);} a0+=mid; a1+=mid;}
    for(int k=(int)floor(a0/w);k<=(int)floor(a1/w);k++){double lo=fmax(k*w,a0),hi=fmin((k+1)*w,a1); if(hi-lo<1e-6)continue; int c=((k%N)+N)%N; double D=dist;
      if(r){double an=(lo+hi)/2,ux=cos(an),uy=sin(an),t=0; if(fabs(ux)>1e-9)t=fmax(t,fmin((r[0]-ex)/ux,(r[2]-ex)/ux)); if(fabs(uy)>1e-9)t=fmax(t,fmin((r[1]-ey)/uy,(r[3]-ey)/uy)); D=t;}
      if(m[c]<64){lo_[c][m[c]]=lo-k*w;hi_[c][m[c]++]=hi-k*w;}
      if(D<near[c]){near[c]=D;cover[c]=(hi-lo)/w;span[c]=a1-a0;moves[c]=!r;hue[c]=r?q->rc[i-q->nd]:q->dc[i];}}}
  for(int c=0;c<N;c++){ /* the share covered by all of them together */
    double at=0; while(1){double nx=1e9,e=0; for(int k=0;k<m[c];k++)if(hi_[c][k]>at+1e-12){double l=fmax(lo_[c][k],at); if(l<nx||(l==nx&&hi_[c][k]>e)){nx=l;e=hi_[c][k];}} if(nx>1e8)break; fill[c]+=(e-nx)/w; at=e;}}
  for(int i=0;i<N;i++){int l=(i+N-1)%N,r=(i+1)%N; for(int k=0;k<ways;k++)in[ways*i+k]=0; if(fill[i]<=1e-9)continue;
    if(rule==0)in[i]=fill[i]>.5?2:1; else if(rule==1)in[i]=(fabs(fill[i]-fill[l])>.25)+(fabs(fill[i]-fill[r])>.25);
    else if(rule==11){if(moves[i])in[ways*i]=cover[i]>.5?2:1;}
    else if(rule>=7){int L=near[i]<near[l]*(1-jump),R=near[i]<near[r]*(1-jump); for(int k=0;k<3;k++)in[ways*i+k+(rule>=9&&span[i]>small*M_PI/180?3:0)]=rule==8||rule==10||L||R?(int)(hue[i][k]*(cover[i]>.5?2:1)+.5):0;}
    else if(rule==6){if(moves[i]&&(near[i]<near[l]*(1-jump)||near[i]<near[r]*(1-jump)))in[i]=cover[i]>.5?2:1;}
    else if(rule>2){int L=near[i]<near[l]*(1-jump),R=near[i]<near[r]*(1-jump),big=rule==3?!(L&&R):rule==5?!moves[i]:span[i]>small*M_PI/180; in[2*i]=in[2*i+1]=0; if(L||R)in[2*i+big]=cover[i]>.5?2:1;}
    else if(near[i]<near[l]*(1-jump)||near[i]<near[r]*(1-jump))in[i]=cover[i]>.5?2:1;}}
/* the cat somewhere among `blocks` random blocks (sides 6 to 20, as the game's), none within its body or over the disc's line of sight */
static void scene(Scene*q,int kind,double x,double y,double rad,unsigned long long*rs){
  int n=(int)(walls_now+U(rs)); for(int tries=0;;tries++){q->nr=0; q->nd=1; q->d[0][0]=x;q->d[0][1]=y;q->d[0][2]=rad; paint(q->dc[0],kind,rs); int bad=0;
    for(int b=0;b<n&&!bad;b++){double w=6+14*U(rs),h=6+14*U(rs),X=F*U(rs),Y=F*U(rs),col[3]; paint(col,2,rs); for(int i=-1;i<2;i++)for(int j=-1;j<2;j++){double x0=X-F/2+i*F,y0=Y-F/2+j*F,x1=x0+w,y1=y0+h;
        if(x0>F/2||x1<-F/2||y0>F/2||y1<-F/2)continue; if((x0<1&&x1>-1&&y0<1&&y1>-1)||(x0<x+rad&&x1>x-rad&&y0<y+rad&&y1>y-rad))bad=1; memcpy(q->rc[q->nr],col,sizeof col); double*r=q->r[q->nr++]; r[0]=x0;r[1]=y0;r[2]=x1;r[3]=y1;}}
    if(!bad&&clearto(q,0,0,x,y)>=1)return; if(tries>2000)return;}}
#define MAXU 1200
static __thread int went[MAXU],units; /* the slot each unit left by, -1 while inside */
static int credit=1;
static void run1(int in[3][MAXC],Ev*ev,int*ne,double*acc,unsigned long long*rs){
  State s[MAXB]; memset(s,0,sizeof s);
  for(int e=0;e<eyes;e++)for(int i=0;i<ways*N;i++)if(in[e][i]){s[e].br[0][2+i]=in[e][i];s[e].i0[0][2+i]=7; for(int k=0;k<in[e][i];k++){if(units>=MAXU)units=MAXU-1; went[units]=-1; s[e].id[0][2+i][k]=units++;}}
  Brain*C=&B[eyes]; State*c=&s[eyes];
  for(int t=0;t<steps;t++){for(int e=0;e<eyes;e++){step(&B[e],&s[e],ev,ne,rs);
      for(int j=0;j<outs;j++)for(int u=0;u<s[e].o[j];u++){int q=outs/8,col=2+SENS*(j/q)+(j%q)*eyes+e; if(c->br[0][col]<2){c->id[0][col][c->br[0][col]]=s[e].oid[j][u]; if(c->br[0][col]++==0)c->i0[0][col]=7; else c->i1[0][col]=7;}}}
    step(C,c,ev,ne,rs); for(int k=0;k<8*SENS;k++)if(!rest||k%SENS<SENS-1){acc[k/SENS]+=c->o[k]; for(int u=0;u<c->o[k];u++)went[c->oid[k][u]]=k/SENS;}}}
static __thread double aim,sign; static __thread int load,seen[3][MAXC],seen_h; static __thread double seen_a;
static double trial(int kind,double dist,Ev*ev,int*ne,unsigned long long*rs,double*still){
  double a=U(rs)*2*M_PI,h=useh?floor(U(rs)*8)*M_PI/4:0,x=dist*cos(a),y=dist*sin(a),rad=kind?dogr:1; int in[3][MAXC]; memset(in,0,sizeof in); static __thread Scene q; scene(&q,kind,x,y,rad,rs); load=0;
  for(int e=0;e<eyes;e++){double o=eyes>1&&e<2?(e?.5:-.5)*apart:0; int was=rule; if(e==2)rule_=11; else rule_=was; double ox=-sin(h)*o,oy=cos(h)*o,t=clearto(&q,0,0,ox,oy); t=t<1?fmax(0,t-.05/(fabs(o)+1e-9)):1; see(&q,ox*t,oy*t,in[e]); for(int i=0;i<ways*N;i++)load+=in[e][i];}
  if(reader){memcpy(seen,in,sizeof in); seen_a=a; seen_h=useh?(int)(h*4/M_PI+.5):0; return 0;}
  double acc[8]={0}; *ne=0; units=0; aim=a; sign=kind?-1:1;
  if(meet)for(int z=0;z<again;z++)run1(in,ev,ne,acc,rs); else for(int e=0;e<eyes;e++)for(int i=0;i<ways*N;i++)for(int u=0;u<in[e][i];u++){int one[3][MAXC]; memset(one,0,sizeof one); one[e][i]=1; run1(one,ev,ne,acc,rs);}
  double mx=0,my=0; for(int k=0;k<8;k++){mx+=acc[k]*cos(k*M_PI/4);my+=acc[k]*sin(k*M_PI/4);} double l=sqrt(mx*mx+my*my); if(l<1e-6){*still=1;return 0;} *still=0;
  return (kind?-1:1)*(mx*cos(a)+my*sin(a))/l; }

/* the reader: a network of two hidden layers looks at the scene facing each of the N directions in turn, and its answers add up */
#define H 128
typedef struct{float a[6*MAXC*2][H],b[H],c[H][H],d[H],e[H][2],f[2];} Net;
static int hold(int face,int*f){int n=0,C=eyes*ways*2+1; for(int e=0;e<eyes;e++)for(int i=0;i<N;i++)for(int k=0;k<ways;k++){int u=seen[e][ways*i+k]; if(u)f[n++]=((e*ways+k)*2+u-1)*N+(i-face+N)%N;} f[n++]=(C-1)*N+(seen_h*N/8-face+N)%N; return n;}
static double look(Net*w,Net*g,int kind){ /* one scene: its cosine; with g, adds its gradient */
  static __thread float h1[MAXC][H],h2[MAXC][H],o[MAXC][2]; static __thread int f[MAXC][300],n[MAXC]; double X=0,Y=0;
  for(int p=0;p<N;p++){n[p]=hold(p,f[p]); float*x=h1[p],*y=h2[p]; memcpy(x,w->b,sizeof w->b); for(int i=0;i<n[p];i++)for(int j=0;j<H;j++)x[j]+=w->a[f[p][i]][j];
    memcpy(y,w->d,sizeof w->d); for(int i=0;i<H;i++)if(x[i]>0)for(int j=0;j<H;j++)y[j]+=x[i]*w->c[i][j]; o[p][0]=w->f[0];o[p][1]=w->f[1]; for(int i=0;i<H;i++)if(y[i]>0){o[p][0]+=y[i]*w->e[i][0];o[p][1]+=y[i]*w->e[i][1];}
    double t=2*M_PI*p/N; X+=o[p][0]*cos(t)-o[p][1]*sin(t); Y+=o[p][0]*sin(t)+o[p][1]*cos(t);}
  double l=sqrt(X*X+Y*Y)+1e-3,s=kind?-1:1,wx=s*cos(seen_a),wy=s*sin(seen_a),c=(X*wx+Y*wy)/l; if(!g)return c;
  double gx=(wx-X/l*c)/l,gy=(wy-Y/l*c)/l;
  for(int p=0;p<N;p++){double t=2*M_PI*p/N; float g0=gx*cos(t)+gy*sin(t),g1=-gx*sin(t)+gy*cos(t),d2[H],d1[H]={0}; g->f[0]+=g0;g->f[1]+=g1; float*x=h1[p],*y=h2[p];
    for(int i=0;i<H;i++){d2[i]=0; if(y[i]>0){g->e[i][0]+=g0*y[i];g->e[i][1]+=g1*y[i]; d2[i]=g0*w->e[i][0]+g1*w->e[i][1];} g->d[i]+=d2[i];}
    for(int i=0;i<H;i++)if(x[i]>0){float q=0; for(int j=0;j<H;j++){g->c[i][j]+=x[i]*d2[j]; q+=d2[j]*w->c[i][j];} d1[i]=q; g->b[i]+=q;}
    for(int i=0;i<n[p];i++)for(int j=0;j<H;j++)g->a[f[p][i]][j]+=d1[j];}
  return c;}
static double DM[2],DD[2]; static double pick(int kind,unsigned long long*rs);
static void read_all(unsigned long long r0){ int P=sizeof(Net)/4,SZ=512; float*w=calloc(P,4),*m1=calloc(P,4),*m2=calloc(P,4); Net*G=calloc(threads,sizeof(Net)),*W0=(Net*)w; omp_set_num_threads(threads);
  for(int i=0;i<(int)(sizeof W0->a/4);i++)((float*)W0->a)[i]=.3*(U(&r0)-.5); for(int i=0;i<H*H;i++)((float*)W0->c)[i]=.4*(U(&r0)-.5); for(int i=0;i<2*H;i++)((float*)W0->e)[i]=.2*(U(&r0)-.5);
  unsigned long long rs[64]; for(int t=0;t<threads;t++){rs[t]=r0^(t*0xD1342543DE82EF95ULL+99); for(int i=0;i<10;i++)U(&rs[t]);} double t0=omp_get_wtime(),el; int it=0;
  while((el=omp_get_wtime()-t0)<secs){it++; double lr=2e-3*(1-el/secs)+2e-5;
    #pragma omp parallel
    {int t=omp_get_thread_num(),ne; double x; memset(&G[t],0,sizeof(Net));
     #pragma omp for
     for(int q=0;q<SZ;q++){int kind=only<0?q&1:only; trial(kind,pick(kind,&rs[t]),0,&ne,&rs[t],&x); look(W0,&G[t],kind);}}
    double c1=1-pow(.9,it),c2=1-pow(.999,it);
    #pragma omp parallel for
    for(int i=0;i<P;i++){float g=0; for(int t=0;t<threads;t++)g+=((float*)&G[t])[i]; g/=SZ; m1[i]=.9f*m1[i]+.1f*g; m2[i]=.999f*m2[i]+.001f*g*g; if(m1[i]!=0)w[i]+=lr*(m1[i]/c1)/(sqrt(m2[i]/c2)+1e-8);}}
  double S[2][3]={{0}},K[2][3]={{0}};
  #pragma omp parallel for reduction(+:S,K)
  for(int q=0;q<40000;q++){int t=omp_get_thread_num(),kind=only<0?q&1:only,ne; double x,d=pick(kind,&rs[t]); trial(kind,d,0,&ne,&rs[t],&x); int b=d<10?0:d<20?1:2; S[kind][b]+=look(W0,0,kind);K[kind][b]++;}
  double T[2]; for(int k=0;k<2;k++)T[k]=(S[k][0]+S[k][1]+S[k][2])/fmax(1,K[k][0]+K[k][1]+K[k][2]);
  printf("READER eyes %d n %d apart %.0f rule %d blocks %d vary %.1f same %d | mouse %.2f dog %.2f | mouse <10 %.2f 10-20 %.2f 20+ %.2f | dog <10 %.2f 10-20 %.2f 20+ %.2f | %d rounds\n",eyes,N,apart,rule,blocks,vary,same,T[0],T[1],S[0][0]/K[0][0],S[0][1]/K[0][1],S[0][2]/K[0][2],S[1][0]/K[1][0],S[1][1]/K[1][1],S[1][2]/K[1][2],it);}
static double DM[2]={3,40},DD[2]={5,30};
static double pick(int kind,unsigned long long*rs){double*d=kind?DD:DM; return d[0]+(d[1]-d[0])*U(rs);}
int main(int ac,char**av){
  for(int i=1;i<ac;i++){char*v=strchr(av[i],'='); if(!v){fprintf(stderr,"key=value\n");return 2;} *v++=0; char*k=av[i]; double x=atof(v);
    if(!strcmp(k,"eyes"))eyes=x; else if(!strcmp(k,"n"))N=x; else if(!strcmp(k,"apart"))apart=x; else if(!strcmp(k,"meet"))meet=x; else if(!strcmp(k,"rule"))rule=x; else if(!strcmp(k,"steps"))steps=x;
    else if(!strcmp(k,"rows"))crows=x; else if(!strcmp(k,"srows"))srows=x; else if(!strcmp(k,"secs"))secs=x; else if(!strcmp(k,"threads"))threads=x; else if(!strcmp(k,"seed"))seed=x; else if(!strcmp(k,"dog"))dogr=x; else if(!strcmp(k,"heading"))useh=x; else if(!strcmp(k,"outs"))outs=x; else if(!strcmp(k,"only"))only=x; else if(!strcmp(k,"batch"))batch=x; else if(!strcmp(k,"rate"))rate=x; else if(!strcmp(k,"save"))save=v; else if(!strcmp(k,"blocks"))blocks=x; else if(!strcmp(k,"jump"))jump=x; else if(!strcmp(k,"ramp"))ramp=x; else if(!strcmp(k,"vary"))vary=x; else if(!strcmp(k,"same"))same=x; else if(!strcmp(k,"palette"))palette=x; else if(!strcmp(k,"credit"))credit=x; else if(!strcmp(k,"rest"))rest=x; else if(!strcmp(k,"course"))course=x; else if(!strcmp(k,"small"))small=x; else if(!strcmp(k,"reader"))reader=x; else {fprintf(stderr,"unknown %s\n",k);return 2;}}
  ways=rule>=9?6:rule>=7?3:rule>2&&rule<6?2:1; SENS=eyes*(outs/8)+1+rest; /* columns a direction in the centre: each output of each eye its own, and one for touch */
  nb=eyes+1; for(int b=0;b<nb;b++){Brain*q=&B[b]; q->nr=b<eyes?srows:crows; q->nc=b<eyes?ways*N+4:4+8*SENS; q->p0=np_; np_+=q->nr*q->nc*64; for(int c=0;c<MAXC;c++)q->out[c]=-1;
    if(b<eyes)for(int j=0;j<outs;j++)q->out[2+j*(ways*N/outs)+(ways*N/outs)/2]=j; else for(int k=0;k<8*SENS;k++)q->out[2+k]=k;}
  W=malloc(np_*sizeof(float)); float*z=malloc(np_*4),*m1=calloc(np_,4),*m2=calloc(np_,4); unsigned long long r0=seed*0x9E3779B97F4A7C15ULL+1; for(int i=0;i<10;i++)U(&r0);
  for(int i=0;i<np_;i++)z[i]=-1.5+.6*(U(&r0)-.5);
  omp_set_num_threads(threads); double t0=omp_get_wtime(),base[2]={0,0},ub[2]={0,0}; int it=0; const int BATCH=batch; float**G=malloc(threads*sizeof*G); for(int t=0;t<threads;t++)G[t]=malloc(np_*4);
  unsigned long long rs[64]; for(int t=0;t<threads;t++){rs[t]=r0^(t*0xD1342543DE82EF95ULL+99); for(int i=0;i<10;i++)U(&rs[t]);}
  if(reader){walls_now=blocks; read_all(r0); return 0;}
  double el; while((el=omp_get_wtime()-t0)<secs){ double lr=rate*(el<secs*.6?1:.25+.75*(secs-el)/(secs*.4)); it++; walls_now=ramp?blocks*fmin(1,el/(secs*.6)):blocks;
    for(int i=0;i<np_;i++)W[i]=exp(LNLO+RANGE/(1+exp(-z[i])));
    double sum[2]={0,0},us[2]={0,0}; int cnt[2]={0,0},uc[2]={0,0};
    #pragma omp parallel reduction(+:sum,cnt,us,uc)
    {int t=omp_get_thread_num(); Ev*ev=malloc(MAXEV*sizeof(Ev)); float*g=G[t]; memset(g,0,np_*4);
     #pragma omp for schedule(dynamic,100)
     for(int q=0;q<BATCH;q++){int kind=only<0?q&1:only,ne; double st,R=trial(kind,pick(kind,&rs[t]),ev,&ne,&rs[t],&st); sum[kind]+=R;cnt[kind]++; float A=R-base[kind],own[MAXU]; if(credit)for(int u=0;u<units;u++)own[u]=went[u]<0?0:sign*cos(went[u]*M_PI/4-aim)-ub[kind]; if(credit){for(int u=0;u<units;u++){us[kind]+=own[u]+(went[u]<0?0:ub[kind]);uc[kind]++;}}
       for(int e=0;e<ne;e++){Ev*v=&ev[e]; if(credit)A=own[v->u]*10/units; for(int m=0;m<8;m++){float s=v->w1[m]+v->w2[m],d=(m==v->c)-v->P[m]; g[v->a+m]+=A*d*v->w1[m]/s; if(v->b>=0)g[v->b+m]+=A*d*v->w2[m]/s;}}}
     free(ev);}
    for(int k=0;k<2;k++)if(cnt[k]){base[k]=.9*base[k]+.1*sum[k]/cnt[k]; if(uc[k])ub[k]=.9*ub[k]+.1*us[k]/uc[k];}
    double c1=1-pow(.9,it),c2=1-pow(.999,it);
    #pragma omp parallel for
    for(int i=0;i<np_;i++){float g=0; for(int t=0;t<threads;t++)g+=G[t][i]; float s=1/(1+exp(-z[i])); g*=RANGE*s*(1-s)/BATCH; m1[i]=.9*m1[i]+.1*g; m2[i]=.999*m2[i]+.001*g*g; z[i]+=lr*(m1[i]/c1)/(sqrt(m2[i]/c2)+1e-7); if(z[i]>7)z[i]=7; if(z[i]<-7)z[i]=-7;}
  }
  for(int i=0;i<np_;i++)W[i]=exp(LNLO+RANGE/(1+exp(-z[i])));
  walls_now=blocks; double S[2][4]={{0}},st[2]={0},ld=0; long n[2][4]={{0}};
  #pragma omp parallel for reduction(+:S,n,st,ld)
  for(int q=0;q<40000;q++){int t=omp_get_thread_num(),kind=q&1,ne; double d=pick(kind,&rs[t]),x,R=trial(kind,d,0,&ne,&rs[t],&x); int b=d<10?0:d<20?1:d<30?2:3; S[kind][b]+=R;n[kind][b]++;st[kind]+=x;ld+=load;}
  double L[2]={0}; /* the course over several moves in the same scene: chance evens out, as it does in a life */
  #pragma omp parallel for reduction(+:L)
  for(int q=0;q<10000;q++){int t=omp_get_thread_num(),ne; double x; again=course; L[q&1]+=trial(q&1,pick(q&1,&rs[t]),0,&ne,&rs[t],&x)/5000; again=1;}
  double tot[2]={0},nn[2]={0}; for(int k=0;k<2;k++)for(int b=0;b<4;b++){tot[k]+=S[k][b];nn[k]+=n[k][b];}
  printf("eyes %d n %2d apart %.0f meet %d rule %d steps %d rows %d+%d outs %d seed %ld rest %d | COURSE of %d: mouse %.2f dog %.2f | mouse %.2f dog %.2f | mouse <10 %.2f 10-20 %.2f 20-30 %.2f 30+ %.2f | dog <10 %.2f 10-20 %.2f 20-30 %.2f | still %.2f %.2f | units in %.1f | blocks %d vary %.1f same %d palette %d credit %d | %d rounds\n",
    eyes,N,apart,meet,rule,steps,srows,crows,outs,seed,rest,course,L[0],L[1],tot[0]/nn[0],tot[1]/nn[1],S[0][0]/n[0][0],S[0][1]/n[0][1],S[0][2]/n[0][2],S[0][3]/n[0][3],S[1][0]/n[1][0],S[1][1]/n[1][1],S[1][2]/n[1][2],st[0]/nn[0],st[1]/nn[1],ld/40000,blocks,vary,same,palette,credit,it);
  if(save){FILE*f=fopen(save,"w"); for(int i=0;i<np_;i+=64){for(int j=0;j<64;j++)fprintf(f,j?",%.0f":"%.0f",W[i+j]); fputc('\n',f);} fclose(f);} return 0;}
