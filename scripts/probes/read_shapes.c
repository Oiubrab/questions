/* Can this kind of brain tell a mouse from a dog by the picture alone? (vision plan V.S1; no learning rule, no game)

   Finds, by gradient ascent on the move itself, the best weights a brain could have for: go towards a mouse, away from a
   dog, both seen only as what they fill of each eye's receptors. The propagation is brain.q stepNeuron and
   brain_side.q brainThink, unit by unit: units that meet share a cell's choice, full cells turn others away. A score is
   certainly possible for this brain; a low one may only mean a harder search.

     gcc -O3 -march=native -ffast-math -fopenmp -o read_shapes scripts/probes/read_shapes.c -lm
     ./read_shapes eyes=2 n=16 apart=4 meet=1 secs=50 threads=4 seed=1 [rule=0 steps=17 rows=5 srows=3 outs=8 dog=3 heading=1 only=0|1 batch=2000 rate=0.1 save=FILE]
   eyes: 1 or 2, a sight brain each. n: receptors an eye. apart: distance between the eyes, across the last heading.
   outs: outputs an eye, each with a cell of its own in the centre.
   meet=0: the control, every unit alone in the brain. rule 0: a receptor sends 1 for anything in it, 2 when over half filled.
   Prints the mean cosine of the move to what is wanted, over fresh random scenes: mouse, dog, and by distance. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
#include <time.h>
#include <omp.h>
#define MAXC 64
#define MAXR 8
#define MAXB 3
#define MAXEV 6000
#define LNLO log(100.0)
#define RANGE log(20000.0)
static const int DR[8]={-1,-1,-1,0,0,1,1,1}, DC[8]={-1,0,1,-1,1,-1,0,1};
static const float BIAS[8]={.5,.5,.5,1,1,1.5,1.8,1.5};
typedef struct{int nr,nc,p0; int out[MAXC];} Brain;          /* out: bottom column -> output number, -1 none */
typedef struct{int br[MAXR][MAXC],i0[MAXR][MAXC],i1[MAXR][MAXC],o[MAXC];} State;
typedef struct{int a,b,c; float w1[8],w2[8],P[8];} Ev;
static int eyes=2,N=16,meet=1,rule=0,steps=17,crows=5,srows=3,threads=4,useh=1,only=-1,batch=2000,outs=8; static double rate=.1; static double apart=4,dogr=3,secs=50; static long seed=1; static char*save=0;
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
    e.c=ch; if(ev&&*ne<MAXEV)ev[(*ne)++]=e;
    int nr=r+DR[ch],nc=c+DC[ch];
    if(nr<b->nr){int t=s->br[nr][nc]++; if(t==0)s->i0[nr][nc]=8-ch; else s->i1[nr][nc]=8-ch;} else s->o[b->out[nc]]++;
    if(--s->br[r][c]==0){s->i0[r][c]=s->i1[r][c]=0;} else s->i1[r][c]=0; }}
/* what an eye at (ex,ey) sees of a disc: units in its N receptors */
static void see(double ex,double ey,double x,double y,double rad,int*in){
  double dx=x-ex,dy=y-ey,d=sqrt(dx*dx+dy*dy),h=d>rad?asin(rad/d):M_PI/2,a=atan2(dy,dx),w=2*M_PI/N; double fill[MAXC]={0};
  for(int k=(int)floor((a-h)/w)-1;k<=(int)floor((a+h)/w)+1;k++){double lo=fmax(k*w,a-h),hi=fmin((k+1)*w,a+h); if(hi>lo)fill[((k%N)+N)%N]+=(hi-lo)/w;}
  for(int i=0;i<N;i++)if(fill[i]>1e-9){int u=fill[i]>.5?2:1; if(rule==1){ /* edges: only where it differs from a neighbour */
      double l=fill[(i+N-1)%N],r=fill[(i+1)%N]; u=(fabs(fill[i]-l)>.25)+(fabs(fill[i]-r)>.25); if(!u)continue;} if(u>in[i])in[i]=u;}}
static void run1(int in[2][MAXC],Ev*ev,int*ne,double*acc,unsigned long long*rs){
  State s[MAXB]; memset(s,0,sizeof s);
  for(int e=0;e<eyes;e++)for(int i=0;i<N;i++)if(in[e][i]){s[e].br[0][2+i]=in[e][i];s[e].i0[0][2+i]=7;}
  Brain*C=&B[eyes]; State*c=&s[eyes];
  for(int t=0;t<steps;t++){for(int e=0;e<eyes;e++){step(&B[e],&s[e],ev,ne,rs);
      for(int j=0;j<outs;j++)for(int u=0;u<s[e].o[j];u++){int q=outs/8,col=2+SENS*(j/q)+(j%q)*eyes+e; if(c->br[0][col]<2){if(c->br[0][col]++==0)c->i0[0][col]=7; else c->i1[0][col]=7;}}}
    step(C,c,ev,ne,rs); for(int k=0;k<8*SENS;k++)acc[k/SENS]+=c->o[k];}}
static double trial(int kind,double dist,Ev*ev,int*ne,unsigned long long*rs,double*still){
  double a=U(rs)*2*M_PI,h=useh?floor(U(rs)*8)*M_PI/4:0,x=dist*cos(a),y=dist*sin(a),rad=kind?dogr:1; int in[2][MAXC]; memset(in,0,sizeof in);
  for(int e=0;e<eyes;e++){double o=eyes==2?(e?.5:-.5)*apart:0; see(-sin(h)*o,cos(h)*o,x,y,rad,in[e]);}
  double acc[8]={0}; *ne=0;
  if(meet)run1(in,ev,ne,acc,rs); else for(int e=0;e<eyes;e++)for(int i=0;i<N;i++)for(int u=0;u<in[e][i];u++){int one[2][MAXC]; memset(one,0,sizeof one); one[e][i]=1; run1(one,ev,ne,acc,rs);}
  double mx=0,my=0; for(int k=0;k<8;k++){mx+=acc[k]*cos(k*M_PI/4);my+=acc[k]*sin(k*M_PI/4);} double l=sqrt(mx*mx+my*my); if(l<1e-6){*still=1;return 0;} *still=0;
  return (kind?-1:1)*(mx*cos(a)+my*sin(a))/l; }
static double DM[2]={3,40},DD[2]={5,30};
static double pick(int kind,unsigned long long*rs){double*d=kind?DD:DM; return d[0]+(d[1]-d[0])*U(rs);}
int main(int ac,char**av){
  for(int i=1;i<ac;i++){char*v=strchr(av[i],'='); if(!v){fprintf(stderr,"key=value\n");return 2;} *v++=0; char*k=av[i]; double x=atof(v);
    if(!strcmp(k,"eyes"))eyes=x; else if(!strcmp(k,"n"))N=x; else if(!strcmp(k,"apart"))apart=x; else if(!strcmp(k,"meet"))meet=x; else if(!strcmp(k,"rule"))rule=x; else if(!strcmp(k,"steps"))steps=x;
    else if(!strcmp(k,"rows"))crows=x; else if(!strcmp(k,"srows"))srows=x; else if(!strcmp(k,"secs"))secs=x; else if(!strcmp(k,"threads"))threads=x; else if(!strcmp(k,"seed"))seed=x; else if(!strcmp(k,"dog"))dogr=x; else if(!strcmp(k,"heading"))useh=x; else if(!strcmp(k,"outs"))outs=x; else if(!strcmp(k,"only"))only=x; else if(!strcmp(k,"batch"))batch=x; else if(!strcmp(k,"rate"))rate=x; else if(!strcmp(k,"save"))save=v; else {fprintf(stderr,"unknown %s\n",k);return 2;}}
  SENS=eyes*(outs/8)+1; /* columns a direction in the centre: each output of each eye its own, and one for touch */
  nb=eyes+1; for(int b=0;b<nb;b++){Brain*q=&B[b]; q->nr=b<eyes?srows:crows; q->nc=b<eyes?N+4:4+8*SENS; q->p0=np_; np_+=q->nr*q->nc*64; for(int c=0;c<MAXC;c++)q->out[c]=-1;
    if(b<eyes)for(int j=0;j<outs;j++)q->out[2+j*(N/outs)+(N/outs)/2]=j; else for(int k=0;k<8*SENS;k++)q->out[2+k]=k;}
  W=malloc(np_*sizeof(float)); float*z=malloc(np_*4),*m1=calloc(np_,4),*m2=calloc(np_,4); unsigned long long r0=seed*0x9E3779B97F4A7C15ULL+1; for(int i=0;i<10;i++)U(&r0);
  for(int i=0;i<np_;i++)z[i]=-1.5+.6*(U(&r0)-.5);
  omp_set_num_threads(threads); double t0=omp_get_wtime(),base[2]={0,0}; int it=0; const int BATCH=batch; float**G=malloc(threads*sizeof*G); for(int t=0;t<threads;t++)G[t]=malloc(np_*4);
  unsigned long long rs[64]; for(int t=0;t<threads;t++){rs[t]=r0^(t*0xD1342543DE82EF95ULL+99); for(int i=0;i<10;i++)U(&rs[t]);}
  double el; while((el=omp_get_wtime()-t0)<secs){ double lr=rate*(el<secs*.6?1:.25+.75*(secs-el)/(secs*.4)); it++;
    for(int i=0;i<np_;i++)W[i]=exp(LNLO+RANGE/(1+exp(-z[i])));
    double sum[2]={0,0}; int cnt[2]={0,0};
    #pragma omp parallel reduction(+:sum,cnt)
    {int t=omp_get_thread_num(); Ev*ev=malloc(MAXEV*sizeof(Ev)); float*g=G[t]; memset(g,0,np_*4);
     #pragma omp for schedule(dynamic,100)
     for(int q=0;q<BATCH;q++){int kind=only<0?q&1:only,ne; double st,R=trial(kind,pick(kind,&rs[t]),ev,&ne,&rs[t],&st); sum[kind]+=R;cnt[kind]++; float A=R-base[kind];
       for(int e=0;e<ne;e++){Ev*v=&ev[e]; for(int m=0;m<8;m++){float s=v->w1[m]+v->w2[m],d=(m==v->c)-v->P[m]; g[v->a+m]+=A*d*v->w1[m]/s; if(v->b>=0)g[v->b+m]+=A*d*v->w2[m]/s;}}}
     free(ev);}
    for(int k=0;k<2;k++)if(cnt[k])base[k]=.9*base[k]+.1*sum[k]/cnt[k];
    double c1=1-pow(.9,it),c2=1-pow(.999,it);
    #pragma omp parallel for
    for(int i=0;i<np_;i++){float g=0; for(int t=0;t<threads;t++)g+=G[t][i]; float s=1/(1+exp(-z[i])); g*=RANGE*s*(1-s)/BATCH; m1[i]=.9*m1[i]+.1*g; m2[i]=.999*m2[i]+.001*g*g; z[i]+=lr*(m1[i]/c1)/(sqrt(m2[i]/c2)+1e-7); if(z[i]>7)z[i]=7; if(z[i]<-7)z[i]=-7;}
  }
  for(int i=0;i<np_;i++)W[i]=exp(LNLO+RANGE/(1+exp(-z[i])));
  double S[2][4]={{0}},st[2]={0}; long n[2][4]={{0}};
  #pragma omp parallel for reduction(+:S,n,st)
  for(int q=0;q<120000;q++){int t=omp_get_thread_num(),kind=q&1,ne; double d=pick(kind,&rs[t]),x,R=trial(kind,d,0,&ne,&rs[t],&x); int b=d<10?0:d<20?1:d<30?2:3; S[kind][b]+=R;n[kind][b]++;st[kind]+=x;}
  double tot[2]={0},nn[2]={0}; for(int k=0;k<2;k++)for(int b=0;b<4;b++){tot[k]+=S[k][b];nn[k]+=n[k][b];}
  printf("eyes %d n %2d apart %.0f meet %d rule %d steps %d rows %d+%d outs %d seed %ld | mouse %.2f dog %.2f | mouse <10 %.2f 10-20 %.2f 20-30 %.2f 30+ %.2f | dog <10 %.2f 10-20 %.2f 20-30 %.2f | still %.2f %.2f | %d rounds\n",
    eyes,N,apart,meet,rule,steps,srows,crows,outs,seed,tot[0]/nn[0],tot[1]/nn[1],S[0][0]/n[0][0],S[0][1]/n[0][1],S[0][2]/n[0][2],S[0][3]/n[0][3],S[1][0]/n[1][0],S[1][1]/n[1][1],S[1][2]/n[1][2],st[0]/nn[0],st[1]/nn[1],it);
  if(save){FILE*f=fopen(save,"w"); for(int i=0;i<np_;i+=64){for(int j=0;j<64;j++)fprintf(f,j?",%.0f":"%.0f",W[i+j]); fputc('\n',f);} fclose(f);} return 0;}
