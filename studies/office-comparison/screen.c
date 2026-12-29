// The whole screen by shared memory, keys and the wheel by XTest: what a person's eyes and hands would have, the same for any program.
#include <X11/Xlib.h>
#include <X11/Xutil.h>
#include <X11/extensions/XShm.h>
#include <sys/ipc.h>
#include <sys/shm.h>
#include <stdint.h>
#include <string.h>
#include <time.h>
extern int XTestFakeKeyEvent(Display*, unsigned, Bool, unsigned long);
extern int XTestFakeButtonEvent(Display*, unsigned, Bool, unsigned long);
extern int XTestFakeMotionEvent(Display*, int, int, int, unsigned long);
static Display *d; static XImage *im; static XShmSegmentInfo si; static int W, H;
double now(void){ struct timespec t; clock_gettime(CLOCK_MONOTONIC,&t); return t.tv_sec*1e3+t.tv_nsec/1e6; }
int start(int *w,int *h){ d=XOpenDisplay(0); if(!d) return 0; int s=DefaultScreen(d); W=DisplayWidth(d,s); H=DisplayHeight(d,s);
  im=XShmCreateImage(d,DefaultVisual(d,s),DefaultDepth(d,s),ZPixmap,0,&si,W,H);
  si.shmid=shmget(IPC_PRIVATE,im->bytes_per_line*H,IPC_CREAT|0600); si.shmaddr=im->data=shmat(si.shmid,0,0); si.readOnly=False;
  XShmAttach(d,&si); XSync(d,0); shmctl(si.shmid,IPC_RMID,0); *w=W;*h=H; return 1; }
void grab(uint32_t *to){ XShmGetImage(d,DefaultRootWindow(d),im,0,0,AllPlanes); memcpy(to,im->data,(size_t)W*H*4); }
static int differ(const uint32_t *a,int *box){ const uint32_t *b=(uint32_t*)im->data; int n=0,x0=W,x1=-1,y0=H,y1=-1;
  for(int y=0;y<H;y++){ if(!memcmp(a+(size_t)y*W,b+(size_t)y*W,W*4)) continue;
    for(int x=0;x<W;x++) if((a[(size_t)y*W+x]^b[(size_t)y*W+x])&0xffffff){ n++; if(x<x0)x0=x; if(x>x1)x1=x; if(y<y0)y0=y; if(y>y1)y1=y; } }
  box[0]=x0;box[1]=y0;box[2]=x1;box[3]=y1; return n; }
// Until something wider than a caret differs from a; leaves the new screen in a. Gives the time, or -1.
double wait_change(uint32_t *a,int min_width,double until,int *box,int *count){
  do { XShmGetImage(d,DefaultRootWindow(d),im,0,0,AllPlanes); double t=now(); int n=differ(a,box);
       if(n && box[2]-box[0]+1>=min_width){ *count=n; memcpy(a,im->data,(size_t)W*H*4); return t; }
       struct timespec s={0,300000}; nanosleep(&s,0);
  } while(now()<until); return -1; }
void key(unsigned sym,int ctrl,int shift){ int c=XKeysymToKeycode(d,sym), k=XKeysymToKeycode(d,0xffe3), s=XKeysymToKeycode(d,0xffe1);
  if(ctrl)XTestFakeKeyEvent(d,k,1,0); if(shift)XTestFakeKeyEvent(d,s,1,0); XTestFakeKeyEvent(d,c,1,0); XTestFakeKeyEvent(d,c,0,0);
  if(shift)XTestFakeKeyEvent(d,s,0,0); if(ctrl)XTestFakeKeyEvent(d,k,0,0); XSync(d,0); }
void button(int b){ XTestFakeButtonEvent(d,b,1,0); XTestFakeButtonEvent(d,b,0,0); XSync(d,0); }
void move(int x,int y){ XTestFakeMotionEvent(d,-1,x,y,0); XSync(d,0); }
