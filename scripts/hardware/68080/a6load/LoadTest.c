/* A6Load 1.0. Local, single-process diagnostic for AmigaOS 3+ / 68020+.
   No device-level disk access, interrupt hooks, networking or assembler. */
#include <stdint.h>
#include <stdio.h>
#include <string.h>

#include <exec/execbase.h>
#include <exec/memory.h>
#include <devices/timer.h>
#include <dos/dos.h>
#include <proto/dos.h>
#include <proto/exec.h>
#include <proto/timer.h>

#define S(x) ((CONST_STRPTR)(x))
#define MIB 1048576UL
#define BLOCK (256UL*1024)
#define FAST_RESERVE (32UL*MIB)
#define DISK_RESERVE (128UL*MIB)
#define U(x) ((unsigned long)(x))
enum Mode { QUICK, QUICKCHECK, MEMORY, LOGGED, PREP, READBACK, DISK, MIXED };
static const char *names[]={"Quick","QuickCheck","Memory","Logged","Prep","Read","Disk","Mixed",NULL};
static const char *dirs[]={"A6Quick","A6Check","RAM:A6Memory","A6Logged","A6Data","RAM:A6Read","A6Disk","A6Mixed"};

struct Device *TimerBase;
static enum Mode mode;
static unsigned minutes=65, files=240;
static ULONG memsize, stream=32*MIB;
static ULONG *area, *buffer;
static struct MsgPort *port;
static struct TimeRequest *request;
static uint64_t origin, now, last, next_emit, limit, next_write;
static ULONG hz, sweep, batch, generation, index_no, offset;
static uint64_t ram_k, read_k, written_k;
static uint64_t sample_at, ram_base, read_base, written_base, worst_gap;
static const char *slow_phase="none";
static char report[64], detail[192], target[64]="none";
static const char *phase="init";
static int status, reporting;
static ULONG minfast=~0UL, minchip=~0UL;
static struct DateStamp initial;

static uint64_t ticks(ULONG *rate) {
    struct EClockVal t;
    *rate=ReadEClock(&t);
    return ((uint64_t)t.ev_hi<<32)|t.ev_lo;
}
static ULONG millis(uint64_t a) { return (ULONG)((a*1000)/hz); }

static int append(const char *text, int first) {
    BPTR h=Open(S(report),first?MODE_NEWFILE:MODE_OLDFILE);
    if(!h) return 0;
    LONG n=(LONG)strlen(text);
    int ok=(first||Seek(h,0,OFFSET_END)!=-1) && Write(h,(APTR)text,n)==n && Flush(h);
    if(!Close(h)) ok=0;
    return ok;
}
static ULONG rate_k(uint64_t amount, ULONG dt) {
    return dt ? (ULONG)((amount*1000)/dt) : 0;
}
static int emit(const char *event) {
    char row[800];
    struct DateStamp d;
    DateStamp(&d);
    ULONG f=AvailMem(MEMF_FAST), c=AvailMem(MEMF_CHIP);
    if(f<minfast) minfast=f;
    if(c<minchip) minchip=c;
    LONG ds=(d.ds_Days-initial.ds_Days)*86400L*TICKS_PER_SECOND+
        (d.ds_Minute-initial.ds_Minute)*60L*TICKS_PER_SECOND+d.ds_Tick-initial.ds_Tick;
    ULONG elapsed=millis(now-origin);
    ULONG dt=millis(now-sample_at);
    sprintf(row,"%s,%s,%ld,%02ld:%02ld:%02ld.%02ld,%lu,%ld,%08lx%08lx,%lu,%u,%u,%s,%s,%lu,%lu,%lu,%lu,%lu,%lu,%lu,%lu,%lu,%lu,%lu,%lu,%lu,%lu,%lu,%lu,%lu,%lu,%s,%s\n",
        names[mode],event,(long)d.ds_Days,(long)d.ds_Minute/60,(long)d.ds_Minute%60,
        (long)d.ds_Tick/TICKS_PER_SECOND,(long)(d.ds_Tick%TICKS_PER_SECOND)*100/TICKS_PER_SECOND,
        U(elapsed),(long)ds*20L,U(now>>32),U(now),U(hz),(unsigned)SysBase->VBlankFrequency,
        minutes,phase,target,U(offset),U(sweep),U(batch),U(generation),U(memsize),
        U(f),U(AvailMem(MEMF_FAST|MEMF_LARGEST)),U(c),U(minfast),U(minchip),
        U(ram_k),U(written_k),U(read_k),U(index_no),
        U(rate_k(ram_k-ram_base,dt)),U(rate_k(written_k-written_base,dt)),
        U(rate_k(read_k-read_base,dt)),U(millis(worst_gap)),slow_phase,detail);
    sample_at=now;
    ram_base=ram_k;
    read_base=read_k;
    written_base=written_k;
    worst_gap=0;
    slow_phase="none";
    printf("%02ld:%02ld:%02ld +%lus %s %s %s at %lu fast %lu MiB %s\n",
        (long)d.ds_Minute/60,(long)d.ds_Minute%60,(long)d.ds_Tick/TICKS_PER_SECOND,
        U(elapsed/1000),event,phase,target,U(offset),U(f/MIB),detail);
    fflush(stdout);
    if(!reporting || !append(row,0)) {
        puts("Report write failed. The run is incomplete.");
        status=20;
        reporting=0;
        return 0;
    }
    next_emit=now+10ULL*hz;
    /* Keep report overhead out of the largest operation gap. */
    ULONG ignored;
    uint64_t after=ticks(&ignored);
    if(after>=now && ignored==hz) last=after;
    return 1;
}
static int fail(const char *reason, LONG code) {
    if(!status) {
        ULONG rate;
        now=ticks(&rate);
        status=20;
        if(!detail[0]) sprintf(detail,"%s code=%ld",reason,(long)code);
        emit("FAIL");
    }
    return 0;
}
static int check(int force) {
    ULONG rate;
    now=ticks(&rate);
    if(rate!=hz || now<last || now-last>600ULL*hz)
        return fail("EClock discontinuity or pause over 600s",rate);
    if(now-last>worst_gap) {
        worst_gap=now-last;
        slow_phase=phase;
    }
    last=now;
    if(SetSignal(0,SIGBREAKF_CTRL_C)&SIGBREAKF_CTRL_C) {
        status=5;
        emit("STOP");
        return 0;
    }
    if(force||now>=next_emit) return emit(force?"BEGIN":"SAMPLE");
    return 1;
}

/* Index-dependent 32-bit pattern. Odd multipliers and xor shifts are
   bijective. Each word in a sweep has a distinct expected value. */
static inline ULONG pattern(ULONG i, ULONG seed) {
    ULONG x=i+seed*0x9e3779b9UL;
    x=(x^(x>>16))*0x7feb352dUL;
    return x^(x>>15);
}
static void fill(volatile ULONG *p, ULONG count, ULONG seed) {
    ULONG i=offset/4;
    for(ULONG n=0;n<count/4;n++) p[n]=pattern(i+n,seed);
}
static int verify(const volatile ULONG *p, ULONG count, ULONG seed) {
    ULONG i=offset/4;
    for(ULONG n=0;n<count/4;n++) {
        ULONG want=pattern(i+n,seed), got=p[n];
        if(got!=want) {
            unsigned shift=24;
            while(shift && !(((want^got)>>shift)&255)) shift-=8;
            offset+=4*n+3-shift/8;
            sprintf(detail,"expected=%02lx actual=%02lx xor=%02lx word=%08lx/%08lx seed=%08lx",
                U((want>>shift)&255),U((got>>shift)&255),U(((want^got)>>shift)&255),
                U(want),U(got),U(seed));
            return 0;
        }
    }
    return 1;
}
static int memory_pass(int writing) {
    phase=writing?"fill":"verify";
    strcpy(target,"FastRAM");
    index_no=0;
    for(offset=0;offset<memsize;offset+=BLOCK) {
        if(!check(0)) return 0;
        if(writing) fill(area+offset/4,BLOCK,sweep);
        else if(!verify(area+offset/4,BLOCK,sweep)) return fail("RAM mismatch",0);
        ram_k+=BLOCK/1024;
    }
    return check(0);
}
static int disk_space(void) {
    struct InfoData __attribute__((aligned(4))) info;
    BPTR lock=Lock(S(dirs[mode]),ACCESS_READ);
    if(!lock) return fail("directory lock",IoErr());
    LONG ok=Info(lock,&info), err=IoErr();
    UnLock(lock);
    if(!ok) return fail("volume info",err);
    if(info.id_DiskState!=ID_VALIDATED || info.id_NumBlocks<=info.id_NumBlocksUsed ||
       info.id_NumBlocksUsed<0 || info.id_BytesPerBlock<=0 ||
       (uint64_t)(info.id_NumBlocks-info.id_NumBlocksUsed)*info.id_BytesPerBlock<DISK_RESERVE)
        return fail("need validated volume with 128 MiB free",info.id_DiskState);
    return 1;
}
static int corpus(int writing) {
    phase=writing?"write":"read";
    const char *dir=dirs[mode==READBACK?PREP:mode==QUICKCHECK?QUICK:mode];
    if(writing && !disk_space()) return 0;
    for(index_no=0;index_no<=files;index_no++) {
        ULONG length=index_no?((index_no-1)%16+1)*4096UL:stream;
        ULONG seed=0x5a000000UL+generation*256+index_no;
        sprintf(target,"%s/F%03lu.bin",dir,U(index_no));
        offset=0;
        if(!check(writing && !index_no)) return 0;
        BPTR h=Open(S(target),writing?MODE_NEWFILE:MODE_OLDFILE);
        if(!h) return fail("open",IoErr());
        const char *problem=NULL;
        LONG err=0;
        while(offset<length) {
            ULONG n=length-offset>BLOCK?BLOCK:length-offset;
            if(offset && !check(0)) break;
            if(writing) {
                fill(buffer,n,seed);
                LONG w=Write(h,buffer,n);
                if(w!=(LONG)n) {err=IoErr();problem="short write";break;}
                written_k+=n/1024;
            } else {
                memset(buffer,0xa5,n);
                LONG got=Read(h,buffer,n);
                if(got!=(LONG)n) {err=IoErr();problem="short read";break;}
                read_k+=n/1024;
                if(!verify(buffer,n,seed)) {problem="data mismatch";break;}
            }
            offset+=n;
        }
        if(!status && !problem) {
            if(writing) {
                if(!Flush(h)) {err=IoErr();problem="flush";}
            } else {
                LONG tail=Read(h,buffer,1);
                if(tail) {err=tail<0?IoErr():tail;problem="expected EOF";}
            }
        }
        if(!Close(h) && !problem) {err=IoErr();problem="close";}
        if(status) return 0;
        if(problem) return fail(problem,err);
    }
    index_no=files;
    if(!writing) batch++;
    return check(0);
}
static void run(void) {
    const char *header="mode,event,day,local,elapsed_ms,wall_ms,eclock_hex,eclock_hz,vblank_nominal_hz,minutes,phase,target,offset_bytes,sweep,reads_complete,generation,arena_bytes,fast_free,fast_largest,chip_free,fast_min,chip_min,ram_KiB,write_KiB,read_KiB,file_index,ram_KiBs,write_KiBs,read_KiBs,max_gap_ms,gap_phase,detail\n";
    int small=mode==QUICK || mode==QUICKCHECK;
    int use_memory=mode==MEMORY || mode==LOGGED || mode==MIXED || mode==QUICK;
    int use_disk=mode!=MEMORY && mode!=LOGGED;
    int writable=mode==QUICK || mode==PREP || mode==DISK || mode==MIXED;
    if(small) {files=16;stream=MIB;}
    memsize=use_memory?(small?2:128)*MIB:0;
    generation=writable?0:1;
    status=20;
    DateStamp(&initial);
    now=last=sample_at=origin=ticks(&hz);
    if(!hz) {puts("EClock unavailable");return;}
    limit=origin+60ULL*minutes*hz;
    BPTR dir=CreateDir(S(dirs[mode]));
    if(!dir) {
        printf("Cannot create %s (IoErr %ld). Keep earlier results and use a fresh drawer.\n",
            dirs[mode],(long)IoErr());
        return;
    }
    UnLock(dir);
    sprintf(report,"%s/Report.csv",dirs[mode]);
    printf("A6Load 1.0 %s. Report %s. Ctrl-C to stop.\n",names[mode],report);
    if(!append(header,1)) {puts("Cannot start report");return;}
    reporting=1;
    status=0;
    if(!emit("START")) return;
    if(AvailMem(MEMF_FAST)<memsize+BLOCK+FAST_RESERVE) {
        fail("insufficient Fast RAM",0);return;
    }
    if(memsize) area=AllocMem(memsize,MEMF_FAST);
    if(use_disk) buffer=AllocMem(BLOCK,MEMF_FAST);
    if((memsize&&!area)||(use_disk&&!buffer)) {fail("allocation failed",0);return;}
    phase="ready";
    if(!check(1)) return;
    do {
        if(use_memory) {
            sweep++;
            if(!memory_pass(1)) return;
        }
        if(use_disk) {
            int update=writable && now>=next_write;
            if(update) {
                generation++;
                next_write=now+240ULL*hz;
                if(!corpus(1) || !emit("WRITTEN")) return;
            }
            if(!corpus(0)) return;
            if(update && !emit("READ_OK")) return;
        }
        if(use_memory && !memory_pass(0)) return;
        if(!check(0)) return;
    } while(minutes && now<limit);
    phase="finished";
    emit("COMPLETE");
}
int main(int argc,char **argv) {
    int m=0;
    if(argc<2 || argc>3) goto usage;
    while(names[m] && strcmp(names[m],argv[1])) m++;
    if(!names[m]) goto usage;
    mode=(enum Mode)m;
    if(mode==QUICK || mode==QUICKCHECK || mode==PREP) {
        if(argc!=2) goto usage;
        minutes=0;
    } else if(argc==3) {
        const char *digit=argv[2];
        minutes=0;
        while(*digit) {
            if(*digit<'0'||*digit>'9'||digit-argv[2]>=2) goto usage;
            minutes=minutes*10+(*digit++-'0');
        }
        if(minutes<1||minutes>90) goto usage;
    }
    status=20;
    port=CreateMsgPort();
    if(port) request=(struct TimeRequest *)CreateIORequest(port,sizeof(*request));
    if(request && !OpenDevice(S(TIMERNAME),UNIT_MICROHZ,(struct IORequest *)request,0)) {
        TimerBase=request->tr_node.io_Device;
        run();
        if(area) FreeMem(area,memsize);
        if(buffer) FreeMem(buffer,BLOCK);
        CloseDevice((struct IORequest *)request);
    } else puts("Cannot open timer.device");
    if(request) DeleteIORequest((struct IORequest *)request);
    if(port) DeleteMsgPort(port);
    return status;
usage:
    printf("Invalid arguments (%d):",argc-1);
    for(int i=1;i<argc;i++) printf(" [%s]",argv[i]);
    puts("");
    puts("LoadTest Quick | QuickCheck | Prep");
    puts("LoadTest Memory | Logged | Read | Disk | Mixed  [minutes 1-90, default 65]");
    return 20;
}
