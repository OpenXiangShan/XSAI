#include <klib.h>
#include "evu_mxint4.h"
#define ALIGN __attribute__((aligned(64)))
#include "mxint4_samples.h"

enum { GROUPS = 32, OUTPUTS = 4 };
static struct { uint32_t guard0[16]; float f[4]; uint32_t guard1[16]; } out ALIGN;
static struct { uint16_t guard0[32], bf[4], guard1[32]; } narrow ALIGN;
static uint32_t observed[32][4] ALIGN;
static xv_mxi4_payload observed_a[32] ALIGN;
static uint8_t observed_scale[32] ALIGN;

static int equal(const uint8_t *a, const uint8_t *b, size_t n) {
  for (size_t i = 0; i < n; i++) if (a[i] != b[i]) return 0;
  return 1;
}

static int projection(unsigned row, enum xv_mxi4_path request, int diag) {
  xv_mxi4_observer obs = {0};
  if (diag) {
    obs.prefix = observed[0];
    obs.activation = observed_a;
    obs.scale = observed_scale;
  } else if (row == 0) {
    obs.timed = 1;
  }
  out.guard0[15] = out.guard1[0] = 0xcafebabe;
  narrow.guard0[31] = narrow.guard1[0] = 0x5aa5;
  XV_CSR_WRITE(XV_EFFLAGS,0);
  __asm__ volatile ("fsflags zero" ::: "memory");
  uint64_t t = xv_mxi4_cycles();
  int path = xv_mxi4_project(ref_a_bf16[row],1024,ref_w_packed[0],ref_w_scale[0],
                             OUTPUTS,out.f,narrow.bf,request,(diag || obs.timed) ? &obs : NULL);
  uint64_t dt = xv_mxi4_cycles() - t;
  if (path < 1) return 1;
  int expected = request != XV_MXI4_AUTO ? request :
      (XV_CSR_READ(XV_EVCAP)&XV_CAP_MATRIX_OPERANDS) ? XV_MXI4_VRF_CARRY : XV_MXI4_SCALAR;
  if (path != expected) return 2;
  if (diag) {
    for (unsigned g = 0; g < GROUPS; g++) {
      if (observed_scale[g] != ref_a_scale[row][g] ||
          !equal(observed_a[g].bytes,ref_a_packed[row][g],16)) {
        printf("bad encode g=%d scale=%d want=%d byte0=%x want=%x\n",g,observed_scale[g],
               ref_a_scale[row][g],observed_a[g].bytes[0],ref_a_packed[row][g][0]); return 3;
      }
      for (unsigned n = 0; n < OUTPUTS; n++) if (observed[g][n] != ref_prefix[row][g][n]) {
        printf("bad prefix r=%d g=%d n=%d got=%x want=%x\n",row,g,n,
               observed[g][n],ref_prefix[row][g][n]); return 4;
      }
    }
  }
  uint32_t words[OUTPUTS];
  for (unsigned n = 0; n < OUTPUTS; n++) {
    xv_mxi4_word f = {.value=out.f[n]};
    words[n] = f.bits;
    if (f.bits != ref_prefix[row][31][n] || narrow.bf[n] != ref_bf16[row][n]) return 5;
  }
  if (out.guard0[15]!=0xcafebabe || out.guard1[0]!=0xcafebabe ||
      narrow.guard0[31]!=0x5aa5 || narrow.guard1[0]!=0x5aa5) return 6;
  unsigned flags = XV_CSR_READ(XV_EFFLAGS);
  if (flags != 1 || XV_CSR_READ(XV_EVXSAT)) return 7;
  printf("[MXI4] row=%d path=%d diag=%d prof=%d cycles=%d flags=%d fp32=%x,%x,%x,%x bf16=%x,%x,%x,%x\n",
      row,path,diag,obs.timed,(unsigned)dt,flags,words[0],words[1],words[2],words[3],
      narrow.bf[0],narrow.bf[1],narrow.bf[2],narrow.bf[3]);
  if (obs.timed)
    printf("[MXI4-PHASE] path=%d first=%d,%d,%d total=%d,%d,%d,%d\n",path,
        (unsigned)obs.first[0],(unsigned)obs.first[1],(unsigned)obs.first[2],
        (unsigned)obs.phase[0],(unsigned)obs.phase[1],(unsigned)obs.phase[2],(unsigned)obs.phase[3]);
  return 0;
}

static int boundaries(void) {
  static uint16_t x[33] ALIGN, act[33] ALIGN;
  static xv_mxi4_payload weight[2] ALIGN;
  static uint8_t ws[2];
  /* Independent ties and scale threshold, plus the smallest BF16. */
  const uint16_t ties[] = {0x40e0,0x4020,0x4060,0xc020,0xc060,0x0001};
  xv_mxi4_payload encoded;
  uint8_t scale;
  if (xv_mxi4_pack(ties,6,&encoded,&scale) || scale != 127 ||
      encoded.bytes[0]!=0x27 || encoded.bytes[1]!=0xe4 || encoded.bytes[2]!=0x0c) return 10;
  if (xv_mxi4_scale(0x40e1) != 128 || xv_mxi4_scale(1)!=0 || xv_mxi4_scale(0)!=127) return 11;
  for (unsigned col=0; col<4; col++) for (unsigned g=0; g<32; g++) {
    if (xv_mxi4_pack(ref_w_bf16[col]+32*g,32,&encoded,&scale) || scale!=ref_w_scale[col][g] ||
        !equal(encoded.bytes,ref_w_packed[col][g].bytes,16)) return 12;
  }
  for (unsigned i=0; i<33; i++) {
    x[i] = ties[i%6]; act[i] = 0x3f80;
  }
  const unsigned sizes[] = {0,1,31,32,33};
  for (unsigned i=0; i<sizeof(sizes)/sizeof(sizes[0]); i++) {
    unsigned k = sizes[i];
    for (unsigned j=0; j<k; j+=32) xv_mxi4_pack(act+j,k-j>32?32:k-j,&weight[j/32],&ws[j/32]);
    if (xv_mxi4_project(x,k,weight,ws,1,out.f,narrow.bf,XV_MXI4_SCALAR,NULL)<0) return 13;
    float f=out.f[0]; uint16_t bf=narrow.bf[0];
    if (xv_mxi4_project(x,k,weight,ws,1,out.f,narrow.bf,XV_MXI4_AUTO,NULL)<0 ||
        out.f[0]!=f || narrow.bf[0]!=bf || (!k && bf)) return 14;
  }
  /* A zero group uses UE8M0=127; tiny nonzero uses UE8M0=0. */
  xv_mxi4_observer obs = {.activation=&encoded,.scale=&scale};
  for (unsigned i=0;i<32;i++) x[i]=0;
  for (unsigned i=0;i<2;i++) {
    x[31]=i;
    if (xv_mxi4_project(x,32,weight,ws,1,out.f,narrow.bf,XV_MXI4_AUTO,&obs)<0 ||
        scale!=(i ? 0 : 127) || narrow.bf[0] || encoded.bytes[15]) return 15;
  }
  out.f[0]=37; narrow.bf[0]=0x1234;
  const uint16_t bad[] = {0x7f80,0xffc1};
  for (unsigned i=0; i<2; i++) {
    x[32]=bad[i];
    if (xv_mxi4_project(x,33,weight,ws,1,out.f,narrow.bf,XV_MXI4_AUTO,NULL)!=-1 ||
        out.f[0]!=37 || narrow.bf[0]!=0x1234) return 16;
    scale=93; encoded.bytes[0]=0x56;
    if (xv_mxi4_pack(x+32,1,&encoded,&scale)!=-1 || scale!=93 || encoded.bytes[0]!=0x56) return 17;
  }
  x[32]=0; ws[1]=255;
  if (xv_mxi4_project(x,33,weight,ws,1,out.f,narrow.bf,XV_MXI4_AUTO,NULL)!=-1 ||
      out.f[0]!=37 || narrow.bf[0]!=0x1234) return 18;
  /* AUTO must also handle N above the four-seed register tile. */
  xv_mxi4_payload ones[5] ALIGN;
  uint8_t scales[5];
  float wide[5] ALIGN;
  uint16_t small[5] ALIGN;
  x[0]=0x3f80;
  for (unsigned i=0;i<5;i++) xv_mxi4_pack(x,1,&ones[i],&scales[i]);
  if (xv_mxi4_project(x,1,ones,scales,5,wide,small,XV_MXI4_AUTO,NULL)<0) return 19;
  for (unsigned i=0;i<5;i++) if (wide[i]!=1 || small[i]!=0x3f80) return 19;
  return 0;
}

__attribute__((used,noinline)) static int run_mxi4(void) {
  int err = boundaries();
  if (err) { printf("MXI4 bounds fail %d\n",err); return err; }
  int native = (XV_CSR_READ(XV_EVCAP)&XV_CAP_MATRIX_OPERANDS) != 0;
  for (int p = 0; p < (native ? 3 : 1); p++) {
    enum xv_mxi4_path path = p==2 ? XV_MXI4_MEMORY : p==1 ? XV_MXI4_VRF : XV_MXI4_AUTO;
    for (int diag=1; diag>=0; --diag) for (unsigned r=0; r<2; r++) {
      err = projection(r,path,diag);
      if (err) { printf("MXI4 projection fail row=%d path=%d diag=%d err=%d\n",r,path,diag,err); return 20+err; }
    }
  }
  printf("[MXI4] PASS K=1024 G=32 N=4 rows=2 native=%d\n",native);
  return 0;
}

__attribute__((naked)) int main(void) {
  __asm__ volatile ("li t0,0x2002200\ncsrs mstatus,t0\nli t0,9\ncsrw 0xbc8,t0\ntail run_mxi4");
}
