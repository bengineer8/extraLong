#include <vector>
#include <iostream>
#include <cstdint>

const char hexchars[] = "0123456789ABCDEF";
class extraLong{
    public:
        std::vector<uint64_t> val;

        extraLong (int64_t n){ val = {n}; }

        extraLong(){}

        bool isNeg(const std::vector<uint64_t>& v){ return v.size() > 0 && (v.back()>>63) == 1; }

        uint64_t ulongat(const std::vector<uint64_t>& v, int n){
           if(n > -1){
                if(v.size() > n) return v[n];
                if(isNeg(v)) return -1;
            }
            return 0;
        }

        uint64_t ulongat(const int64_t& N, int n){
            if(n > 0){
                if(N < 0) return -1;
                return 0;
            }
            return N;
        }

        void prune(std::vector<uint64_t>& v){
            for(int n = v.size()-1; n > 0 && ( (v[n] == 0 && v[n-1]>>63 == 0) || (v[n] == -1 && v[n-1]>>63 == 1) ); n--) v.pop_back();
        }

        extraLong addosub(const std::vector<uint64_t> &a, const std::vector<uint64_t> &b, bool sub){
            uint64_t mask;
            if(sub) mask = -1;
            else mask = 0;
            extraLong c;
            int maxleng = std::max(a.size(),b.size()) + 1;
            c.val.resize(maxleng);
            int n = 0;
            bool carry = sub;
            while(n < maxleng){
                uint64_t A = ulongat(a,n), B = mask^ulongat(b,n);
                bool nextCarry = (A > -1 - B);
                c.val[n] = A + B;
                if(carry){
                    c.val[n]++;
                    nextCarry |= c.val[n] == 0;
                }
                carry = nextCarry;
                n++;
            }
            prune(c.val);
            return c;
        }

        extraLong addosub(const std::vector<uint64_t> &a, int64_t b, bool sub){
            uint64_t mask;
            if(sub) mask = -1;
            else mask = 0;
            extraLong c;
            c.val.resize(a.size() + 1);
            int n = 0;
            bool carry = sub;
            while(n < c.val.size()){
                uint64_t A = ulongat(a,n), B = mask^ulongat(b,n);
                bool nextCarry = (A > -1 - B);
                c.val[n] = A + B;
                if(carry){
                    c.val[n]++;
                    nextCarry |= c.val[n] == 0;
                }
                carry = nextCarry;
                n++;
            }
            prune(c.val);
            return c;
        }

        void operator= (int64_t n){//this feels weird
            val.resize(1);
            val[0] = n;
        }

        extraLong operator+ (const extraLong &b){ return addosub(val,b.val,false); }

        extraLong operator+ (const int64_t b){ return addosub(val,b,false); }

        extraLong operator- (const extraLong &b){ return addosub(val,b.val,true); }

        extraLong operator- (const int64_t &b){ return addosub(val,b,true); }

        extraLong operator- (){ return addosub({0},val,true); }

        extraLong smallshiftlr(std::vector<uint64_t> v, int shift){//TODO make this more effecient
            extraLong N;
            if(shift > 0){//shift left
                N.val.resize(v.size() + 1);
                uint64_t ul1 = 0, ul2;
                for(int n = 0; n < N.val.size(); n++){
                    ul2 = ulongat(v,n)<<shift;
                    N.val[n] = ul2 | ul1;
                    ul1 = ulongat(v,n)>>(64 - shift);
                }
            } else if(shift < 0) {//shift right
                N.val.resize(v.size());
                for(int n = 0; n < N.val.size(); N.val[n++] = (ulongat(v,n)>>-shift) | (ulongat(v,n+1)<<(64 + shift)) );
            } else {
                N.val.resize(v.size());
                for(int n = 0; n < N.val.size();  N.val[n++] = v[n]);
            }
            prune(N.val);
            return N;
        }

        extraLong greatshiftlr(std::vector<uint64_t> v, int shift){//TODO make this more effecient
            int gshift;
            if(shift < 0){
                gshift = -((-shift)>>6);
            } else {
                gshift = shift>>6;
            }
            shift = shift%64;//for once, the default behavior with negatives is wanted
            extraLong N;
            if(gshift + int(v.size()) > 0){
                N.val.resize(v.size() + gshift);
                for(int n = 0; n < N.val.size(); N.val[n++] = ulongat(v,n - gshift));
            } else {
                if(isNeg(v)) N.val.push_back(-1);
                else N.val.push_back(0);
            }
            return smallshiftlr(N.val,shift);
        }

        extraLong operator<< (int shift){ return greatshiftlr(val,shift); }

        extraLong operator>> (int shift){ return greatshiftlr(val,-shift); }

        bool operator== (extraLong B){
            return val == B.val;
        }

        bool operator== (int64_t B){ return val.size() == 1 && val[0] == B; }
};

bool isNeg(extraLong N){ return N.val.size() > 0 && (N.val.back()>>63) == 1; }


int sign(const extraLong& N){
    if(isNeg(N)) return -1;
    return 1;
}


uint64_t ulongat(const extraLong& N, int n){
    if(n > -1){
        if(N.val.size() > n) return N.val[n];
        if(isNeg(N)) return -1;
    }
    return 0;
}

void printel(extraLong N){//prints the raw 2s compliment data in hex
    for(int n = N.val.size() - 1; n >= 0; n--){
        for(int x = 60; x >= 0; x-=4){
            printf("%c",hexchars[ (N.val[n]>>x)&15 ]);
        }
    }
    printf("\n");
}


//Hashing stuff
////////////////////////
uint64_t ROR(uint64_t i, int n){
    return (i>>n)|(i<<(64-n));
}

uint64_t blakeIV[8] = {0x6a09e667f3bcc908, 0xbb67ae8584caa73b, 0x3c6ef372fe94f82b, 0xa54ff53a5f1d36f1, 0x510e527fade682d1, 0x9b05688c2b3e6c1f, 0x1f83d9abfb41bd6b, 0x5be0cd19137e2179};

uint64_t blakeSig[10][16] = {
    {0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15},
    {14, 10, 4, 8, 9, 15, 13, 6, 1, 12, 0, 2, 11, 7, 5, 3},
    {11, 8, 12, 0, 5, 2, 15, 13, 10, 14, 3, 6, 7, 1, 9, 4},
    {7, 9, 3, 1, 13, 12, 11, 14, 2, 6, 5, 10, 4, 0, 15, 8},
    {9, 0, 5, 7, 2, 4, 10, 15, 14, 1, 11, 12, 6, 8, 3, 13},
    {2, 12, 6, 10, 0, 11, 8, 3, 4, 13, 7, 5, 15, 14, 1, 9},
    {12, 5, 1, 15, 14, 13, 4, 10, 0, 7, 6, 3, 9, 2, 8, 11},
    {13, 11, 7, 14, 12, 1, 3, 9, 5, 0, 15, 4, 8, 6, 2, 10},
    {6, 15, 14, 9, 11, 3, 0, 8, 12, 2, 13, 7, 1, 4, 10, 5},
    {10, 2, 8, 4, 7, 6, 1, 5, 15, 11, 9, 14, 3, 12, 13, 0}
};

void blakeMix(uint64_t& va, uint64_t& vb,uint64_t& vc,uint64_t& vd, uint64_t x, uint64_t y){
    va = va + vb + x;
    vd = ROR(vd ^ va,32);
    vc = vc + vd;
    vb = ROR(vb ^ vc,24);
    va = va + vb + y;
    vd = ROR(vd ^ va,16);
    vc = vc + vd;
    vb = (vb ^ vc, 63);
}

void blakecomp(uint64_t h[], uint64_t mchunk[], int t, bool last){
    uint64_t v[16];
    for(int n = 0; n < 8; n++) v[n] = h[n];
    for(int n = 0; n < 8; n++) v[n+8] = blakeIV[n];
    v[12] ^= t;//I don't plan on feeding in more than 2^32 bytes, so high word always 0
    if(last) v[14] ^= 0xFFFFFFFFFFFFFFFF;
    uint64_t m[16];
    for(int n = 0; n < 16; n++) m[n] = mchunk[n];
    for(int i = 0; i < 11; i++){
        uint64_t s[16];
        for(int n = 0; n < 16; n++) s[n] = blakeSig[i%10][n];
        blakeMix(v[0],v[4],v[8],v[12],m[s[0]],m[s[1]]);
        blakeMix(v[1],v[5],v[9],v[13],m[s[2]],m[s[3]]);
        blakeMix(v[2],v[6],v[10],v[14],m[s[4]],m[s[5]]);
        blakeMix(v[3],v[7],v[11],v[15],m[s[6]],m[s[7]]);

        blakeMix(v[0],v[5],v[10],v[15],m[s[8]],m[s[9]]);
        blakeMix(v[1],v[6],v[11],v[12],m[s[10]],m[s[11]]);
        blakeMix(v[2],v[7],v[8],v[13],m[s[12]],m[s[13]]);
        blakeMix(v[3],v[4],v[9],v[14],m[s[14]],m[s[15]]);
    }
    for(int n = 0; n < 8; n++) h[n] ^= v[n] ^ v[n+8];
}

uint64_t elhash(extraLong N){
    uint64_t h[8];
    int cbMessageLen = N.val.size();
    if(cbMessageLen&15 != 0) cbMessageLen += 16 - (cbMessageLen&15);//round up to a multiple of 16
    cbMessageLen = cbMessageLen<<7;
    for(int n = 0; n < 8; n++){
        h[n] = blakeIV[n];
    }
    h[0] ^= 0x01010008;
    int cBytesCompressed = 0;
    int cBytesReamaing = cbMessageLen;
    int index = 0;
    while(cBytesReamaing > 0){
        uint64_t mchunk[16];
        for(int n = 0; n < 16; n++) mchunk[n] = ulongat(N, n + index);//ulongat pads when accessing out of bounds
        index += 16;
        cBytesCompressed += 128;
        cBytesReamaing -= 128;
        blakecomp(h,mchunk,cBytesCompressed,cBytesReamaing > 128);
    }
    return h[0];
}

uint64_t elhash(extraLong N, int i){
    extraLong K;
    K.val.resize(N.val.size() + 1);
    for(int n = 0; n < N.val.size(); n++) K.val[n+1] = N.val[n];
    K.val[0] = i;
    return elhash(K);
}
////////////////////////
