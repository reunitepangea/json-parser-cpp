#pragma once
#include "json.hpp"
#include <cctype>
#include <cstdint>

enum class Kind { End, Word, Number, Text, Symbol }; //определяет тип токена
struct Token { //хранит всю информацию об одном найденном токене 
    Kind kind;
    string text;
    J value;
    int line, column;
    bool newline;
    [[noreturn]] void error(const string& message) const {
        throw std::runtime_error(std::to_string(line)+":"+std::to_string(column)+": "+message);
    }
};

class Lexer { //последовательное чтение исходного текста и выдача токенов 
    const string& src;
    size_t pos=0;
    int line=1, column=1;
    char peek(size_t n=0) const { return pos+n<src.size()?src[pos+n]:0; } \\смотрит на n символов вперед, не меняя текущую позицию 
    bool at(const string& s) const { return src.compare(pos,s.size(),s)==0; }
    char take() { //читает текущий символ, перемещает позицию вперед и обновляет номер стр и столб 
        char c=src.at(pos++);
        if (c=='\r' || c=='\n') {
            if (c=='\r' && peek()=='\n') ++pos;
            ++line;
            column=1;
        } else if ((c&0xc0)!=0x80) ++column;
        return c;
    }
    [[noreturn]] void fail(const string& s) const {  //останавливает работу с ошибкой 
        Token{Kind::End,"",{},line,column,false}.error(s);
    }
    static bool digit(char c) { return c>='0' && c<='9'; }
    static bool word(char c) { //проверяет может ли символ начинать или продолжать слоово 
        return std::isalpha((unsigned char)c) || c=='_' || c=='$' || (unsigned char)c>=128;
    }
    static int hex(char c) {
        if (digit(c)) return c-'0';
        if (c>='a' && c<='f') return c-'a'+10;
        if (c>='A' && c<='F') return c-'A'+10;
        return 16;
    }
    unsigned code(int count) { //читает заданное количество 16ричных цифр и преобразует в число
        unsigned n=0;
        while (count--) {
            if (hex(peek())==16) fail("ожидалась шестнадцатеричная цифра");
            n=n*16+hex(take());
        }
        return n;
    }
    void unicode(string& s,unsigned n) {
        if (n>=0xd800 && n<=0xdbff && at("\\u")) {
            take(); take();
            unsigned low=code(4);
            if (low<0xdc00 || low>0xdfff) fail("неправильная запись: ожидалась вторая часть кода UTF-16");
            n=0x10000+((n-0xd800)<<10)+(low-0xdc00);
        }
        if (n>=0xd800 && n<=0xdfff) fail("неполная запись: отсутствует вторая часть кода UTF-16");
        if (n<128) { s+=char(n); return; }
        if (n<2048) s+=char(0xc0|(n>>6));
        else {
            if (n<65536) s+=char(0xe0|(n>>12));
            else {
                s+=char(0xf0|(n>>18));
                s+=char(0x80|((n>>12)&63));
            }
            s+=char(0x80|((n>>6)&63));
        }
        s+=char(0x80|(n&63));
    }
    string readString() {
        char quote=take();
        string s;
        while (pos<src.size()) {
            char c=take();
            if (c==quote) return s;
            if (c=='\n' || c=='\r') fail("перенос строки внутри текста в кавычках");
            if (c!='\\') { s+=c; continue; }
            if (pos==src.size()) break;
            c=take();
            switch (c) {
                case 'n': s+='\n'; break;
                case 'r': s+='\r'; break;
                case 't': s+='\t'; break;
                case 'b': s+='\b'; break;
                case 'f': s+='\f'; break;
                case 'v': s+='\v'; break;
                case '0': if (digit(peek())) fail("неправильное специальное обозначение символа"); s+='\0'; break;
                case 'x': unicode(s,code(2)); break;
                case 'u': unicode(s,code(4)); break;
                case '\r': case '\n': break;
                default: if (digit(c)) fail("недопустимый код символа"); s+=c;
            }
        }
        fail("незакрытая строка");
    }
    string digits(int base) {
        string s;
        if (hex(peek())>=base) fail("ожидалась цифра");
        while (hex(peek())<base) {
            s+=take();
            if (peek()=='_') {
                take();
                if (hex(peek())>=base) fail("ошибка разделителя цифр");
            }
        }
        return s;
    }
    J number() {
        int base=at("0x")||at("0X")?16:at("0b")||at("0B")?2:at("0o")||at("0O")?8:10;
        string s;
        if (base!=10) {
            take(); take();
            uint64_t n=0;
            for (char c:digits(base)) {
                if (n>(UINT64_MAX-hex(c))/base) fail("слишком большое число");
                n=n*base+hex(c);
            }
            s=std::to_string(n);
        } else {
            if (peek()=='0' && (digit(peek(1)) || peek(1)=='_')) fail("лишний начальный ноль");
            s=peek()=='.'?"0":digits(10);
            if (peek()=='.') {
                take(); s+='.';
                s+=digit(peek())?digits(10):"0";
            }
            if (peek()=='E' || peek()=='e') {
                s+=take();
                if (peek()=='+' || peek()=='-') s+=take();
                s+=digits(10);
            }
        }
        if (peek()=='n' && s.find_first_of(".eE")==string::npos) {
            take(); return J(s);
        }
        if (word(peek()) || digit(peek())) fail("ошибка в числе");
        return J::number(s);
    }
    void skip() {
        while (pos<src.size()) {
            if (std::isspace((unsigned char)peek())) take();
            else if (at("//")) {
                while (pos<src.size() && peek()!='\r' && peek()!='\n') take();
            } else if (at("/*")) {
                take(); take();
                while (pos<src.size() && !at("*/")) take();
                if (pos==src.size()) fail("незакрытый комментарий");
                take(); take();
            } else break;
        }
    }
public:
    explicit Lexer(const string& input):src(input) {
        if (at("\xef\xbb\xbf")) pos=3;
    }
    Token next() {
        int before=line;
        skip();
        Token t{Kind::End,"",{},line,column,line!=before};
        if (pos==src.size()) return t;
        size_t start=pos;
        char c=peek();
        if (word(c)) {
            t.kind=Kind::Word;
            while (word(peek()) || digit(peek())) take();
        } else if (digit(c) || (c=='.' && digit(peek(1)))) {
            t.kind=Kind::Number;
            t.value=number();
        } else if (c=='"' || c==39) {
            t.kind=Kind::Text;
            t.value=readString();
        } else {
            static const char* symbols[]={">>>=","===","!==",">>>","<<=",">>=","**=",
                "&&=","||=","?" "?=","...","++","--","**","==","!=","<=",">=","&&","||",
                "??","<<",">>","+=","-=","*=","/=","%=","&=","|=","^=","=>","?."};
            t.kind=Kind::Symbol;
            for (string op:symbols) if (at(op)) {
                for (size_t i=0;i<op.size();++i) take();
                break;
            }
            if (pos==start) {
                if (string("(){}[];:,.?+-*/%&|^~!<>=").find(c)==string::npos)
                    fail("неизвестный символ");
                take();
            }
        }
        t.text=src.substr(start,pos-start);
        return t;
    }
};
