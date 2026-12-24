#pragma once
#include "lexer.hpp"
#include <set>

class Parser {
    std::vector<Token> tokens;
    size_t pos=0;
    int depth=0, loops=0, switches=0, functions=0;
    std::map<string,bool> labels;
    const Token& current() const { return tokens[pos]; } //возвращает текущий токен не перемещая позицию
    bool at(const string& s) const { return current().text==s; } //проверяет совпадает ли текст текущего токена с переданной строкой
    bool end() const { return current().kind==Kind::End; } //проверяет достигнут ли конец исходного кода
    [[noreturn]] void fail(const string& s) const { current().error(s); } //сообщает о неправильном синтаксисе исходной программы 
    Token take() { //получает текущий токен и перемещает pos на следующий 
        if (end()) fail("неожиданный конец файла");
        return tokens[pos++];
    }
    bool eat(const string& s) { //проверяет наличие определенного токена и если есть забирает 
        if (!at(s)) return false;
        take(); return true;
    }
    void need(const string& s) { //проверяет что следующий токен должен быть определенным 
        if (!eat(s)) fail("ожидалось «"+s+"»");
    }
    struct Guard { //контроль глубины рекурсии 
        Parser& p;
        explicit Guard(Parser& parser):p(parser) {
            if (++p.depth>96) p.fail("слишком глубокая вложенность");
        }
        ~Guard() { --p.depth; }
    };
    void semicolon() { //проверяет правильно ли завершен оператор 
        if (!eat(";") && !end() && !at("}") && !current().newline) fail("ожидалась точка с запятой");
    }
    J identifier(bool property=false) { //проверка идентификаторов 
        static const std::set<string> reserved={
            "break","case","catch","class","const","continue","debugger","default","delete","do",
            "else","enum","export","extends","false","finally","for","function","if","import","in",
            "instanceof","let","new","null","return","super","switch","this","throw","true","try",
            "typeof","var","void","while","with","yield","await"};
        if (current().kind!=Kind::Word || (!property && reserved.count(current().text)))
            fail("ожидался идентификатор");
        return node("Identifier",{{"name",take().text}});
    }
    static bool target(const J& a) { //проверка допустимости левой части операции 
        if (kind(a)=="ParenthesizedExpression") return target(a["expression"]);
        return kind(a)=="Identifier" || kind(a)=="MemberExpression";
    }
    J constant() {
        Token t=take();
        if (t.text=="true" || t.text=="false") t.value=t.text=="true";
        J n=node("Literal",{{"raw",t.text},{"value",t.value}});
        if (t.kind==Kind::Number && t.value.isString()) n["bigint"]=true;
        return n;
    }

    J elements(bool holes=false) { //разбирает последовательности выражений внутри скобок 
        string close=holes?"]":")";
        J a=array();
        while (!eat(close)) {
            if (holes && eat(",")) { a.append(J()); continue; } \\обработка пропущенных элементов массива 
            if (eat("...")) a.append(node("SpreadElement",{{"argument",expression(2)}}));
            else a.append(expression(2));
            if (!eat(",")) { need(close); break; }
        }
        return a;
    }
    J object() { //разбор объектов 
        J props=array();
        while (!eat("}")) {
            if (eat("...")) props.append(node("SpreadElement",{{"argument",expression(2)}}));
            else {
                bool word=current().kind==Kind::Word;
                if (!word && current().kind!=Kind::Text && current().kind!=Kind::Number)
                    fail("ожидалось имя свойства");
                J key=word?identifier(true):constant();
                bool shorthand=!eat(":");
                if (!word && shorthand) fail("ожидалось двоеточие");
                J value=shorthand?key:expression(2);
                props.append(node("Property",{{"key",key},{"value",value},{"shorthand",shorthand}}));
            }
            if (!eat(",")) { need("}"); break; }
        }
        return node("ObjectExpression",{{"properties",props}});
    }
    J parameters() { //разбор параметров функции 
        J params=array();
        need("(");
        while (!eat(")")) {
            J id=identifier();
            if (eat("=")) id=node("AssignmentPattern",{{"left",id},{"right",expression(2)}});
            params.append(id);
            if (!eat(",")) { need(")"); break; }
        }
        return params;
    }
    J function(bool declaration, bool arrow=false) { //разбор функций 
        J id,params;
        if (arrow) {
            params=at("(")?parameters():one(identifier());
            if (current().newline) fail("перенос перед =>");
            need("=>");
        } else {
            if (declaration || !at("(")) id=identifier();
            params=parameters();
        }

        int oldLoops=loops, oldSwitches=switches;
        auto oldLabels=std::move(labels);
        labels.clear();
        loops=switches=0;
        ++functions;
        J body=arrow && !at("{")?expression(2):block();
        --functions;
        loops=oldLoops;
        switches=oldSwitches;
        labels=std::move(oldLabels);
        return node(arrow?"ArrowFunctionExpression":declaration?"FunctionDeclaration":"FunctionExpression",
                    {{"id",id},{"params",params},{"body",body}});
    }
    bool arrowAhead() const {
        if (current().kind==Kind::Word) return tokens[pos+1].text=="=>";
        if (!at("(")) return false;
        int level=0;
        for (size_t i=pos;i+1<tokens.size();++i) {
            if (tokens[i].text=="(") ++level;
            if (tokens[i].text==")" && --level==0) return tokens[i+1].text=="=>";
        }
        return false;
    }
    J primary() { //разбор основных выражений 
        if (current().kind==Kind::Number || current().kind==Kind::Text ||
            at("true") || at("false") || at("null")) return constant();
        if (eat("(")) {
            J e=expression();
            need(")");
            return node("ParenthesizedExpression",{{"expression",e}});
        }
        if (eat("[")) return node("ArrayExpression",{{"elements",elements(true)}});
        if (eat("{")) return object();
        if (eat("this")) return node("ThisExpression");
        if (eat("function")) return function(false);
        if (eat("new")) {
            J callee=members(primaryGuard(),false);
            J args=eat("(")?elements():array();
            return node("NewExpression",{{"callee",callee},{"arguments",args}});
        }
        return identifier();
    }
    J primaryGuard() { Guard guard(*this); return primary(); } //создает guard 
    J members(J a,bool calls) { //разбор цепочек обращений 
        for (int count=0;;++count) {
            if (count>128) fail("слишком длинная цепочка обращений");
            if (calls && eat("("))
                a=node("CallExpression",{{"callee",a},{"arguments",elements()}});
            else if (at(".") || at("[")) {
                bool computed=take().text=="[";
                J key=computed?expression():identifier(true);
                if (computed) need("]");
                a=node("MemberExpression",{{"object",a},{"property",key},{"computed",computed}});
            } else return a;
        }
    }
    J prefix() {
        static const std::set<string> unary={"+","-","!","~","typeof","void","delete","++","--"};
        if (unary.count(current().text)) {
            string op=take().text;
            bool update=op=="++" || op=="--";
            J arg=expression(16);
            if (update && !target(arg)) fail("недопустимый операнд "+op);
            return node(update?"UpdateExpression":"UnaryExpression",
                        {{"operator",op},{"prefix",true},{"argument",arg}});
        }
        J a=members(primary(),true);
        if (!current().newline && (at("++") || at("--"))) {
            if (!target(a)) fail("ожидалась переменная или свойство");
            return node("UpdateExpression",{{"operator",take().text},{"prefix",false},{"argument",a}});
        }
        return a;
    }
    static int priority(const string& op) { //таблица приоритетов 
        static const std::map<string,int> table={
            {",",1},{"=",2},{"+=",2},{"-=",2},{"*=",2},{"/=",2},{"%=",2},{"**=",2},
            {"&=",2},{"|=",2},{"^=",2},{"<<=",2},{">>=",2},{">>>=",2},{"&&=",2},{"||=",2},
            {"?" "?=",2},{"?",3},{"||",4},{"??",4},{"&&",5},{"|",6},{"^",7},{"&",8},
            {"==",9},{"!=",9},{"===",9},{"!==",9},{"<",10},{">",10},{"<=",10},{">=",10},
            {"in",10},{"instanceof",10},{"<<",11},{">>",11},{">>>",11},{"+",12},{"-",12},
            {"*",13},{"/",13},{"%",13},{"**",15}};
        auto it=table.find(op);
        return it==table.end()?0:it->second;
    }
    static bool conflict(const string& op,const J& child) {
        string c=child["operator"].asString();
        return (op=="??" && (c=="&&" || c=="||")) || (c=="??" && (op=="&&" || op=="||"));
    }
    J expression(int minimum=1,bool allowIn=true) {
        Guard guard(*this);
        J a=minimum<=2 && arrowAhead()?function(false,true):prefix();
        for (int count=0;;++count) {
            string op=current().text;
            int p=priority(op);
            if (p<minimum || (!allowIn && op=="in")) return a;
            if (count>128) fail("слишком длинное выражение");
            if (p==2 && !target(a)) fail("недопустимая левая часть присваивания");
            if (op=="**" && kind(a)=="UnaryExpression") fail("заключите унарное выражение в скобки");
            take();
            if (p==3) {
                J yes=expression(2);
                need(":");
                J no=expression(2,allowIn);
                a=node("ConditionalExpression",{{"test",a},{"consequent",yes},{"alternate",no}});
                continue;
            }
            //присваивание и степень группируются справа остальные операции слева
            J b=expression((p==2 || op=="**")?p:p+1,allowIn);
            if (conflict(op,a) || conflict(op,b)) fail("для сочетания ?? с && или || нужны скобки");
            if (p==1) {
                J seq=one(a);
                seq.append(b);
                a=node("SequenceExpression",{{"expressions",seq}});
            } else a=node(p==2?"AssignmentExpression":"BinaryExpression",
                          {{"operator",op},{"left",a},{"right",b}});
        }
    }
    bool declarationStart() const { return at("var") || at("let") || at("const"); } //проверка начинается ли объявление переменной 
    J declaration(bool inFor=false) { //разбор объявления переменной 
        string mode=take().text;
        J ds=array();
        do {
            J id=identifier(), init;
            if (eat("=")) init=expression(2,!inFor);
            else if (mode=="const" && !(inFor && (at("in") || at("of"))))
                fail("для const требуется начальное значение");
            ds.append(node("VariableDeclarator",{{"id",id},{"init",init}}));
        } while (eat(","));
        return node("VariableDeclaration",{{"kind",mode},{"declarations",ds}});
    }
    J condition() { //разбор условий 
        need("(");
        J test=expression();
        need(")");
        return test;
    }
    J block() { //разбор блока 
        need("{");
        J body=array();
        while (!eat("}")) {
            if (end()) fail("незакрытый блок");
            body.append(statement());
        }
        return node("BlockStatement",{{"body",body}});
    }
    J loopBody() { //разбор тела цикла 
        ++loops;
        J body=statement();
        --loops;
        return body;
    }
    J forStatement() { //разбор цикла for 
        need("(");
        J init,test,update;
        bool decl=declarationStart();
        if (decl) init=declaration(true);
        else if (!at(";")) init=expression(1,false);
        if (at("in") || at("of")) {
            if (decl) {
                const J& ds=init["declarations"];
                if (ds.size()!=1 || !ds[0]["init"].isNull()) fail("ожидалась одна переменная без значения");
            } else if (!target(init)) fail("ожидалась переменная цикла");
            bool of=take().text=="of";
            J right=expression(of?2:1);
            need(")");
            return node(of?"ForOfStatement":"ForInStatement",
                        {{"left",init},{"right",right},{"body",loopBody()}});
        }
        need(";");
        if (!at(";")) test=expression();
        need(";");
        if (!at(")")) update=expression();
        need(")");
        return node("ForStatement",{{"init",init},{"test",test},{"update",update},{"body",loopBody()}});
    }
    J choose() {
        J test=condition(),cases=array();
        need("{");
        ++switches;
        bool seenDefault=false;
        while (!eat("}")) {
            J label,body=array();
            if (eat("case")) label=expression();
            else {
                if (seenDefault) fail("повторный default или пропущена метка");
                need("default");
                seenDefault=true;
            }
            need(":");
            while (!at("case") && !at("default") && !at("}")) body.append(statement());
            cases.append(node("SwitchCase",{{"test",label},{"consequent",body}}));
        }
        --switches;
        return node("SwitchStatement",{{"discriminant",test},{"cases",cases}});
    }
    J statement() { //разбор инструкций 
        Guard guard(*this);
        if (eat(";")) return node("EmptyStatement");
        if (at("{")) return block();
        if (declarationStart()) {
            J d=declaration();
            semicolon();
            return d;
        }
        if (eat("function")) return function(true);
        if (eat("if")) {
            J test=condition(),yes=statement(),no;
            if (eat("else")) no=statement();
            return node("IfStatement",{{"test",test},{"consequent",yes},{"alternate",no}});
        }
        if (eat("switch")) return choose();
        if (eat("for")) return forStatement();
        if (eat("while")) {
            J test=condition();
            return node("WhileStatement",{{"test",test},{"body",loopBody()}});
        }
        if (eat("do")) {
            J body=loopBody();
            need("while");
            J test=condition();
            eat(";");
            return node("DoWhileStatement",{{"test",test},{"body",body}});
        }
        if (at("return")) {
            if (!functions) fail("return вне функции");
            take();
            J e;
            if (!current().newline && !end() && !at("}") && !at(";")) e=expression();
            semicolon();
            return node("ReturnStatement",{{"argument",e}});
        }
        if (at("break") || at("continue")) {
            Token op=take();
            bool next=op.text=="continue";
            J label;
            if (!current().newline && current().kind==Kind::Word) {
                string name=current().text;
                if (!labels.count(name) || (next && !labels.at(name))) fail("Недопустимая метка");
                label=identifier();
            } else if (!loops && (next || !switches)) op.error("Недопустимый переход "+op.text);
            semicolon();
            return node(next?"ContinueStatement":"BreakStatement",{{"label",label}});
        }
        if (current().kind==Kind::Word && tokens[pos+1].text==":") {
            string name=current().text;
            if (labels.count(name)) fail("метка уже определена");
            J label=identifier();
            need(":");
            labels[name]=at("for") || at("while") || at("do");
            J body=statement();
            labels.erase(name);
            return node("LabeledStatement",{{"label",label},{"body",body}});
        }
        J e=expression();
        semicolon();
        return node("ExpressionStatement",{{"expression",e}});
    }
public:
    explicit Parser(const string& input) {
        Lexer lexer(input);
        do { tokens.push_back(lexer.next()); } while (tokens.back().kind!=Kind::End);
    }
    J parse() {
        J body=array(); //массив для инструкций 
        while (!end()) body.append(statement());
        return node("Program",{{"body",body}});
    }
};
