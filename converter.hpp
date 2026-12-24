#pragma once
#include "json.hpp"
// Второй проход переводит дерево синтаксиса в понятия из PDF.
string typeOf(const J& n) { //определяет тип данных узла 
    for (auto k : {"constant-type","result-type","variable-type","assignment-type"})
        if (n[k].isString()) return n[k].asString();
    return "dynamic";
}
string common(const J& a, const J& b) { //сравнивает типы двух узлов 
    return typeOf(a) == typeOf(b) ? typeOf(a) : "dynamic";
}
const std::map<string,string> ops = {
    {"+","sum"},{"-","difference"},{"*","product"},{"/","quotient"},
    {"%","modulo"},{"**","power"},{"==","equals"},{"===","equals"},
    {"!=","not-equal"},{"!==","not-equal"},{"<","less"},{"<=","less-or-equal"},
    {">","greater"},{">=","greater-or-equal"},{"&&","logical-and"},
    {"||","logical-or"},{"??","nullish-coalescing"},{"&","bitwise-and"},
    {"|","bitwise-or"},{"^","bitwise-xor"},{"<<","bitwise-shift-left"},
    {">>","arithmetic-bitwise-shift-right"},{">>>","logic-bitwise-shift-right"},
    {"in","in"},{"instanceof","instanceof"}
};
string result(const string& op, const J& left, const J& right) { //определяет предполагаемый тип результата 
    string a = typeOf(left), b = typeOf(right);
    if (op.empty()) return b;
    if (op=="&&" || op=="||" || op=="??") return common(left,right);
    if (op=="+" && (a=="string" || b=="string")) return "string";
    if (op=="==" || op=="===" || op=="!=" || op=="!==" || op=="<" || op==">" ||
        op=="<=" || op==">=" || op=="in" || op=="instanceof") return "boolean";
    if (a=="bigint" && b=="bigint") return "bigint";
    if (op=="&" || op=="|" || op=="^" || op=="<<" || op==">>" || op==">>>") return "int";
    if (op=="+" || op=="-" || op=="*" || op=="/" || op=="%" || op=="**") {
        if (a=="dynamic" || b=="dynamic" || a=="bigint" || b=="bigint") return "dynamic";
        if (a=="integer" && b=="integer" && op!="/" && op!="**") return "integer";
        return "real";
    }
    return "boolean";
}

J literal(const J& n) {
    J v = n["value"];
    string t, raw = n["raw"].asString();
    if (n.isMember("bigint")) t="bigint";
    else if (v.isNull()) t="null";
    else if (v.isBool()) t="boolean";
    else if (v.isString() && (raw.front()=='"' || raw.front()==39)) t="string";
    else {
        bool hex = raw.rfind("0x",0)==0 || raw.rfind("0X",0)==0;
        t = !hex && raw.find_first_of(".eE")!=string::npos ? "real" : "integer";
    }
    return node("literal-constant",{{"constant-type",t},{"constant-value",v}});
}

class Converter {
    struct Depth { //контроль глубины преобразования 
        int& level;
        explicit Depth(int& current):level(current) {
            if (++level>160) throw std::runtime_error("слишком глубокое дерево программы");
        }
        ~Depth() { --level; }
    };
    int level = 0;
    int functions = 0;
    int blocks = 0;
    J list(const J& inputs, bool statements=false) { //преобразует массив узлов AST в массив узлов нового формата 
        J out = array();
        for (size_t i=0; i<inputs.size(); ++i)
            out.append(convert(inputs[i],false,statements && i+1==inputs.size()));
        return out;
    }
    J binary(const J& n) { //преобразует бинарные операции и операции присваивания 
        bool assign = kind(n)=="AssignmentExpression";
        string op = n["operator"].asString();
        if (assign) op.pop_back();
        J a = convert(n["left"],assign), b = convert(n["right"]);
        string t = result(op,a,b);
        string name = op.empty() ? "assignment" : ops.at(op);
        if (assign && !op.empty()) name = "assignment-" + name;
        if (op=="<<" || op==">>" || op==">>>")
            return node(name,{{"result-type",t},{"argument",a},{"amount",b}});
        if (assign && op!="&" && op!="|" && op!="^")
            return node(name,{{"assignment-type",t},{"variable",a},{"expression",b}});
        if (op=="+" && t=="string") name="string-concatenation";
        J out = node(name,{{"result-type",t},{"left",a},{"right",b}});
        if (op=="===" || op=="!==") out["strict"]=true;
        return out;
    }
    J declarator(const J& id, const J& init) { //преобразует объявление одной переменной 
        J args = array(), name;
        if (!init.isNull()) {
            if (kind(init)=="NewExpression" && kind(init["callee"])=="Identifier") {
                name=init["callee"]["name"];
                args=list(init["arguments"]);
            } else args.append(convert(init));
        }
        J out=node("declarator",{{"variable-name",id["name"]},{"reference",false},
            {"variable-type",name.isString()?name.asString():args.empty()?"dynamic":typeOf(args[0])},
            {"constructor-name",name},{"constructor-arguments",args}});
        return out;
    }
    J function(const J& n) { 
        ++functions;
        J params=array();
        for (const auto& p:n["params"]) {
            if (kind(p)=="AssignmentPattern") params.append(declarator(p["left"],p["right"]));
            else params.append(declarator(p,J()));
        }
        J body=convert(n["body"]);
        bool arrow=kind(n)=="ArrowFunctionExpression";
        if (arrow && kind(n["body"])!="BlockStatement")
            body=node("compound-statement",{{"statements",one(node("return-statement",
                {{"expression",body},{"the-last-statement",true}}))}});
        --functions;
        J out=node(kind(n)=="FunctionDeclaration"?"subroutine-declaration":"subroutine-expression",
            {{"subroutine-name",n["id"]["name"]},{"result-type","dynamic"},
             {"arguments-declarators",params},{"constant-section",array()},{"type-section",array()},
             {"variables-section",array()},{"subroutines-section",array()},{"subroutine-body",body}});
        if (arrow) out["arrow"]=true;
        return out;
    }
    J loop(const J& n) {
        string k=kind(n);
        bool post=k=="DoWhileStatement", each=k=="ForOfStatement" || k=="ForInStatement";
        ++blocks;
        J init=convert(each?n["left"]:n["init"],each), index;
        if (kind(init)=="variables-declaration" && init["declarators"].size()==1) {
            const J& d=init["declarators"][0];
            if (d["variable-name"].isString())
                index=node("variable-reference",{{"variable-name",d["variable-name"]},
                    {"variable-type",d["variable-type"]},{"variable-usage","lvalue"}});
        } else if (kind(init)=="assignment") index=init["variable"];
        else if (each) index=init;
        J out=node("loop-statement",{{"begin-condition",post?J():convert(n["test"])},
            {"end-condition",post?convert(n["test"]):J()},{"loop-index",index},
            {"loop-initialization",init},{"loop-pass-to-next-iteration",convert(n["update"])},
            {"loop-body",convert(n["body"])}});
        if (each) {
            out["iteration-kind"]=k=="ForOfStatement"?"of":"in";
            out["iterable"]=convert(n["right"]);
        }
        --blocks;
        return out;
    }
public:
    J convert(const J& n, bool write=false, bool last=false) {
        Depth guard(level);
        if (n.isArray()) return list(n);
        if (!n.isObject()) return n;
        string k=kind(n);
        if (k=="Program" || k=="BlockStatement") {
            if (k=="BlockStatement") ++blocks;
            J body=list(n["body"],true);
            if (k=="BlockStatement") --blocks;
            return node("compound-statement",{{"statements",body}});
        }
        if (k=="Identifier") return node("variable-reference",{{"variable-name",n["name"]},
            {"variable-type","dynamic"},{"variable-usage",write?"lvalue":"rvalue"}});
        if (k=="Literal") return literal(n);
        if (k=="VariableDeclaration") {
            J ds=array();
            for (const auto& d:n["declarations"]) ds.append(declarator(d["id"],d["init"]));
            return node("variables-declaration",{{"global",!functions && (!blocks || n["kind"]=="var")},
                {"static",false},{"const",n["kind"]=="const"},{"declarators",ds},{"kind",n["kind"]}});
        }
        if (k=="FunctionDeclaration" || k=="ArrowFunctionExpression" || k=="FunctionExpression")
            return function(n);
        if (k=="ExpressionStatement") return node("expression-statement",{{"expression",convert(n["expression"])}});
        if (k=="ReturnStatement") return node("return-statement",
            {{"expression",convert(n["argument"])},{"the-last-statement",last}});
        if (k=="BinaryExpression" || k=="LogicalExpression" || k=="AssignmentExpression") return binary(n);
        if (k=="UpdateExpression" || k=="UnaryExpression") {
            string op=n["operator"].asString(), name;
            J a=convert(n["argument"],k=="UpdateExpression");
            static const std::map<string,string> unary={{"!","logical-not"},{"~","bitwise-not"},
                {"+","unary-plus"},{"-","unary-minus"},{"typeof","typeof"},{"delete","delete"},{"void","void"}};
            if (k=="UpdateExpression") name=string(n["prefix"].asBool()?"prefix-":"postfix-")+
                (op=="++"?"increment":"decrement");
            else name=unary.at(op);
            string t=op=="!" || op=="delete"?"boolean":op=="typeof"?"string":op=="void"?"undefined":
                op=="~"?(typeOf(a)=="bigint"?"bigint":"int"):typeOf(a);
            if ((op=="+" || op=="-") && (t=="string" || t=="boolean" || t=="null")) t="number";
            return node(name,{{"result-type",t},{"argument",a}});
        }
        if (k=="ParenthesizedExpression") {
            J a=convert(n["expression"],write);
            return node("parentheses",{{"result-type",typeOf(a)},{"argument",a}});
        }
        if (k=="SequenceExpression") {
            J a;
            for (const auto& e:n["expressions"]) {
                J b=convert(e);
                a=a.isNull()?b:node("sequence",{{"left",a},{"right",b},{"result-type",typeOf(b)}});
            }
            return a;
        }
        if (k=="ConditionalExpression" || k=="IfStatement") {
            bool expr=k=="ConditionalExpression";
            J yes=convert(n["consequent"]), no=convert(n["alternate"]);
            J out=node(expr?"conditional-expression":"conditional-statement",
                {{"condition",convert(n["test"])},{"if-true",yes},{"if-false",no}});
            if (expr) out["result-type"]=common(yes,no);
            return out;
        }
        if (k=="CallExpression" || k=="NewExpression") {
            const auto& c=n["callee"];
            J out=node(k=="CallExpression"?"function-call":"new-expression",
                {{"function-name",c["name"]},{"result-type","dynamic"},{"arguments",list(n["arguments"])}});
            if (kind(c)!="Identifier") out["callee"]=convert(c);
            return out;
        }
        if (k=="MemberExpression") {
            J obj=convert(n["object"]);
            J out=n["computed"].asBool()?node("index",{{"array-expression",obj},
                {"indices",one(convert(n["property"]))},{"result-type","dynamic"}}):
                node("member-access",{{"object",obj},{"property",n["property"]["name"]},{"result-type","dynamic"}});
            return out;
        }
        if (k=="ArrayExpression") return node("array-expression",{{"elements",list(n["elements"])},{"result-type","array"}});
        if (k=="WhileStatement" || k=="ForStatement" || k=="DoWhileStatement" ||
            k=="ForOfStatement" || k=="ForInStatement") return loop(n);
        if (k=="ContinueStatement" || k=="BreakStatement")
            return node(k=="ContinueStatement"?"continue-statement":"break-statement",{{"label",n["label"]["name"]}});
        if (k=="LabeledStatement") return node("label",{{"label-name",n["label"]["name"]},{"statement",convert(n["body"])}});
        if (k=="SwitchStatement") {
            J variants=array();
            ++blocks;
            for (const auto& c:n["cases"])
                variants.append(node("choose-variant",{{"condition-label",convert(c["test"])},
                    {"variant-body",node("compound-statement",{{"statements",list(c["consequent"],true)}})}}));
            --blocks;
            return node("choose-statement",{{"pass-control",true},{"expression-to-analyze",convert(n["discriminant"])},
                {"variants",variants}});
        }
        J out;
        for (const auto& field:n.fields()) out[field.first]=convert(field.second);
        return out;
    }
};
