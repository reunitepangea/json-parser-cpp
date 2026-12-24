#pragma once
#include <iostream>
#include <map>
#include <memory>
#include <stdexcept>
#include <string>
#include <vector>
#include <utility>
#include <initializer_list>
using std::string;

class J {
    using Object = std::map<string,J>;
    using Array = std::vector<J>;
    std::shared_ptr<Object> obj;
    std::shared_ptr<Array> arr;
    string value = "null";
    bool quoted = false;

    static void quote(std::ostream& out, const string& s) { //экранируем управляющие символы остальное оставляем как есть
        const char* hex="0123456789abcdef";
        out << '"';
        for (unsigned char c:s) {
            if (c=='"' || c=='\\') out << '\\' << c;
            else if (c<32) out << "\\u00" << hex[c>>4] << hex[c&15];
            else out << c;
        }
        out << '"';
    }
public:
    J() = default;
    J(string s):value(std::move(s)),quoted(true) {}
    J(const char* s):J(string(s)) {}
    J(bool b):value(b?"true":"false") {}
    static J number(string s) { J j; j.value=std::move(s); return j; }
    static J makeArray() { J j; j.arr=std::make_shared<Array>(); return j; }
    bool isArray() const { return bool(arr); }
    bool isObject() const { return bool(obj); }
    bool isString() const { return quoted; }
    bool isNull() const { return !arr && !obj && !quoted && value=="null"; }
    bool isBool() const { return !quoted && (value=="true" || value=="false"); }
    bool asBool() const { return isBool() && value=="true"; }
    string asString() const { return quoted?value:""; }
    bool operator==(const char* s) const { return quoted && value==s; }
    bool isMember(const string& key) const { return obj && obj->count(key); }
    const J& operator[](const string& key) const {
        static const J missing;
        return isMember(key)?obj->at(key):missing;
    }
    J& operator[](const string& key) {
        if (!obj) obj=std::make_shared<Object>();
        else if (!obj.unique()) obj=std::make_shared<Object>(*obj);
        return (*obj)[key];
    }
    const J& operator[](size_t i) const { return arr->at(i); }
    J& operator[](size_t i) {
        if (!arr.unique()) arr=std::make_shared<Array>(*arr);
        return arr->at(i);
    }
    void append(J v) {
        if (!arr.unique()) arr=std::make_shared<Array>(*arr);
        arr->push_back(std::move(v));
    }
    size_t size() const { return arr->size(); }
    bool empty() const { return arr->empty(); }
    auto begin() const { return arr->cbegin(); }
    auto end() const { return arr->cend(); }
    const Object& fields() const { return *obj; }

    void write(std::ostream& out, int depth=0) const {
        if (!obj && !arr) {
            if (quoted) quote(out,value);
            else out << value;
            return;
        }
        out << (obj?'{':'[');
        bool first=true;
        auto indent=[&] {
            if (!first) out << ',';
            out << '\n' << string(2*depth+2,' ');
            first=false;
        };
        if (obj) for (const auto& field:*obj) {
            indent();
            quote(out,field.first);
            out << ": ";
            field.second.write(out,depth+1);
        }
        if (arr) for (const auto& item:*arr) {
            indent();
            item.write(out,depth+1);
        }
        if (!first) out << '\n' << string(2*depth,' ');
        out << (obj?'}':']');
    }
};
using Fields = std::initializer_list<std::pair<string,J>>;

J node(const string& type, Fields fields = {}) {
    J out;
    out["type"] = type;
    for (const auto& field : fields) out[field.first] = field.second;
    return out;
}
J array() { return J::makeArray(); }
J one(const J& value) { J a = array(); a.append(value); return a; }
string kind(const J& n) { return n["type"].asString(); }
