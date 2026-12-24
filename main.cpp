#include "parser.hpp"
#include "converter.hpp"
#include <fstream>
#include <filesystem>
#include <iterator>

int main(int argc,char** argv) {
    if (argc>3) {
        std::cerr << "js2json [input.js [output.json]]\n";
        return 2;
    }
    try {
        std::ifstream input;
        if (argc>=2) {
            input.open(argv[1],std::ios::binary);
            if (!input) throw std::runtime_error("не удалось открыть входной файл");
        }
        std::istream& source=argc>=2?input:std::cin;
        string text((std::istreambuf_iterator<char>(source)),{});
        if (source.bad()) throw std::runtime_error("ошибка чтения");
        J ast=Parser(text).parse();
        J result=Converter().convert(ast);
        std::ofstream output;
        if (argc==3) {
            if (std::filesystem::exists(argv[2]) && std::filesystem::equivalent(argv[1],argv[2])) throw std::runtime_error("Укажите другой файл результата");
            output.open(argv[2],std::ios::binary);
            if (!output) throw std::runtime_error("не удалось открыть выходной файл");
        }
        std::ostream& out=argc==3?output:std::cout;
        result.write(out);
        out << std::endl;
        if (!out) throw std::runtime_error("ошибка записи");
    } catch (const std::exception& e) {
        std::cerr << e.what() << '\n';
        return 1;
    }
}
