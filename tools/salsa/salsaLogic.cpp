#include "salsaLogic.hpp"

namespace logic {

std::unique_ptr<LogicBank> LogicBank::dump(SalsaStream* stream, uintptr_t offset) {
    auto bank = std::make_unique<LogicBank>();

    stream->seekg(offset);
    bank->block_count = stream->read<u32>() / 2;

    for (int i = 0; i < bank->block_count; i++) {
        bank->headers.emplace_back(std::make_unique<BlockHeader>(stream));
    }

    bank->total_size = stream->read<u32>();

    for (int h = 0; h < bank->block_count; h++) {
        stream->seekg(pad_to<4>(stream->tellg()), std::ios::beg);
        auto& header = bank->headers[h];

        // std::cerr << std::hex << "block " << h << " at " << stream->tellg() << std::endl;

        if (!header->isNulled()) {
            // assert(stream->tellg() == offset + header->start());
        }

        // calculate block size from next header
        // or, if last non-null header, calculate block size from total size
        auto next_header = bank->nextGoodHeader(h);
        s32 content_size = next_header != bank->headers.end() ?
                               (*next_header)->start() - header->startContent() :
                               bank->total_size - header->startContent();
        if (next_header != bank->headers.end()) {
            // std::cerr << "next header at " << (*next_header)->start() << std::endl;
            // std::cerr << "this header at " << header->start() << std::endl;
        }
        bank->blocks.emplace_back(header->dumpBlock(stream, content_size));
    }

    return bank;
}
static std::string cleanLine(std::string line){
    int i = 0;
    std::string cleanedLine = "";
    bool skipSpaces = true;
    bool multilineComment = false;
    while (i <= line.length()){
        if (multilineComment){
            if (line[i] == '*' && line[i+1] == '/') {
                i ++;
                multilineComment = false;
            }
            i++;
            continue;
        }
        if (line[i] == '/' && line[i+1] == '*'){
            multilineComment = true;
            i += 2;
            continue;
        }
        if (line[i] == '/' && line[i+1] == '/') break;
        if (skipSpaces && (line[i] == ' ' || line[i] == '\t')) {
            // Someone could just spam spaces or tabs on the beginning for accident, so in this case we advance and continue.
            i++;
            continue;
        } else if (skipSpaces) {
            skipSpaces = false;
        }
        if (line[i] == '(' || line[i] == ')' || line[i] == ',') skipSpaces = true;
        cleanedLine += line[i];
        i++;
    }
    return cleanedLine;
}
bool isNumber(std::string s){
    std::string::iterator it = s.begin();
    while (it != s.end() && (std::isdigit(*it) || *it == '-' /* for negative values */)) ++it;
    return !s.empty() && it == s.end();
}
std::shared_ptr<ParsingResult> parse(std::string toClean){
    std::string line = cleanLine(toClean);
    int i = 0;
    std::shared_ptr<ParsingResult> result = std::make_shared<ParsingResult>();
    std::string temp = "";
    while (i <= line.length()){
        if (line[i] == ' ' && temp != "FALSE") {
            if (result->type != none) {
                exit(0);
                break;
            }
            result->type = command;
            result->name = temp;
            temp = "";
            i++;
            while (i <= line.length()){
                temp += line[i];
                i++;
            }
            result->arguments.push_back(temp);
            break;
        }
        if (line[i] == '(') {
            if (result->type != none) {
                exit(0);
                break;
            }
            
            result->name = temp;
            // TODO: Unshitify this
            result->type = (temp == "STORE_REG" /*Yes I am hardcoding this for now, I am a lazy ass chud*/ || std::find(math_cmd_names.begin(),math_cmd_names.end(),result->name) != math_cmd_names.end() || std::find(ext_cmd_names.begin(),ext_cmd_names.end(),result->name) != ext_cmd_names.end() ) ? extCommand : bracketCommand;
            temp = "";
            int depth = 0;
            i++;
            while (depth >= 0){
                if (i > line.length()){
                    // TODO: Error Handlying
                    exit(0);
                }
                if (line[i] == '(') depth++;
                if (line[i] == ')') depth--;
                //if (depth < 0) temp += line[i];
                if (((line[i] == ',' && depth == 0) || depth < 0) && temp.length() != 0) {
                    if (result->type == bracketCommand) {
                        result->arguments.push_back(temp);
                        temp = "";
                        i++;
                        continue;
                    } 
                    std::shared_ptr<ParsingResult> argResult;
                    if (isNumber(temp)) {
                        argResult = std::make_shared<ParsingResult>();
                        argResult->type = command;
                        argResult->name = "PUSH";
                        argResult->arguments.push_back(temp);
                    } else if (temp.find("(") == std::string::npos) {
                        argResult = std::make_shared<ParsingResult>();                   
                    } else {
                        argResult = parse(temp);
                    }
                    result->commandArguments.emplace_back(argResult);
                    temp = "";
                    i++;
                    continue;
                }
                temp += line[i];

                i++;
            }
        }
        if (line[i] == ':'){
            if (result->type != none) {
                // TODO: Error Handlying
                break;
            }
            // We are sure that the following code is a function
            result->type = function;
            result->name = temp;
            temp = "";
        }
        temp += line[i];
        i++;
    }
    if (result->type == none && temp.length() > 0){
        result->type = command;
        result->name = temp; 
    }
    return result;
}

static std::string getEnumName(const ParsedType& type) {
    switch (type) {
        case (function):
            return "Function";
        case (command):
            return "Command";
        case (extCommand):
            return "ExtCommand";
        case (bracketCommand):
            return "BCommand";
    }
    return "None";
}
// Debug Code, designed to visualized the prased command
static void analyise(std::shared_ptr<ParsingResult> PR,int tab = 0) {
    std::cout << std::string(tab, '\t') << getEnumName(PR->type) << ": \"" << PR->name << "\"" << std::endl;
    switch (PR->type)
    {
    case (command):
        if (PR->arguments.size() > 0) std::cout << std::string(tab+1, '\t') << "Argument: \"" << PR->arguments[0] << "\"" << std::endl;
        break;
    case (bracketCommand):
        std::cout << std::string(tab+1, '\t') << "Arguments: ";
        for (auto it = PR->arguments.begin(); it != PR->arguments.end(); ) {
            std::cout << *it; 
            it++;
            if (it != PR->arguments.end()){
                std::cout << ", ";
            }
        }
        std::cout << std::endl;
        break;
    case (extCommand):
        std::cout << std::string(tab+1, '\t') << "Arguments: " << std::endl;
        for (auto it = PR->commandArguments.begin(); it != PR->commandArguments.end(); ++it) {
            analyise(*it,tab+2);
        }
        break;
    default:
        //exit(0);
        break;
    }
};

std::unique_ptr<LogicBank> LogicBank::load(SalsaStream& stream) {
    auto bank = std::make_unique<LogicBank>();
    while (!stream.eof())
    {
        std::string line;
        std::getline(stream,line);
        std::shared_ptr<ParsingResult> result = parse(line);
        if (result->type == function) {
            //std::cout << line << std::endl;
            //std::cout << "Following line function name: " << result->name << std::endl;
        } else if (result->type == command) {
            //std::cout << line << std::endl;
            //std::cout << "Following line command name: \"" << result->name << "\" with arguments: \"" << result->argument <<"\"\n";
        } else if (result->type == bracketCommand) {
            std::cout << "Line: " << line << std::endl;
            analyise(result);
        } else if (result->type == extCommand) {
            std::cout << "Line: " << line << std::endl;
            analyise(result);
        }
    }
    
    return std::unique_ptr<LogicBank>();
}

BlockHeader::BlockHeader(SalsaStream* stream) {
    start_script_headers = stream->read<u32>();
    start_scripts = stream->read<u32>();
}

std::unique_ptr<Block> BlockHeader::dumpBlock(SalsaStream* stream, s32 content_size) const {
    if (isNulled()) {
        // std::cerr << "Null block at " << std::hex << stream->tellg() << std::endl;
        return std::make_unique<Block>();
    }

    if (isEmpty()) {
        // std::cerr << "Empty block at " << std::hex << stream->tellg() << std::endl;

        assert(0);  // we dont know how to handle this yet

        auto block = std::make_unique<Block>();
        block->scripts.emplace_back(std::make_unique<Script>());
        stream->seekg((long)stream->tellg() + 4, std::ios::beg);
        return block;
    }

    return std::make_unique<Block>(stream, content_size);
}

Block::Block(SalsaStream* stream, s32 content_size) {
    u16 script_count = stream->read<u16>();

    for (int i = 0; i < script_count; i++) {
        headers.emplace_back(ScriptHeader(stream->read<u16>() * 4));
    }

    stream->seekg(pad_to<4>(stream->tellg()), std::ios::beg);
    u32 start = stream->tellg();  // this *should* be the same as in the block header

    // std::cerr << std::hex << "content start: " << start << std::endl;
    // std::cerr << "content size: " << std::hex << content_size << std::endl;
    // std::cerr << std::hex << "script count: " << script_count << std::endl;

    assert(headers.size() >= 5);

    // read the weird beginning stuff?
    if (script_count == 5) {
        scripts.emplace_back(std::make_unique<Script>(stream, content_size));
    } else {
        scripts.emplace_back(std::make_unique<Script>(stream, headers[5].offset - ((long)stream->tellg() - start)));
    }

    for (int i = 5; i < script_count; i++) {
        auto& header = headers[i];

        // scripts are in order
        assert(stream->tellg() == start + headers[i].offset);

        s32 script_size = content_size - headers.back().offset;
        if (i != headers.size() - 1) {
            script_size = headers[i + 1].offset - header.offset;
        }

        // std::cerr << std::hex << "script " << i << " size: " << script_size
        //           << " offset: " << stream->tellg() << std::endl;

        scripts.emplace_back(std::make_unique<Script>(stream, script_size));
    }
}

}  // namespace logic
