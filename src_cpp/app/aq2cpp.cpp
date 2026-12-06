#include <fstream>
#include <iostream>
#include <string>

#include <filesystem>
#include <readline/history.h>
#include <readline/readline.h>
#include <thread>
#include <unistd.h>

#if AQUILA_WINDOW
#    include "preview.hpp"
#endif

#include "../../src/c_binding/aquila.h"
#include "../interpreter/interpreter.hpp"
#include "operation.hpp"

using namespace aquila;
using namespace aquila::interpreter;

std::string aquila_history_fn()
{
    const char *env_fn = std::getenv("AQUILA_HISTORY_FILE");
    if (env_fn && *env_fn)
        return {env_fn};
    const char *home_path = std::getenv("HOME");
    if (home_path && *home_path)
        return std::filesystem::path(home_path) / ".config" / "aquila" / "history.txt";
    return ".aquila_history";
}

void aquila_load_history()
{
    static std::string history_fn = aquila_history_fn();
    if (!std::filesystem::exists(history_fn))
        return;
    read_history(history_fn.c_str());
}

void aquila_save_history()
{
    static std::string history_fn = aquila_history_fn();
    std::filesystem::path history_fn_path(history_fn);
    if (history_fn_path.has_parent_path())
        std::filesystem::create_directories(history_fn_path.parent_path());
    int result = write_history(history_fn.c_str());
    if (result != 0)
    {
        std::cerr << "Warning: Could not save history\n";
    }
}

const std::vector<const char *> &get_opnames()
{
    static std::vector<const char *> opnames;
    if (opnames.empty())
    {

        const auto &opdb = global_op_db();
        for (const auto &kv : opdb)
        {
            opnames.push_back(kv.first.c_str());
        }
    }
    return opnames;
}

char *command_generator(const char *text, int state)
{
    static std::size_t list_index;

    /* If this is a new word to complete, initialize now.  This includes
       saving the length of TEXT for efficiency, and initializing the index
       variable to 0. */
    if (!state)
    {
        list_index = 0;
    }
    int len = strlen(text);

    /* Return the next name which partially matches from the command list. */
    auto opnames = get_opnames();
    while (list_index < opnames.size())
    {
        const char *name = opnames[list_index++];

        if (strncmp(name, text, len) == 0)
        {
            char *retname = (char *)malloc(strlen(name) + 4);
            strcpy(retname, name);
            // strcat(retname, "(");
            return retname;
        }
    }

    /* If no names matched, then return NULL. */
    return ((char *)NULL);
}

char **completion(const char *text, int start, int end)
{
    // rl_completion_append_character = '(';
    //  std::cout << "completion " << start << ":" << end << "    ->" << text << std::endl;
    return rl_completion_matches(text, command_generator);
}

void display_completions(char **matches, int num_matches, int max_length)
{
    char **new_matches = (char **)malloc((num_matches + 1) * sizeof(char *));
    new_matches[num_matches] = nullptr;
    int new_max_len = 0;
    const auto &db = global_op_db();
    for (int imatch = 0; imatch < num_matches; imatch++)
    {
        auto it = db.find(std::string(matches[imatch]));
        int len;
        if (it == db.cend())
        {
            len = strlen(matches[imatch]);
            new_matches[imatch] = (char *)malloc(sizeof(char) * (len + 1));
            strcpy(new_matches[imatch], matches[imatch]);
        }
        else
        {
            const auto &sig = it->second->signature_str();
            len = sig.size();
            new_matches[imatch] = (char *)malloc(sizeof(char) * (len + 1));
            strcpy(new_matches[imatch], sig.c_str());
        }
        new_max_len = len > new_max_len ? len : new_max_len;
    }
    rl_display_match_list(new_matches, num_matches, new_max_len);
    rl_on_new_line();
    rl_redisplay();
}

void print_all_commands()
{
    const auto &db = global_op_db();
    std::cout << "Help is here!" << std::endl;
    std::cout << R"EOF(
Type "help <command>" to see details.

Commands with ... accept any number of arguments. For example,

   add 1, 2, 3, 4  -->  10

You can assign result of a command to a name (variable) in two ways:

    a = add 1, 2
    sub 3, 4, 5 | as b

Top-level commands do not need parentheses (). However, they are
required for nested commands and commands with no arguments.
(Otherwise they could be confused with variables).

   add sub(1, 2), random()

Operation can be chained using |. The result of previous operation
is passed as the first argument for the next. For example:

   add 1, 2 | mul 3  -->  mul( add(1,2), 3 ) = 9

Arithmetic operations work on images and numbers. For example:

   load "image.fits" | add 100 | save "image2.fits"

You may create sequences using [] syntax. For example:

   myseq = [ 1, 2, 3 ]

Operations iterate on sequences by default. For example:

   add myseq, 1  --> [ 1 + 1, 2 + 1, 3 + 1 ] = [ 2, 3, 4 ]

Lengths of arrays given to operations matter. Examples:

   add [1, 2, 3], [3, 2, 1]     # ok
   add [1, 2, 3], [3, 2, 1, 0]  # error

Arrays are processed recursively. For example:

   add [1, 2], [[3, 4], 5]      # = [[4, 5], 7]

Some operation inputs (for example, stacking) do not follow this rule
and process sequence as whole. 

    load ["image1.fits", "image2.fits"] 
          | normalize() | stack() | save "stack.fits"

You can identify them in the operation list following this introduction
by []. For example:

        stack([buffers], method: "average") -- Stacks images

You can load many images using wildcards. For example:

   load "Light/*.fits"
   load "stack_{R,G,B}.fits"

Computation results are saved. If you rerun a command for the second 
time, the result will be retrieved from memory. Exception are sequences 
longer than 10 items. They will not be saved to prevent overwhelming 
memory usage.

If the command loads a file, the absolute file path and its modification
time are saved. If any of these changes, the computations will rerun.

)EOF" << std::endl
              << "AVAILABLE COMMANDS: " << std::endl
              << std::endl;

    for (const auto &entry : db)
    {
        auto signature_str = entry.second->signature_str();
        auto description = entry.second->description();
        std::cout << std::setw(24) << signature_str << std::setw(0);
        if (description != "")
        {
            if (signature_str.size() > 24)
                std::cout << std::endl << "                        ";
            std::cout << " -- " << description;
        }
        std::cout << std::endl;
    }
}

void handle_help(std::string input)
{
    const auto &db = global_op_db();
    auto space_pos = input.rfind(' ');
    if (space_pos == std::string::npos)
    {
        print_all_commands();
        return;
    }
    auto topic = input.substr(space_pos + 1);
    auto it = db.find(topic);
    if (it == db.end())
    {
        print_all_commands();
        return;
    }
    std::cout << it->second->signature_str() << std::endl
              << it->second->description() << std::endl;
}

int main()
{
#if AQUILA_WINDOW
    app::AquilaWindow dmgr;
#endif
    AquilaInterpreter interp;

    rl_attempted_completion_function = completion;
    rl_completion_display_matches_hook = display_completions;

    std::cout << "aqcli v." << AQUILA_VERSION << " (https://github.com/gronki/aquila)"
              << std::endl;
    std::cout << "Created by DG, inspired by FK 🌌" << std::endl << std::endl;
    std::cout << "Type \"help\" and press [ENTER] to print the available commands"
              << std::endl
              << "Type \"exit\" and press [ENTER] to exit" << std::endl
              << std::endl;

    bool abort_on_failure = !isatty(STDIN_FILENO);
    if (!abort_on_failure)
        aquila_load_history();
    int failure = 0;

    while (!failure)
    {
        char *line = readline("aq🚀 ");

        // Ctrl-D
        if (!line)
            break;

        std::string input(line);
        free(line);

        if (input == "quit" || input == "exit")
            break;

        if (input == "")
            continue;

        if (input.substr(0, 4) == "help")
        {
            handle_help(input);
            continue;
        }

        if (!abort_on_failure)
        {
            add_history(input.c_str());
            aquila_save_history();
        }

        try
        {
            auto result = interp.exec(input);

            if (result)
            {
                std::cout << "--> " << result->str() << std::endl;
#ifndef NDEBUG
                std::cout << "--> " << result.get_trace() << std::endl;
#endif
#if AQUILA_WINDOW
                dmgr.update(result.get_shared());
#endif
            }
            else
                std::cout << "(null)" << std::endl;
        }
        catch (const std::exception &e)
        {
            std::cerr << "error: " << e.what() << std::endl;
            if (abort_on_failure)
            {
                failure = 1;
                break;
            }
        }
    }

    std::cout << "Clear skies! ✨🪐☄️🔭" << std::endl;

    return failure;
}
