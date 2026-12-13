# Kwi stops parsing options at the first program name, with or without -e.
function __kwi_complete --argument-names mode
    set -l tokens (commandline -xpc)
    if not argparse --stop-nonopt --move-unknown desktopfile= workdir= preset= split= target= T/tab-title= -- $tokens[2..] 2>/dev/null
        # A required value is still being typed; let its option complete it.
        test "$mode" = options
        return
    end

    if test "$mode" = options
        not set -q argv[1]
    else if set -q argv[1]
        complete -C "$(string join ' ' -- (string escape -- $argv)) $(commandline -ct)"
    else
        __fish_complete_command
    end
end

set -l options '__kwi_complete options'
complete -c kwi -f -a '(__kwi_complete program)'
complete -c kwi -n $options -s h -l help -d 'Show help'
complete -c kwi -n $options -l help-all -d 'Include generic Qt options in help'
complete -c kwi -n $options -s v -l version -d 'Show the version'
complete -c kwi -n $options -l author -d 'Show author information'
complete -c kwi -n $options -l license -d 'Show license information'
complete -c kwi -n $options -l desktopfile -x -d 'Set the desktop entry base name'
complete -c kwi -n $options -l workdir -x -a '(__fish_complete_directories)' -d 'Start in this directory'
complete -c kwi -n $options -l preset -x -d 'Start with this terminal preset'
complete -c kwi -n $options -l hold -l noclose -d 'Keep the terminal open after the program exits'
complete -c kwi -n $options -l new-tab -d 'Open a tab in the most recently active window'
complete -c kwi -n $options -l fullscreen -d 'Open the window in full screen'
complete -c kwi -n $options -l split -x -a 'right below left above' -d 'Split the pane specified by --target'
complete -c kwi -n $options -l target -x -a '$KWI_SESSION_ID' -d 'Target this pane for --split'
complete -c kwi -n $options -s T -l tab-title -x -d 'Set the initial tab title'
complete -c kwi -n $options -s e -l execute -d 'Run the specified program'
