#!/bin/bash

# This script assumes a Linux (Android ?) platform and is for testing
# ddpt_sgl which is a helper for ddpt, itself a dd clone.
# This script does _not_ need root permissions.
#
# Environment variables that may be overridden by caller:
#    DDPT_SGL        default: `which ddpt_sgl`
#    DDPT_SGL_OPTS   default: "";
#
#
# dpg 20260429

VERBOSE="0"
VERSION="1.04 20261111 [r436]"
VB_ARG=""
DDPT_SGL_OPTS=""
VALGRIND=""
SGL_OUT="/tmp/ddpt_sgl"


echoerr() { printf "%s\n" "$*" >&2; }
echoerr_n() { printf "%s" "$*" >&2; }
pr_exit_stat() {
    echoerr "${1} failed; exit status: ${2}"
    # --verbose causes output --> stderr
    # needs sg3_utils-1.43 rev 777 or later
    sg_decode_sense --verbose --err="${2}"
}

getopt --test > /dev/null
if [[ $? -ne 4 ]]; then
    echoerr "I’m sorry, 'getopt --test' failed in this environment."
    exit 1
fi

# Command line parser from:
#   stackoverflow.com/questions/192249/how-do-i-parse-command-line-arguments-in-bash

OPTIONS=a:hqvVx
LONGOPTIONS=arg:,help,quiet,valgrind,verbose,version

# -temporarily store output to be able to check for errors
# -e.g. use “--options” parameter by name to activate quoting/enhanced mode
# -pass arguments only via   -- "$@"   to separate them correctly
if ! PARSED=$(getopt --options=$OPTIONS --longoptions=$LONGOPTIONS --name "$0" -- "$@") ; then
    # e.g. $? == 1
    #  then getopt has complained about wrong arguments to stdout
    exit 2
fi
# read getopt’s output this way to handle the quoting right:
eval set -- "${PARSED}"

# now enjoy the options in order and nicely split until we see --
while true; do
    case "$1" in
        -a|--arg)
            if [[ "${DDPT_SGL_OPTS}" ]] ; then
                DDPT_SGL_OPTS="${DDPT_SGL_OPTS} $2"
            else
                DDPT_SGL_OPTS="$2"
            fi
            shift 2
            ;;
        -h|--help)
            HELP=y
            shift
            ;;
        -q|--quiet)
            DDPT_SGL_OPTS="${DDPT_SGL_OPTS} --quiet"
            shift
            ;;
        -v|--verbose)
            if [[ "${VERBOSE}" -eq 0 ]] ; then
                VB_ARG="-v"
            else
                VB_ARG="${VB_ARG}v"
            fi
            VERBOSE=$((VERBOSE + 1))
            shift
            ;;
        -V|--version)
            echo "${VERSION}"
            exit
            ;;
        -x|--valgrind)
            VALGRIND="valgrind -s --leak-check=full --show-leak-kinds=all --track-origins=yes --num-callers=30"
            shift
            ;;
        --)
            shift
            break
            ;;
        *)
            echoerr "Syntax error in script command line options"
            exit 3
            ;;
    esac
done

if [[ "${HELP}" ]] ; then
    echo -n "test_sgl.sh  [--arg=DA] [--help] [--quiet] [--verbose] "
    echo "[--version]"
    echo "where:"
    echo "  --arg=DA|-a DA    DA arbitrary argument passed to ddpt_sgl calls"
    echo "                    (e.g. '-a iflag=coe' )"
    echo "  --help|-h       outputs this usage message then exits"
    echo "  --quiet|-q      suppress output from ddpt_sgl calls"
    echo "  --valgrind|-x    prefix ddpt_* calls with valgrind"
    echo -n "  --verbose|-v    increase verbosity in this script and"
    echo "ddpt_sgl calls"
    echo "  --version|-V    print out version number then exit"
    echo ""
    echo "Script for testing scatter gather list (sgl) manipulations using"
    echo "the ddpt_sgl helper. Uses '/tmp/ddpt_sgl*.sgl' for temporary"
    echo "storage."
    exit 0
fi

##  # handle non-option arguments
##  if [[ $# -ne 1 ]]; then
##      echo "$0: A single input file is required."
##      exit 4
##  fi

DDPT_SGL_OPTS="${DDPT_SGL_OPTS} ${VB_ARG}"

# Just testing ....
if [[ ${VERBOSE} -gt 0 ]] ; then
    echoerr "DDPT_SGL_OPTS=${DDPT_SGL_OPTS}"
    echoerr ""
fi

if [[ $EUID -eq 0 ]]; then
   echoerr ">>> This script need not be run as root"
   echoerr ""
fi

if [[ "${DDPT_SGL}" ]] ; then
    echoerr "Instead of ddpt_sgl using DDPT_SGL=${DDPT_SGL}"
else
    DDPT_SGL=$( command -v ddpt_sgl )
fi

# >>> RUN section start here


# Copy command line sgl {{1,100k},} to /tmp/ddpt_sgl00.sgl
echo -e "\n>> 1"
set -x
${VALGRIND} ${DDPT_SGL} ${DDPT_SGL_OPTS} -A 1,100k --out=${SGL_OUT}00 --extension=sgl ; RES=$?
set +x
if [[ ${RES} -ne 0 ]] ; then
    pr_exit_stat "${DDPT_SGL}" "${RES}"
    exit ${RES}
fi

echo -e "\n>> 2"
# Split sgl in /tmp/ddpt_sgl00.sgl into 4 sgls with 3k interleave, output to
# /tmp/ddpt_sgl[1-4].sgl
set -x
${VALGRIND} ${DDPT_SGL} ${DDPT_SGL_OPTS} -A @${SGL_OUT}00.sgl -i 3k --out=${SGL_OUT} --extension=sgl --action=split_4 ; RES=$?
set +x
if [[ ${RES} -ne 0 ]] ; then
    pr_exit_stat "${DDPT_SGL}" "${RES}"
    exit ${RES}
fi

echo -e "\n>> 3"
# Use cat on first three split pieces:
set -x
cat ${SGL_OUT}1.sgl ${SGL_OUT}2.sgl ${SGL_OUT}3.sgl > ${SGL_OUT}1_2_3.sgl ; RES=$?
set +x
if [[ ${RES} -ne 0 ]] ; then
    pr_exit_stat "${DDPT_SGL}" "${RES}"
    exit ${RES}
fi

echo -e "\n>> 4"
# Use --action=append to append last split file
set -x
${VALGRIND} ${DDPT_SGL} ${DDPT_SGL_OPTS} -A @${SGL_OUT}1_2_3.sgl -B @${SGL_OUT}4.sgl --out=${SGL_OUT}1234 --extension=sgl --action=append ; RES=$?
set +x
if [[ ${RES} -ne 0 ]] ; then
    pr_exit_stat "${DDPT_SGL}" "${RES}"
    exit ${RES}
fi

echo -e "\n>> 5"
# Now check if reconstructed file is non-overlapping (it should be)
set -x
${VALGRIND} ${DDPT_SGL} ${DDPT_SGL_OPTS} -A @${SGL_OUT}1234.sgl --non-overlap ; RES=$?
set +x
if [[ ${RES} -ne 0 ]] ; then
    pr_exit_stat "${DDPT_SGL}" "${RES}"
    exit ${RES}
fi

echo -e "\n>> 6"
# Now check if original sgl is equal to reconstructed sgl (it shouldn't be)
set -x
${VALGRIND} ${DDPT_SGL} ${DDPT_SGL_OPTS} -A @${SGL_OUT}00.sgl -B @${SGL_OUT}1234.sgl --action=equal ; RES=$?
set +x
if [[ ${RES} -eq 36 ]] ; then
    echoerr "Expected false exit status (36) and got it"
else
    echoerr "Expected false exit status (36) but did _not_ get it"
    pr_exit_stat "${DDPT_SGL}" "${RES}"
fi

echo -e "\n>> 7"
# Now check if original sgl is the same as reconstructed sgl (it should be)
set -x
${VALGRIND} ${DDPT_SGL} ${DDPT_SGL_OPTS} -A @${SGL_OUT}00.sgl -B @${SGL_OUT}1234.sgl --action=same ; RES=$?
set +x
if [[ ${RES} -ne 0 ]] ; then
    pr_exit_stat "${DDPT_SGL}" "${RES}"
    exit ${RES}
fi

echo -e "\n>> 8"
# Now sort reconstructed sgl
set -x
${VALGRIND} ${DDPT_SGL} ${DDPT_SGL_OPTS} -A @${SGL_OUT}1234.sgl --out=${SGL_OUT}_sort --extension=sgl --action=sort ; RES=$?
set +x
if [[ ${RES} -ne 0 ]] ; then
    pr_exit_stat "${DDPT_SGL}" "${RES}"
    exit ${RES}
fi

echo -e "\n>> 9"
# Now check if original sgl is equal to sorted sgl (it should be)
set -x
${VALGRIND} ${DDPT_SGL} ${DDPT_SGL_OPTS} -A @${SGL_OUT}00.sgl -B @${SGL_OUT}_sort.sgl --action=equal ; RES=$?
set +x
if [[ ${RES} -ne 0 ]] ; then
    pr_exit_stat "${DDPT_SGL}" "${RES}"
    exit ${RES}
fi

echo -e "\n>> 10"
# Now try out to-chs (to cylinders/heads/sectors)
set -x
${VALGRIND} ${DDPT_SGL} ${DDPT_SGL_OPTS} -A 0,10k --out=${SGL_OUT}_chs -e sgl --chs=768,16,255 -a to-chs -s ; RES=$?
set +x
if [[ ${RES} -ne 0 ]] ; then
    pr_exit_stat "${DDPT_SGL}" "${RES}"
    exit ${RES}
fi

echo -e "\n>> 11"
# Since to-chs mapping doesn't maintain ascending order, do a twin sort
set -x
${VALGRIND} ${DDPT_SGL} ${DDPT_SGL_OPTS} -A @${SGL_OUT}_chs.sgl -B 0,10k -o ${SGL_OUT}_chs_sort -e sgl -a tsort ; RES=$?
set +x
if [[ ${RES} -ne 0 ]] ; then
    pr_exit_stat "${DDPT_SGL}" "${RES}"
    exit ${RES}
fi

echo -e "\n>> 12"
# Now use --elem=-1,0 to reverse that sort (with no --action)
set -x
${VALGRIND} ${DDPT_SGL} ${DDPT_SGL_OPTS} -A @${SGL_OUT}_chs_sort.sgl -o ${SGL_OUT}_chs_sort_rev -e sgl --elem=-1,0 ; RES=$?
set +x
if [[ ${RES} -ne 0 ]] ; then
    pr_exit_stat "${DDPT_SGL}" "${RES}"
    exit ${RES}
fi

echo -e "\n>> 13"
# Do another twin sort, this time by NUM, ascending
set -x
${VALGRIND} ${DDPT_SGL} ${DDPT_SGL_OPTS} -A @${SGL_OUT}_chs.sgl -B 0,10k -o ${SGL_OUT}_chs_sort_n -e sgl -a tsort -S 2 ; RES=$?
set +x
if [[ ${RES} -ne 0 ]] ; then
    pr_exit_stat "${DDPT_SGL}" "${RES}"
    exit ${RES}
fi

echo -e "\n>> 14"
# Do a scale test, assume 4096 byte sectors, going to 512; scale by x8
set -x
${VALGRIND} ${DDPT_SGL} ${DDPT_SGL_OPTS} -A 1,2,3,3,6,4 -o ${SGL_OUT}_scale_8 -e sgl -a scale_8 ; RES=$?
set +x
if [[ ${RES} -ne 0 ]] ; then
    pr_exit_stat "${DDPT_SGL}" "${RES}"
    exit ${RES}
fi

echo -e "\n>> 15"
# Do a scale test, assume 512 byte sectors, going to 4096; scale by /8
set -x
${VALGRIND} ${DDPT_SGL} ${DDPT_SGL_OPTS} -A @${SGL_OUT}_scale_8.sgl -o ${SGL_OUT}_scale_back -e sgl -a scale_-8 ; RES=$?
set +x
if [[ "${RES}" -ne 0 ]] ; then
    pr_exit_stat "${DDPT_SGL}" "${RES}"
    exit ${RES}
fi

echo -e "\n>> 16"
# Do a divisible test, expect failure (36 ==> false) ; divisible by 8
set -x
${VALGRIND} ${DDPT_SGL} ${DDPT_SGL_OPTS} -A @${SGL_OUT}_scale_back.sgl -a divisible_8 ; RES=$?
set +x
if [[ "${RES}" -eq 36 ]] ; then
    echoerr "Expected false exit status (36) and got it"
else
    echoerr "Expected false exit status (36) but did _not_ get it"
    pr_exit_stat "${DDPT_SGL}" "${RES}"
fi
echoerr ""

#
# Example: throw away both stdout and stderr: > /dev/null 2>&1
