#!/bin/sh

xrandr_list_output()
{
  xrandr | awk '/ connected / {print $1}'
}

xrandr_first_output()
{
  xrandr | awk '/ connected / {print $1; exit}'
}

xrandr_scale()
{
  xrandr_scale__usage()
  {
    echo >&2 "$0 <output> <scale>"
  }

  OPTIND=1
  while getopts :hx opt; do
    case $opt in
      h) xrandr_scale__usage ; exit 0 ;;
      x) set -x ;;
    esac
  done
  shift $(($OPTIND - 1))

  case $# in
    0)
      printf >&2 "%s\n" "outputs:" "--------"
      xrandr_list_output
      return 0
      ;;
    1)
      xrandr_scale__output="$(xrandr_first_output)"
      xrandr_scale__factor="$1x$1"
      ;;
    2)
      xrandr_scale__output="$1"
      xrandr_scale__factor="$2x$2"
      ;;
    *)
      printf >&2 "%s\n" "too many args" ""
      xrandr_scale__usage
      return 1
      ;;
  esac

  xrandr --output "$xrandr_scale__output" --scale "$xrandr_scale__factor"
}

###########

xrandr_scale "$@"
