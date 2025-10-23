##
## EPITECH PROJECT, 2023
## Makefile
## File description:
## Makefile Rush 1
##

RAW_BINARY	:=	imageCompressor-exe

BINARY	:=	imageCompressor

BINARY_PATH	:=	${shell stack path --local-install-root}

all:	${BINARY}

${BINARY}:
	stack build
	cp ${BINARY_PATH}/bin/${RAW_BINARY} .
	mv ${RAW_BINARY} ${BINARY}

clean:
	rm -f ${BINARY}

fclean:	clean
	rm -rf .stack-work

re:	clean fclean
	${MAKE} all