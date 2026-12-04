// From `github.com/microsoft/TypeScript/blob/v6.0.3/tests/cases/compiler/missingCloseParenStatements.ts`, Apache-2.0 License

//@compiler-options: target=es2015
//@compiler-options: ignoreDeprecations=6.0
//@compiler-options: strict
//[alwaysStrict=true] @compiler-options: alwaysStrict
//[alwaysStrict=false] @compiler-options: alwaysStrict=false
//@skip-message-match


var a1, a2, a3 = 0;
if ( a1 && (a2 + a3 > 0) {
    while( (a2 > 0) && a1
    {
        do {
            var i = i + 1;
            a1 = a1 + i;
            with ((a2 + a3 > 0) && a1 {
                console.log(x);
              }
        } while (i < 5 && (a1 > 5);
    }
}