# An argument list.
class RakuAST::ArgList
  is RakuAST::Node
  does RakuAST::CaptureSource
  does RakuAST::SinkPropagator
{
    has List                $!args;
    has RakuAST::Expression $.invocant;
    has int                 $!on-return;

    method new(*@args) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::ArgList,'$!args',[]);
        for @args {
            $obj.push: $_;
        }
        $obj
    }

    method from-comma-list(RakuAST::ApplyListInfix $comma-apply) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::ArgList,'$!args',[]);
        for self.IMPL-UNWRAP-LIST($comma-apply.operands) {
            $obj.push($_);
        }
        $obj
    }

    method from-invocant-list(RakuAST::ApplyListInfix $colon-apply) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::ArgList,'$!args',[]);

        my @args := nqp::clone(self.IMPL-UNWRAP-LIST($colon-apply.operands));
        nqp::bindattr($obj,RakuAST::ArgList,'$!invocant',nqp::shift(@args));

        # The arguments after the colon arrive as one comma list
        if nqp::elems(@args) == 1 {
            my $arg := nqp::atpos(@args,0);
            if nqp::istype($arg,RakuAST::ApplyListInfix)
              && nqp::istype((my $infix := $arg.infix),RakuAST::Infix)
              && $infix.operator eq ',' {
                @args := self.IMPL-UNWRAP-LIST($arg.operands);
            }
        }
        for @args {
            $obj.push($_);
        }
        $obj
    }

    method arg-at-pos(int $pos) { nqp::atpos($!args,$pos) }
    method set-arg-at-pos(int $pos, RakuAST::Expression $arg) {
        nqp::bindpos($!args,$pos,$arg);
        Nil
    }

    method replace-args(List @args) {
        nqp::bindattr(self,RakuAST::ArgList,
          '$!args',self.IMPL-UNWRAP-LIST(@args)
        );
        Nil
    }

    method set-invocant(RakuAST::Expression $invocant) {
        nqp::bindattr(self,RakuAST::ArgList,'$!invocant',$invocant);
        Nil
    }

    method set-on-return(int $on-return) {
        nqp::bindattr_i(self,RakuAST::ArgList,'$!on-return',$on-return);
    }

    method push($arg) {
        if nqp::istype($arg,RakuAST::ColonPairs) {
            for $arg.colonpairs {
                self.push($_);
            }
        }
        else {
            nqp::push($!args,$arg)
        }
    }

    method unshift($arg) { nqp::unshift($!args,$arg) }
    method has-args(--> Bool) { nqp::elems($!args) }
    method arity() { nqp::elems($!args) }

    method args() { self.IMPL-WRAP-LIST($!args) }

    method visit-children(Code $visitor) {
        $visitor($!invocant) if nqp::isconcrete($!invocant);

        my @args  := $!args;
        my int $n := nqp::elems(@args);
        my int $i := -1;
        nqp::while(
          nqp::islt_i(++$i,$n),
          $visitor(nqp::atpos(@args,$i))
        );
    }

    method propagate-sink(Bool $is-sunk) {
        $!invocant.apply-sink($is-sunk) if $!invocant;

        my @args  := $!args;
        my int $n := nqp::elems(@args);
        my int $i := -1;
        nqp::while(
          nqp::islt_i(++$i,$n),
          nqp::atpos(@args,$i).apply-sink($is-sunk)
        );
    }

    # The literal of a native-paired pair of positional arguments, which the
    # emission passes in its native form and the candidate analysis counts
    # as native. Exactly two positional arguments qualify, since with more
    # there is no single native context for a literal to adopt.
    method IMPL-NATIVE-PAIRED-LITERAL() {
        if nqp::not_i(nqp::isconcrete($!invocant))
          && nqp::iseq_i(nqp::elems(my $args := $!args),2) {
            my $first  := nqp::atpos($args,0);
            my $second := nqp::atpos($args,1);
            nqp::istype($first,RakuAST::NamedArg)
              || nqp::istype($second, RakuAST::NamedArg)
              || self.IMPL-IS-FLATTENING($first)
              || self.IMPL-IS-FLATTENING($second)
              ?? nqp::null
              !! self.IMPL-NATIVE-PAIRED-LITERAL-OF($first, $second)
        }
        else {
            nqp::null
        }
    }

    # Only a sub call opts into native pairing. A method call resolves its
    # callee at runtime from an open set of candidates, and no compile time
    # analysis commits a choice for it, so its literal arguments stay the
    # boxed values they always were.
    method IMPL-ADD-QAST-ARGS(
      RakuAST::IMPL::QASTContext  $context,
                      QAST::Node  $target,
                            Bool :$native-pairing
    ) {
        my $native-literal := $native-pairing
          ?? self.IMPL-NATIVE-PAIRED-LITERAL
          !! nqp::null;

        # We need to remove duplicate named args, so make a first pass
        # through to collect those.
        my %named-counts;
        my @args  := $!args;
        my int $n := nqp::elems(@args);
        my int $i := -1;
        nqp::while(
          nqp::islt_i(++$i,$n),
          nqp::if(
            nqp::istype((my $arg := nqp::atpos(@args,$i)),RakuAST::NamedArg),
            nqp::stmts(
              (my str $name := $arg.named-arg-name),
              nqp::bindkey(%named-counts,$name,
                nqp::ifnull(nqp::atkey(%named-counts,$name),0) + 1
              )
            )
          )
        );

        my int $not-in-return := nqp::not_i($!on-return);

        # Now emit code to compile and pass each argument.
        for @args -> $arg {
            if self.IMPL-IS-FLATTENING($arg) {
                # Flattening argument; evaluate it once and pass the array
                # and hash
                # flattening parts.
                my str $name := QAST::Node.unique('flattening_');
                $target.push(
                  QAST::Op.new(:op<callmethod>, :name<FLATTENABLE_LIST>,
                    QAST::Op.new(:op<bind>,
                      QAST::Var.new(:$name, :scope<local>, :decl<var>),
                      $arg.operand.IMPL-TO-QAST($context)
                    ),
                    :flat(1)
                  )
                );
                $target.push(
                  QAST::Op.new(:op<callmethod>, :name<FLATTENABLE_HASH>,
                    QAST::Var.new(:$name, :scope<local>),
                    :flat(1), :named(1)
                  )
                );
            }
            elsif $not-in-return && nqp::istype($arg,RakuAST::NamedArg) {
                my str $name := $arg.named-arg-name;
                if nqp::iseq_i(nqp::atkey(%named-counts,$name),1) {
                    # It's the final appearance of this name, so emit it as the
                    # named argument.
                    my $val-ast := $arg.named-arg-value.IMPL-TO-QAST($context);
                    $val-ast.named($name);
                    $target.push($val-ast);
                }
                else {
                    # It's a discarded value. If it has side-effects, then we
                    # must evaluate those.
                    my $value := $arg.named-arg-value;
                    $target.push(
                      QAST::Stmts.new(
                        :flat,
                        $value.IMPL-TO-QAST($context),
                        QAST::Op.new(:op<list>) # flattens to nothing
                      )
                    ) unless $value.pure;

                    nqp::bindkey(%named-counts,$name,
                      nqp::atkey(%named-counts,$name) - 1
                    );
                }
            }
            else {
                # Positional argument.
                $target.push(nqp::eqaddr($arg, $native-literal)
                  ?? $arg.IMPL-TO-QAST-ARG($context)
                  !! $arg.IMPL-TO-QAST($context))
            }
        }
    }

    method IMPL-IS-ONE-POS-ARG() {
        my $args := $!args;
        nqp::iseq_i(nqp::elems($args),1)
          && nqp::not_i(nqp::istype(nqp::atpos($args,0),RakuAST::NamedArg))
          && !self.IMPL-IS-FLATTENING(nqp::atpos($args,0))
    }

    method IMPL-IS-FLATTENING(RakuAST::Node $arg) {
        nqp::istype($arg,RakuAST::ApplyPrefix)
          && nqp::istype((my $prefix := $arg.prefix),RakuAST::Prefix)
          && $prefix.operator eq '|'
          && !$arg.IMPL-PRIMED
    }

    method IMPL-CAN-INTERPRET() {
        my @args  := $!args;
        my int $n := nqp::elems(@args);
        my int $i := -1;

        nqp::until(
          nqp::iseq_i(++$i,$n)
            || self.IMPL-IS-FLATTENING(my $arg := nqp::atpos(@args,$i))
            || (nqp::istype($arg,RakuAST::NamedArg)
                 && !$arg.named-arg-value.IMPL-CAN-INTERPRET)
            || !$arg.IMPL-CAN-INTERPRET,
          nqp::null
        );

        nqp::iseq_i($i,$n)
    }

    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx) {
        my @pos;
        my %named;

        my @args  := $!args;
        my int $n := nqp::elems(@args);
        my int $i := -1;
        nqp::while(
          nqp::islt_i(++$i,$n),
          nqp::if(
            nqp::istype((my $arg := nqp::atpos(@args,$i)),RakuAST::NamedArg),
            nqp::bindkey(
              %named,
              $arg.named-arg-name,
              $arg.named-arg-value.IMPL-INTERPRET($ctx)
            ),
            nqp::push(@pos,$arg.IMPL-INTERPRET($ctx))
          )
        );

        [@pos, %named]
    }

    # The node giving an argument its compile-time value: a named argument's
    # value, or the argument itself. One without such a value may be a lexical
    # in grouping parentheses, as in `:coerce(&foo)`, so look through those.
    method IMPL-ARG-COMPILE-TIME-SOURCE(Mu $arg) {
        my $expr := nqp::istype($arg,RakuAST::NamedArg)
          ?? $arg.named-arg-value
          !! $arg;

        unless $expr.has-compile-time-value {
            nqp::while(
              nqp::istype($expr,RakuAST::Circumfix::Parentheses)
                && nqp::istype(
                     (my $semilist := $expr.semilist),RakuAST::SemiList
                   )
                && $semilist.IMPL-IS-SINGLE-EXPRESSION
#                && nqp::isconcrete(my $first := $semilist.first-statement)
&& nqp::isconcrete(  # XXX needs ::SemiList.first-statement
  my $first := self.IMPL-UNWRAP-LIST($expr.semilist.statements)[0]
)
                && nqp::not_i(
                     nqp::isconcrete($first.condition-modifier)
                       || nqp::isconcrete($first.loop-modifier)
                   ),
              ($expr := $first.expression)
            );
        }

        $expr
    }

    method IMPL-HAS-ONLY-COMPILE-TIME-VALUES(
      int :$allow-generic,
      int :$allow-variable
    ) {
        my int $no-generics := nqp::not_i($allow-generic);

        for $!args -> $arg {
            my $value := self.IMPL-ARG-COMPILE-TIME-SOURCE($arg);
            if $value.has-compile-time-value {
                return False
                  if $no-generics
                  && $value.maybe-compile-time-value.HOW.archetypes.generic;
            }
            else {
                return False
                  unless $allow-variable
                  && nqp::istype($value,RakuAST::Var::Lexical)
                  && $value.is-resolved
                  && $value.resolution.has-compile-time-value;
            }
        }
        True
    }

    method IMPL-COMPILE-TIME-VALUES() {
        my @pos;
        my %named;

        my @args  := $!args;
        my int $n := nqp::elems(@args);
        my int $i := -1;
        nqp::while(
          nqp::islt_i(++$i,$n),
          nqp::stmts(
            (my $value := self.IMPL-ARG-COMPILE-TIME-SOURCE(
              my $arg := nqp::atpos(@args,$i)
            ).maybe-compile-time-value),
            nqp::if(
              nqp::istype($arg,RakuAST::NamedArg),
              nqp::bindkey(%named,$arg.named-arg-name,$value),
              nqp::push(@pos,$value)
            )
          )
        );

        [@pos, %named]
    }
}

# Base role for all kinds of calls (named sub calls, calling some term, and
# method calls).
role RakuAST::Call {
    has RakuAST::ArgList $.args;

    # Set when this call is a stage of a feed operator. The fed value is
    # appended as an extra argument at QAST time, so the argument count
    # visible at the AST level is short by one and cannot be trial-bound.
    has Bool $.feed-stage;

    method set-feed-stage() {
        nqp::bindattr(self,RakuAST::Call,'$!feed-stage',True);
    }

    method add-colonpair(RakuAST::ColonPair $pair) {
        $!args.push($pair);
        Nil
    }

    method replace-args(RakuAST::ArgList $args) {
        nqp::bindattr(self,RakuAST::Call,'$!args',$args);
    }
}

# A call to a named sub.
class RakuAST::Call::Name
  is RakuAST::Term
  does RakuAST::Call
  does RakuAST::Lookup
  does RakuAST::ParseTime
  does RakuAST::BeginTime
{
    has RakuAST::Name    $.name;
    has RakuAST::Code    $!block;
    has RakuAST::Routine $!routine;

    has Mu $!lexical; # For top-level package if we can only partially resolve
    has Mu $!package;
    has Mu $!native-return-type;

    method new(RakuAST::Name :$name!, RakuAST::ArgList :$args) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::Call::Name, '$!name', $name);
        $obj.replace-args($args // RakuAST::ArgList.new);
        $obj
    }

    method visit-children(Code $visitor) {
        $visitor($!name);
        $visitor(self.args);
    }

    # In some weird cases, this node can occur as an operator.  Give it
    # some operator properties that are most likely to be correct. This
    # need is possibly indicative of a deeper lying parsing issue.  But
    # until that is fixed, this appears to be the best stopgap measure.
    method properties { OperatorProperties.prefix }

    method needs-resolution(--> Bool) { ?$!name.is-identifier }

    method needs-sink-call(--> Bool) {
        # The built-in `take` and `take-rw` hand back the same value they
        # stash into the enclosing gather, so sinking the result would drain a
        # value that is not ours to consume. A same-named user routine has no
        # such aliasing and is sunk like any other call.
        my str $name := $!name.canonicalize;
        !(($name eq 'take' || $name eq 'take-rw')
          && self.is-resolved
          && nqp::istype(
               self.resolution,RakuAST::Declaration::External::Setting
             )
         )
    }

    method undeclared-symbol-details() {
        RakuAST::UndeclaredSymbolDescription::Routine.new($!name.canonicalize)
    }

    # A call reports the name it calls, not the lexical of the routine.
    method IMPL-HEREDOC-SYMBOL(str $name) {
        nqp::eqat($name,'&',0) && nqp::substr($name,1) eq $!name.canonicalize
          ?? nqp::substr($name, 1)
          !! $name
    }

    method PERFORM-PARSE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        nqp::bindattr(self,RakuAST::Call::Name,
          '$!block',$resolver.find-attach-target('block')
        );
        nqp::bindattr(self,RakuAST::Call::Name,
          '$!routine',$resolver.find-attach-target('routine')
        );
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        nqp::bindattr(self,RakuAST::Call::Name,
          '$!package',$resolver.current-package
        );

        # A qualified callee is late-bound: the stash entry is a fresh
        # closure clone after every mainline run, and binding it at
        # compilation time would serialize a per-consumer copy of it and
        # of the module state it closes over.
        my $Name := $!name;
        my $resolved := $Name.is-identifier
          ?? $resolver.resolve-lexical('&' ~ $Name.canonicalize)
          !! $Name.is-multi-part && !$Name.is-pseudo-package
            ?? Nil
            !! $resolver.resolve-name($Name, :sigil<&>);

        if $resolved {
            self.set-resolution($resolved);
        }
        elsif $Name.is-identifier {
            # A type or a term the heredoc body may not use parses as a call.
            self.IMPL-NOTE-HEREDOC-REFUSAL($resolver, $Name.canonicalize);
        }
        elsif $Name.is-package-lookup {
            my $base-name := $Name.base-name;
            if $base-name.canonicalize {
                $resolved := $resolver.resolve-name($base-name);
                if $resolved {
                    my $v := $resolved.compile-time-value;
                    self.set-resolution($resolved);
                }
            }
        }

        if !$resolved && $Name.is-multi-part {

            # The leading part may be a runtime lexical (the package is only
            # known at runtime, e.g. `my \t := SomeType; t::foo()`); codegen
            # takes .WHO on its value, so resolve it without requiring a
            # compile-time value.
            my $resolved := $resolver.resolve-lexical($Name.first-part.name);
            nqp::bindattr(self,RakuAST::Call::Name,'$!lexical',$resolved)
              if $resolved;
        }

        my str $name := $Name.canonicalize;
        self.args.set-on-return(nqp::iseq_s($name,'return'));

        my constant RETURNISH := nqp::hash(
          'return', 0, 'return-rw', 0, 'fail', 0, 'nextsame', 0, 'nextwith', 0,
          'EVAL', 0, 'EVALFILE', 0
        );
        if nqp::existskey(RETURNISH,$name) {
            my $routine := $!routine;
            $routine.set-may-use-return(True) if nqp::isconcrete($routine);
        }
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        my int $ARG_IS_LITERAL := 32;  # from bootstrap.c
        my str $name := $!name.canonicalize;
        my $block    := $!block;

        self.add-sorry(  # XXX check whether &CORE::return ???
          $resolver.build-exception('X::Comp::AdHoc',
            :payload("No return arguments allowed when return value "
              ~ $block.signature.returns.DEPARSE
              ~ " is already specified in the signature"
            )
          )
        ) if ($name eq 'return' || $name eq 'return-rw')
          && $block
          && nqp::isconcrete(my $signature := $block.signature)
          && nqp::isconcrete(my $returns := $signature.returns)
          && $returns.has-compile-time-value
          && (nqp::isconcrete($returns.maybe-compile-time-value)
               || nqp::istype($returns.maybe-compile-time-value,Nil)
             )
          && self.args
          && self.args.has-args;

        self.PERFORM-BEGIN($resolver, $context) unless self.is-resolved;

        # A `sub foo { }` declaration is hoisted to the start of its
        # lexical scope. When the existing resolution is an `External`
        # (typically `CORE`), re-query and adopt the closer non-`External`
        # match if one is present.
        if $!name.is-identifier
          && self.is-resolved
          && nqp::istype(self.resolution,RakuAST::Declaration::External) {
            my $lexical := $resolver.resolve-lexical('&' ~ $name);
            self.set-resolution($lexical)
              if nqp::isconcrete($lexical)
              && nqp::not_i(
                   nqp::istype($lexical,RakuAST::Declaration::External)
                 );
        }

        self.add-sorry(
          $resolver.build-exception('X::Undeclared',
            :what<Variable>, :symbol($name)
          )
        ) if !self.is-resolved
          && ($name eq 'pi' || $name eq 'tau' || $name eq 'e');

        if self.is-resolved
          && !self.feed-stage
          && (nqp::istype(
               (my $resolution := self.resolution),RakuAST::CompileTimeValue
              ) || nqp::can($resolution,'maybe-compile-time-value')
             ) {
            my $routine := nqp::istype($resolution,RakuAST::CompileTimeValue)
              ?? self.resolved-value
              !! self.resolution.maybe-compile-time-value;

            if nqp::isconcrete($routine)
              && nqp::istype($routine,Code)
              && nqp::can($routine,'signature') {
                my $sig := $routine.signature;
                my @types;
                my @flags;
                my $ok := 1;
                my @args := self.IMPL-UNWRAP-LIST(self.args.args);

                for @args {
                    my $type := $_.IMPL-STATIC-ARG-TYPE;
                    my $HOW  := $type.HOW;

                    # No istype relation holds between a definite type
                    # and a nominal one, Mu:D and Any included, so the
                    # trial bind would call any such pairing impossible.
                    $type := $HOW.base_type($type)
                      if nqp::istype($HOW,Metamodel::DefiniteHOW);

                    nqp::push(@types,$type);
                    $ok := 0 if nqp::eqaddr($type,Mu); # Don't know the type
                    last unless $ok;

                    # Avoid side-effects of comparing subset
                    $ok := 0 if nqp::istype($HOW,Metamodel::SubsetHOW);

                    # These bind at instantiation time
                    $ok := 0 if nqp::istype($HOW,Metamodel::GenericHOW);

                    nqp::push(@flags,nqp::objprimspec($type));
                }

                if $ok {
                    if nqp::elems(@types) == 1 {

                        # The literal kind covers a constant quoted string as
                        # well as the literal nodes, so a string passed to an
                        # `int` parameter is refused here rather than failing
                        # to unbox at run time.
                        nqp::bindpos(@flags,0,
                          nqp::atpos(@args,0).IMPL-PRIMSPEC +| $ARG_IS_LITERAL
                        );
                    }
                    elsif nqp::elems(@types) == 2 {

                        # A native-paired literal is passed in its native
                        # form, so it is diagnosed with the native reading,
                        # which also rules out a candidate that takes a
                        # native `is rw` parameter.
                        my $paired := self.args.IMPL-NATIVE-PAIRED-LITERAL;
                        nqp::bindpos(
                          @flags,
                          nqp::not_i(nqp::eqaddr(nqp::atpos(@args,0),$paired)),
                          $paired.IMPL-PRIMSPEC +| $ARG_IS_LITERAL
                        ) if nqp::not_i(nqp::isnull($paired))
                          && $paired.IMPL-PRIMSPEC;
                    }

                    my $ct_result := nqp::p6trialbind($sig, @types, @flags);
                    my @ct_result_multi;

                    @ct_result_multi := $routine.analyze_dispatch(
                      @types, @flags
                    ) if nqp::can($routine,'is_dispatcher')
                      && $routine.is_dispatcher
                      && $routine.onlystar;

                    # Typecheck failure?
                    if $ct_result == -1
                      || @ct_result_multi
                      && nqp::atpos(@ct_result_multi,0) == -1 {
                        my @arg_names;
                        my int $i := -1;
                        while ++$i < +@types {
                            @arg_names.push(
                                @flags[$i] == 1  ?? 'int' !!
                                @flags[$i] == 2  ?? 'num' !!
                                @flags[$i] == 3  ?? 'str' !!
                                @flags[$i] == 10 ?? 'uint' !!
                                @types[$i].HOW.name(@types[$i]));
                        }

                        my $protoguilt := @ct_result_multi && $ct_result == -1;
                        my $signature := nqp::can($routine,'is_dispatcher')
                          && $routine.is_dispatcher
                          && !$protoguilt
                          ?? self.IMPL-MULTI-SIG-LIST($routine)
                          !! [try $routine.signature.gist];

                        self.add-sorry(
                          $resolver.build-exception('X::TypeCheck::Argument',
                            :objname($name),
                            :$signature,
                            :arguments(@arg_names),
                            :$protoguilt
                          )
                        );
                    }

                    else {
                        # The call is settled at compile time, so the chosen
                        # candidate's native return type describes the result.
                        # The flags above read a lone literal as native to
                        # diagnose an impossible dispatch, so the recording
                        # re-reads the arguments as the call site passes
                        # them, through the same analysis the inline pass
                        # and the argument emission use.
                        my @info := self.IMPL-CT-ARG-TYPES($resolver, @args);
                        if nqp::elems(@info) {
                            my $ret := self.IMPL-NATIVE-RETURN-TYPE(
                              $routine,
                              nqp::atpos(@info,0),
                              nqp::atpos(@info,1)
                            );
                            nqp::bindattr(self,RakuAST::Call::Name,
                              '$!native-return-type',$ret
                            ) unless nqp::isnull($ret);
                        }
                    }
                }

                # A callee that is not a dispatcher promises its declared
                # return type however the arguments bind, and a closure
                # clone shares its signature, so the promise holds even
                # when the analysis settled nothing. A callee compiled
                # under the soft pragma can be wrapped at run time, so it
                # promises nothing.
                nqp::bindattr(self,RakuAST::Call::Name,
                  '$!native-return-type',$routine.returns
                ) if nqp::not_i(nqp::objprimspec($!native-return-type))
                  && !(nqp::can($routine,'is_dispatcher')
                        && $routine.is_dispatcher
                      )
                  && !(nqp::can($routine,'rw') && $routine.rw)
                  && !(nqp::can($routine,'soft') && $routine.soft)
                  && nqp::can($routine,'returns')
                  && nqp::objprimspec($routine.returns);
            }
        }
    }

    method IMPL-MULTI-SIG-LIST($dispatcher) {
        my @sigs := [];
        for $dispatcher.dispatchees {
            @sigs.push("\n    " ~ $_.signature.gist);
        }
        @sigs
    }

    # Set by the optimize pass when the resolved callee's lexical is bound
    # once, so the callee lookup can be compiled as a static one the VM
    # resolves a single time.
    has int $!callstatic;

    method IMPL-SET-CALLSTATIC(int $on) {
        nqp::bindattr_i(self, RakuAST::Call::Name, '$!callstatic', $on)
    }

    method IMPL-CALL-OP() { $!callstatic ?? 'callstatic' !! 'call' }

    # Set by the optimize pass when the argument types decide the dispatch
    # at compile time: the routine, for a multi the chosen candidate, whose
    # inline info, when it has any, is spliced in place of the call.
    has Mu $!ct-inline-candidate;

    method IMPL-SET-CT-INLINE-CANDIDATE(Mu $routine) {
        nqp::bindattr(self, RakuAST::Call::Name, '$!ct-inline-candidate', $routine)
    }

    method IMPL-CLEAR-CT-INLINE-CANDIDATE() {
        nqp::bindattr(self, RakuAST::Call::Name, '$!ct-inline-candidate', nqp::null())
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        if nqp::isconcrete($!ct-inline-candidate) {
            my $info := nqp::getattr($!ct-inline-candidate, Routine, '$!inline_info');
            if nqp::isconcrete($info) && nqp::istype($info, QAST::Node) {
                my @args-qast;
                for self.IMPL-UNWRAP-LIST(self.args.args) {
                    nqp::push(@args-qast, $_.IMPL-TO-QAST($context));
                }
                my $inlined := self.IMPL-CT-INLINE-QAST($context, $!ct-inline-candidate, @args-qast);
                return $inlined unless nqp::isnull($inlined);
            }
        }
        my $call := QAST::Op.new( :op('call') );
        if $!name.is-identifier {
            if !self.is-resolved && $!name.canonicalize eq 'die' {
                $call.op('die');
            }
            else {
                my $name;
                if self.is-resolved || !$*COMPILING_CORE_SETTING && !$*IMPL-COMPILE-DYNAMICALLY {
                    $name := self.resolution.lexical-name;
                }
                else {
                    $name := '&' ~ $!name.canonicalize;
                }
                $call.name($name);
                $call.op('callstatic') if $!callstatic;
            }
        }
        else {
            if my $op := $!name.IMPL-IS-NQP-OP {
                return RakuAST::Nqp.new($op, self.args).IMPL-TO-QAST($context);
            }
            elsif $!name.is-package-lookup {
                return self.is-resolved && !$!name.is-global-lookup
                    ?? QAST::Op.new(:op<who>, self.resolution.IMPL-LOOKUP-QAST($context))
                    !! $!name.IMPL-QAST-PACKAGE-LOOKUP(
                        $context,
                        $!package
                    );
            }
            elsif $!name.is-indirect-lookup {
                return $!name.IMPL-QAST-INDIRECT-LOOKUP($context);
            }
            else {
                $call.push(
                    self.is-resolved
                        ?? self.resolution.IMPL-LOOKUP-QAST($context)
                        !! $!lexical
                            ?? $!name.IMPL-QAST-PACKAGE-LOOKUP(
                                $context,
                                $!package,
                                :lexical($!lexical),
                                :sigil<&>,
                                :global-fallback,
                            )
                            !! $!name.IMPL-QAST-PACKAGE-LOOKUP(
                                $context,
                                $!package,
                                :sigil<&>,
                                :global-fallback,
                            )
                );
            }
        }
        self.args.IMPL-ADD-QAST-ARGS($context, $call, :native-pairing);

        # Add return value from signature if this is a return without args
        my $block := $!block;
        if $!name.canonicalize eq 'return'
            && $block && $block.signature && (my $ret := $block.signature.returns)
            && $ret.has-compile-time-value
            && (nqp::isconcrete($ret.maybe-compile-time-value) || nqp::istype($ret.maybe-compile-time-value, Nil))
        {
            $call.push(QAST::WVal.new(:value($ret.maybe-compile-time-value)));
        }

        # A call the check-time analysis settled on one candidate carries
        # that candidate's native return type. This takes precedence over
        # the callstatic return copy: the copy's Want offers the raw return
        # only in its own kind, so a context wanting a different native kind
        # falls back to the boxed default and the unbox dies, where this
        # Want widens across native kinds. A dispatcher leaves its return to
        # its candidates, which the copy declines to guess at, so a settled
        # multi is covered here as well.
        my $qast := self.IMPL-SIMPLIFY-REF-ARGS($call);
        nqp::objprimspec($!native-return-type)
          ?? self.IMPL-NATIVE-RETURN-WANT($qast, $!native-return-type)
          !! $!callstatic
            ?? self.IMPL-COPY-RETURNS($qast)
            !! $qast
    }

    # Copy the resolved callee's declared return type onto the call node, so
    # code generation downstream may act on it. A native return keeps the
    # bare call as the default of a Want, since the routine may still escape
    # with a Failure or a Nil that only the boxed object can carry, and the
    # native alternatives unbox raw. Only a callee bound once is trusted,
    # the condition the static callee lookup already established, and a
    # dispatcher is left alone since its candidates decide their own
    # returns, as is an rw callee, whose return is its container.
    method IMPL-COPY-RETURNS(Mu $call) {
        # The attribute reads assume the stock Routine layout; a routine of
        # another lineage declines rather than breaks the compile.
        CATCH {
            return $call;
        }
        my $decl := self.resolution;
        return $call unless nqp::istype($decl, RakuAST::CompileTimeValue)
            || nqp::can($decl, 'maybe-compile-time-value');
        my $routine := nqp::istype($decl, RakuAST::CompileTimeValue)
            ?? $decl.compile-time-value
            !! $decl.maybe-compile-time-value;
        # An our-scoped callee imports as its Scalar container, whose value a
        # later assignment can replace, so it promises no return type.
        return $call if nqp::iscont($routine);
        return $call unless nqp::isconcrete($routine)
            && nqp::istype($routine, Routine);
        # Attribute reads rather than the rw, is_dispatcher, and returns
        # methods: this runs for every marked call, and dispatching against
        # the setting's own meta-objects during its compile is pathologically
        # slow in the compiling process.
        return $call if nqp::bitand_i(
            nqp::getattr_i($routine, Routine, '$!flags'), 0x01);
        return $call if nqp::defined(
            nqp::getattr($routine, Routine, '@!dispatchees'));
        my $signature := nqp::getattr($routine, Code, '$!signature');
        return $call unless nqp::isconcrete($signature);
        my $returns := nqp::ifnull(
            nqp::getattr($signature, Signature, '$!returns'), Mu);
        return $call if $returns =:= Mu;
        if nqp::objprimspec($returns) {
            $call := self.IMPL-NATIVE-RETURN-WANT($call, $returns);
        }
        else {
            $call.returns($returns);
        }
        $call
    }

    # A call to callframe compiles, since the frame calling it would otherwise
    # be the interpreter's own.
    method IMPL-CAN-INTERPRET() {
        (
            $!name.is-identifier && $!name.canonicalize ne 'EVAL' && self.is-resolved
                && nqp::istype(self.resolution, RakuAST::CompileTimeValue)
                && !self.IMPL-RESOLVES-TO-SETTING('&callframe')
        )
        && self.args.IMPL-CAN-INTERPRET
    }

    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx) {
        my $resolved := self.resolved-value;
        my @args := self.args.IMPL-INTERPRET($ctx);
        my @pos := @args[0];
        my %named := @args[1];
        $resolved(|@pos, |%named);
    }
}

# The same as RakuAST::Call::Name, but will deparse without parentheses
class RakuAST::Call::Name::WithoutParentheses
  is RakuAST::Call::Name { }

# A call to any term (the postfix () operator).
class RakuAST::Call::Term
  is RakuAST::Postfixish
  does RakuAST::Call
{
    method new(RakuAST::ArgList :$args) {
        my $obj := nqp::create(self);
        $obj.replace-args($args // RakuAST::ArgList.new);
        $obj
    }

    method visit-children(Code $visitor) {
        $visitor(self.args);
    }

    method default-operator-properties() { OperatorProperties.postfix('()') }

    method can-be-used-with-hyper() { True }

    method IMPL-POSTFIX-QAST(RakuAST::IMPL::QASTContext $context, Mu $callee-qast) {
        my $call := QAST::Op.new( :op('call'), $callee-qast );
        self.args.IMPL-ADD-QAST-ARGS($context, $call, :native-pairing);
        $call
    }

    method IMPL-POSTFIX-HYPER-QAST(RakuAST::IMPL::QASTContext $context, Mu $operand-qast) {
        my $call := QAST::Op.new(
            :op<call>,
            :name('&METAOP_HYPER_CALL'),
            $operand-qast,
        );
        self.args.IMPL-ADD-QAST-ARGS($context, $call);
        $call
    }

    method IMPL-CAN-INTERPRET() {
        self.args.IMPL-CAN-INTERPRET
    }

    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx, Code $operand) {
        my $code := $operand();
        my @args := self.args.IMPL-INTERPRET($ctx);
        my @pos := @args[0];
        my %named := @args[1];
        $code(|@pos, |%named)
    }
}

# The base of all method call like things.
class RakuAST::Call::Methodish
  is RakuAST::Postfixish
  does RakuAST::Call
{
    has str $!dispatcher;

    # Whether the result may come from foreign code and so needs hllize
    method IMPL-HLLIZE-RESULT() { 1 }

    # Set when the optimize pass has marked a `.=` call on the topic for inlining
    # the method-call-and-assign dispatcher away.
    has int $!inline;

    # expected to be '.?' | '.+' | '.*' | '.=' but custom ones will be codegenned also
    method set-dispatcher($dispatch) {
        nqp::bindattr_s(self, RakuAST::Call::Methodish, '$!dispatcher',
          $dispatch && $dispatch ne '.' ?? "dispatch:<$dispatch>" !! ""
        );
    }
    method dispatcher() { $!dispatcher // "" }
    method dispatch() {
        $!dispatcher
          ?? nqp::substr($!dispatcher, 10, nqp::chars($!dispatcher) - 11)
          !! ""
    }

    method IMPL-SET-INLINE() {
        nqp::bindattr_i(self, RakuAST::Call::Methodish, '$!inline', 1)
    }
    method IMPL-INLINE() { $!inline }

    method default-properties(str $default) {
        OperatorProperties.postfix(self.dispatch || $default)
    }

    method IMPL-PRIMES() { 3 }
}

# A call to a method identified by a name. Some names (like WHAT and HOW) are
# compiled into primitive operations rather than really being method calls.
class RakuAST::Call::Method
  is RakuAST::Call::Methodish
  does RakuAST::ImplicitLookups
  does RakuAST::BeginTime
  does RakuAST::CheckTime
{
    has RakuAST::Name $.name;

    method new(
         RakuAST::Name :$name!,
      RakuAST::ArgList :$args,
                   str :$dispatch
    ) {
        my $obj := nqp::create(self);

        nqp::bindattr($obj, RakuAST::Call::Method, '$!name', $name);
        $obj.replace-args($args // RakuAST::ArgList.new);

        $obj.set-dispatcher($dispatch);
        $obj
    }

    method visit-children(Code $visitor) {
        $visitor($!name);
        $visitor(self.args);
    }

    method default-operator-properties() { self.default-properties(".") }

    method macroish() {
        $!name.is-identifier
          && (my $name := $!name.canonicalize)
          && nqp::istrue(self.IMPL-SPECIAL-OP($name))
    }

    # A special op like .WHAT is a primitive op on the value itself, so
    # its result is never foreign and .WHAT of a VM array stays BOOTArray.
    method IMPL-HLLIZE-RESULT() { !self.macroish }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        my @lookups := [];
        if $!name {
            my @parts := nqp::clone($!name.IMPL-UNWRAP-LIST($!name.parts));
            @parts.pop;
            if @parts {
                @lookups.push:
                    RakuAST::Type::Simple.new: RakuAST::Name.new: |@parts;
            }
        }
        @lookups
    }

    method IMPL-SPECIAL-OP(str $name) {
        my constant SPECIAL-OPS := nqp::hash(
            'WHAT',     'what',
            'HOW',      'how',
            'WHO',      'who',
            'WHERE',    'where',
            'VAR',      'p6var',
            'REPR',     'p6reprname',
            'DEFINITE', 'p6definite',
        );
        SPECIAL-OPS{$name}
    }

    # Special-op postfixes (.WHAT, .HOW, .VAR, .DEFINITE, etc.) compile to
    # primitive nqp:: ops, not real method calls, so they sit outside the
    # priming machinery. `(5 ~~ *).WHAT` must therefore evaluate `(5 ~~ *)`
    # to a WhateverCode and then take its WHAT, rather than being absorbed
    # into a primed `{ (5 ~~ $_).WHAT }`.
    method IMPL-PRIMES() {
        $!name.is-identifier && nqp::istrue(self.IMPL-SPECIAL-OP($!name.canonicalize))
            ?? 0
            !! 3
    }

    method IMPL-POSTFIX-QAST(RakuAST::IMPL::QASTContext $context, Mu $invocant-qast) {
        my $name := $!name.canonicalize;
        my $call;
        my int $inline-dot;
        if $name {
            my @parts := nqp::split('::', $name);
            if nqp::elems(@parts) == 1 {
                my $dispatcher := self.dispatcher;
                if $dispatcher eq 'dispatch:<.?>' && $!name.is-identifier {
                    # A maybe-method call ($obj.?meth) with a known method
                    # name. Resolve the method through the invocant's
                    # metaclass and call it, or produce Nil. Going through the
                    # raku-meth-call-me-maybe dispatcher rather than a
                    # dispatch:<.?> method call lets this reach any object with
                    # a metaclass, not only Mu-rooted ones.
                    my $temp := QAST::Node.unique('inv_once');
                    my $stmts := QAST::Stmts.new(
                        QAST::Op.new(
                            :op('bind'),
                            QAST::Var.new( :name($temp), :scope('local'), :decl('var') ),
                            $invocant-qast
                        ),
                        $call := QAST::Op.new(
                            :op('dispatch'),
                            QAST::SVal.new( :value('raku-meth-call-me-maybe') ),
                            QAST::Op.new(
                                :op('decont'),
                                QAST::Var.new( :name($temp), :scope('local') ),
                            ),
                            QAST::SVal.new( :value($name) ),
                            QAST::Var.new( :name($temp), :scope('local') ),
                        )
                    );
                    self.args.IMPL-ADD-QAST-ARGS($context, $call);
                    return $stmts;
                }

                if $dispatcher {
                    # A method call going through a dispatch: method
                    $call := QAST::Op.new(
                        :op('callmethod'),
                        :name($dispatcher),
                        $invocant-qast,
                        QAST::SVal.new(:value($name))
                    );
                    $inline-dot := self.IMPL-INLINE && $dispatcher eq 'dispatch:<.=>';
                }
                else {
                    my $op := self.IMPL-SPECIAL-OP($name);
                    $call  := $op
                       # Not really a method call, just using that syntax
                       ?? QAST::Op.new(:$op, $invocant-qast)
                       # A standard method call
                       !! QAST::Op.new(:op('callmethod'), :$name, $invocant-qast);
                }
            }
            else {
                # Emit the qualifier through its own QAST so a name that does
                # not resolve at compile time (for example a type only loaded
                # by the consuming program) becomes a runtime lookup rather
                # than a compile-time failure.
                my $qualified-qast :=
                  self.get-implicit-lookups[0].IMPL-EXPR-QAST($context);
                $name := @parts[ nqp::elems(@parts)-1 ];
                my $dispatcher := self.dispatcher;

                if $dispatcher {
                    $call := QAST::Op.new:
                        :op('callmethod'),
                        :name($dispatcher),
                        QAST::SVal.new( :value('dispatch:<::>') ),
                        $invocant-qast,
                        QAST::SVal.new(:value($name)),
                        $qualified-qast;
                }
                else {
                    my $temp := QAST::Node.unique('inv_once');
                    my $stmts := QAST::Stmts.new(
                        QAST::Op.new(
                            :op('bind'),
                            QAST::Var.new( :name($temp), :scope('local'), :decl('var') ),
                            $invocant-qast
                        ),
                        $call := QAST::Op.new(
                            :op('dispatch'),
                            QAST::SVal.new( :value('raku-meth-call-qualified') ),
                            QAST::Op.new(
                                :op('decont'),
                                QAST::Var.new( :name($temp), :scope('local') ),
                            ),
                            QAST::SVal.new(:value($name)),
                            $qualified-qast,
                            QAST::Var.new( :name($temp), :scope('local') ),
                        )
                    );
                    self.args.IMPL-ADD-QAST-ARGS($context, $call);
                    return $stmts;
                }
            }
        }
        else {
            nqp::die('Qualified method calls NYI');
        }
        self.args.IMPL-ADD-QAST-ARGS($context, $call);
        $inline-dot ?? self.IMPL-INLINE-DOT-ASSIGN($call) !! $call
    }

    method can-be-used-with-hyper() { True }

    method IMPL-POSTFIX-HYPER-QAST(RakuAST::IMPL::QASTContext $context, Mu $operand-qast) {
        my $name := $!name.canonicalize;
        my $call;
        if $name {
            my @parts := nqp::split('::', $name);

            if nqp::elems(@parts) == 1 {
                my $dispatcher := self.dispatcher;

                $call := $dispatcher
                  ?? QAST::Op.new:
                       :op('callmethod'), :name('dispatch:<hyper>'),
                       $operand-qast,
                       QAST::SVal.new( :value($name) ),
                       QAST::SVal.new( :value($dispatcher) ),
                       QAST::SVal.new( :value($name) )
                  !! QAST::Op.new:
                       :op('callmethod'), :name('dispatch:<hyper>'),
                       $operand-qast,
                       QAST::SVal.new( :value('') ),
                       QAST::SVal.new( :value($name) );
            }
            else {
                my $qualified-qast :=
                  self.get-implicit-lookups[0].IMPL-EXPR-QAST($context);
                $name := @parts[ nqp::elems(@parts)-1 ];
                my $dispatcher := self.dispatcher;

                $call := $dispatcher
                  ?? QAST::Op.new:
                       :op('callmethod'), :name('dispatch:<hyper>'),
                       $operand-qast,
                       QAST::SVal.new( :value($name) ),
                       QAST::SVal.new( :value($dispatcher) ),
                       QAST::SVal.new( :value('dispatch:<::>') ),
                       QAST::SVal.new( :value($name) ),
                       $qualified-qast
                  !! QAST::Op.new:
                       :op('callmethod'), :name('dispatch:<hyper>'),
                       $operand-qast,
                       QAST::SVal.new( :value($name) ),
                       QAST::SVal.new( :value('dispatch:<::>') ),
                       QAST::SVal.new( :value($name) ),
                       $qualified-qast;
            }
        }
        else {
            nqp::die('Qualified method calls NYI');
        }
        self.args.IMPL-ADD-QAST-ARGS($context, $call);
        $call
    }

    method IMPL-CAN-INTERPRET() { $!name.is-identifier && $!name.canonicalize ne 'EVAL' && self.args.IMPL-CAN-INTERPRET }

    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx, Mu $invocant-compiler) {
        my $invocant := $invocant-compiler();
        my $name := $!name.canonicalize;
        my $dispatcher := self.dispatcher;
        if $dispatcher {
            my @args := self.args.IMPL-INTERPRET($ctx);
            my @pos := @args[0];
            my %named := @args[1];
            if $dispatcher eq 'dispatch:<.?>' {
                my $obj := nqp::decont($invocant);
                nqp::isconcrete(nqp::decont(nqp::how_nd($obj).find_method($obj, $name)))
                  ?? $invocant."$name"(|@pos, |%named)
                  !! Nil
            }
            else {
                $invocant."$dispatcher"($name, |@pos, |%named)
            }
        }
        elsif $name eq 'WHAT' {
            $invocant.WHAT
        }
        elsif $name eq 'HOW' {
            $invocant.HOW
        }
        elsif $name eq 'WHO' {
            $invocant.WHO
        }
        elsif $name eq 'WHERE' {
            nqp::box_i(nqp::where($invocant), Int)
        }
        elsif $name eq 'VAR' {
            if nqp::isconcrete_nd($invocant) && nqp::iscont($invocant) {
                my $var := nqp::create(ScalarVAR);
                nqp::bindattr($var, Scalar, '$!value', $invocant);
                $var
            }
            else {
                $invocant
            }
        }
        elsif $name eq 'REPR' {
            nqp::box_s(nqp::reprname($invocant), Str)
        }
        elsif $name eq 'DEFINITE' {
            nqp::isconcrete($invocant) ?? True !! False
        }
        else {
            my @args := self.args.IMPL-INTERPRET($ctx);
            my @pos := @args[0];
            my %named := @args[1];
            $invocant."$name"(|@pos, |%named)
        }
    }

    method PERFORM-BEGIN(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        my constant RETURNISH := nqp::hash(
          'return',    1,
          'return-rw', 1,
          'fail',      1,
          'nextsame',  1,
          'nextwith',  1,
          'EVAL',      1,
          'EVALFILE',  1
        );
        if nqp::existskey(RETURNISH, $!name.canonicalize) {
            my $routine := $resolver.find-attach-target('routine');
            if $routine {
                $routine.set-may-use-return(True);
            }
        }
    }

    method PERFORM-CHECK(
      RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        if self.macroish && self.args.has-args {
            self.add-sorry:
              $resolver.build-exception: 'X::Syntax::Argument::MOPMacro',
                macro => $!name.canonicalize;
        }

        if self.macroish && self.dispatcher {
            self.add-sorry:
              $resolver.build-exception: 'X::AdHoc',
                  payload => 'Cannot use ' ~ self.dispatch ~ ' on a non-identifier method call';
        }
    }
}

# A call to a method with a quoted name.
class RakuAST::Call::QuotedMethod
  is RakuAST::Call::Methodish
  does RakuAST::BeginTime
{
    has RakuAST::QuotedString   $.name;
    has Mu $!package;

    method new(
      RakuAST::QuotedString :$name!,
           RakuAST::ArgList :$args,
                        str :$dispatch
    ) {
        my $obj := nqp::create(self);

        nqp::bindattr($obj, RakuAST::Call::QuotedMethod, '$!name', $name);
        $obj.replace-args($args // RakuAST::ArgList.new);

        $obj.set-dispatcher($dispatch);
        $obj
    }

    method visit-children(Code $visitor) {
        $visitor($!name);
        $visitor(self.args);
    }

    method default-operator-properties() { self.default-properties(".") }

    method can-be-used-with-hyper() { True }

    method PERFORM-BEGIN(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        nqp::bindattr(self, RakuAST::Call::QuotedMethod, '$!package', $resolver.current-package);
        my $routine := $resolver.find-attach-target('routine');
        if $routine {
            $routine.set-may-use-return(True);
        }
    }

    method IMPL-POSTFIX-QAST(RakuAST::IMPL::QASTContext $context, Mu $invocant-qast) {
        my $name-qast := QAST::Op.new( :op<unbox_s>, $!name.IMPL-TO-QAST($context) );
        my $dispatcher := self.dispatcher;

        my $call := $dispatcher
          ?? $dispatcher eq 'dispatch:<!>'
            ?? QAST::Op.new( :op('callmethod'), :name($dispatcher), $invocant-qast, $name-qast, QAST::WVal.new(:value($!package)) )
            !! QAST::Op.new( :op('callmethod'), :name($dispatcher), $invocant-qast, $name-qast )
          !! QAST::Op.new( :op('callmethod'), $invocant-qast, $name-qast );
        self.args.IMPL-ADD-QAST-ARGS($context, $call);
        $call
    }

    method IMPL-POSTFIX-HYPER-QAST(RakuAST::IMPL::QASTContext $context, Mu $operand-qast) {
        my $name-qast := QAST::Op.new( :op<unbox_s>, $!name.IMPL-TO-QAST($context) );
        my $call;
        my $dispatcher := self.dispatcher;

        if $dispatcher {
            my $name-var := QAST::Node.unique: 'nodal-name';
            my $nodal-name := QAST::Op.new: :op<bind>,
                QAST::Var.new(:name($name-var), :scope<lexical>, :decl<var>),
                $name-qast;
            $call := QAST::Op.new:
                :op('callmethod'), :name('dispatch:<hyper>'),
                $operand-qast,
                $nodal-name,
                QAST::SVal.new( :value($dispatcher) ),
                QAST::Var.new: :name($name-var), :scope<lexical>
        }
        else {
            $call := QAST::Op.new:
                :op('callmethod'), :name('dispatch:<hyper>'),
                $operand-qast,
                QAST::SVal.new( :value('') ),
                $name-qast;
        }
        self.args.IMPL-ADD-QAST-ARGS($context, $call);
        $call
    }
}

# A call to a private method.
class RakuAST::Call::PrivateMethod
  is RakuAST::Call::Methodish
  does RakuAST::Lookup
  does RakuAST::ImplicitLookups
  does RakuAST::ParseTime
  does RakuAST::CheckTime
{
    has RakuAST::Name $.name;
    has Mu $!package;

    method new(RakuAST::Name :$name!, RakuAST::ArgList :$args) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::Call::PrivateMethod, '$!name', $name);
        $obj.replace-args($args // RakuAST::ArgList.new);
        $obj
    }

    method visit-children(Code $visitor) {
        $visitor($!name);
        $visitor(self.args);
    }

    method default-operator-properties() { OperatorProperties.postfix('!') }

    method needs-resolution() { False }

    method can-be-used-with-hyper() { True }

    method PERFORM-PARSE(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        nqp::bindattr(self, RakuAST::Call::PrivateMethod, '$!package', $resolver.current-package);
        if $!name.is-multi-part {
            my @parts := nqp::clone($!name.IMPL-UNWRAP-LIST($!name.parts));
            my $name := nqp::pop(@parts);
            my $package-name := RakuAST::Name.new(|@parts);
            my $resolution := $resolver.resolve-name-constant($package-name);
            if $resolution {
                self.set-resolution($resolution);
            }
        }
        Nil
    }

    method PERFORM-CHECK(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        if self.is-resolved {
            my $methpkg := self.resolved-value;
            if $!name.is-multi-part {
                unless nqp::can($methpkg.HOW, 'is_trusted') && $methpkg.HOW.is_trusted($methpkg, $!package) {
                    self.add-sorry:
                        $resolver.build-exception: 'X::Method::Private::Permission',
                            :method(         $!name.last-part.name),
                            :source-package( $methpkg.HOW.name($methpkg)),
                            :calling-package( $!package.HOW.name($!package));
                }
            }
            else {
                unless nqp::can($methpkg.HOW, 'find_private_method') {
                    self.add-sorry:
                        $resolver.build-exception: 'X::Method::Private::Unqualified',
                            :method($!name.canonicalize);
                }
            }
        }
        else {
            unless nqp::can($!package.HOW, 'find_private_method') {
                self.add-sorry:
                    $resolver.build-exception: 'X::Method::Private::Unqualified',
                        :method($!name.canonicalize);
            }
        }

        if $!name.is-identifier {
            my $name := self.IMPL-UNWRAP-LIST($!name.parts)[0].name;
            my $package := $!package;
            if self.IMPL-PRIVATE-RESOLVABLE-AT-COMPILE($package) {
                my $meth := $package.HOW.find_private_method($package, $name);
                unless nqp::defined($meth) && $meth {
                    self.add-sorry:
                        $resolver.build-exception: 'X::Method::NotFound',
                            :method($!name.canonicalize), :typename($package.HOW.name($package)),
                            :private(True), :invocant($package), :in-class-call(True);
                }
            }
        }
    }

    # A private method can be resolved at compile time only from a concrete,
    # non-generic package that has already composed. A package still composing
    # (a trait applied at BEGIN compiles wrapper methods before its class
    # composes) may gain the method later, so those calls fall back to the
    # runtime private-method dispatch instead.
    method IMPL-PRIVATE-RESOLVABLE-AT-COMPILE(Mu $package) {
        nqp::can($package.HOW, 'archetypes')
          && !$package.HOW.archetypes.generic
          && !$package.HOW.archetypes.parametric
          && nqp::can($package.HOW, 'find_private_method')
          && (!nqp::can($package.HOW, 'is_composed')
                || $package.HOW.is_composed($package))
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [ RakuAST::Var::Lexical::Constant.new('::?CLASS') ]
    }

    method IMPL-POSTFIX-QAST(RakuAST::IMPL::QASTContext $context, Mu $invocant-qast) {
        my $call;
        if $!name.is-identifier {
            my $name := self.IMPL-UNWRAP-LIST($!name.parts)[0].name;
            my $package := $!package;
            if self.IMPL-PRIVATE-RESOLVABLE-AT-COMPILE($package) {
                my $meth := $package.HOW.find_private_method($package, $name);
                if nqp::defined($meth) && $meth {
                    $context.ensure-sc($meth);
                    my $call := QAST::Op.new(:op('call'), QAST::WVal.new( :value($meth) ), $invocant-qast);
                    self.args.IMPL-ADD-QAST-ARGS($context, $call);
                    return $call;
                }
                else {
                    nqp::die("Private method $name not found on " ~ $package.HOW.name($package));
                }
            }
            $call := QAST::Op.new(
                :op('dispatch'),
                QAST::SVal.new(:value('raku-meth-private')),
                $!package.HOW.archetypes.parametric
                  ?? self.get-implicit-lookups[0].IMPL-EXPR-QAST($context)
                  !! QAST::WVal.new(:value($!package)),
                QAST::SVal.new(:value($name)),
                $invocant-qast,
            );
        }
        else {
            $call := QAST::Op.new(
                :op('callmethod'),
                :name('dispatch:<!>'),
                $invocant-qast,
                RakuAST::StrLiteral.new($!name.last-part.name).IMPL-EXPR-QAST($context),
                self.resolution.IMPL-TO-QAST($context),
            );
        }
        self.args.IMPL-ADD-QAST-ARGS($context, $call);
        $call
    }

    method IMPL-POSTFIX-HYPER-QAST(RakuAST::IMPL::QASTContext $context, Mu $operand-qast) {
        my $name := $!name.last-part.name;
        # The package to look the private method up in: a qualified name
        # resolves it directly, an unqualified name uses the current package
        # (the parametric form going through the `::?CLASS` lookup, as the
        # non-hyper path does).
        my $package-qast;
        if $!name.is-multi-part {
            $package-qast := self.resolution.IMPL-TO-QAST($context);
        }
        elsif $!package.HOW.archetypes.parametric {
            $package-qast := self.get-implicit-lookups[0].IMPL-EXPR-QAST($context);
        }
        else {
            $context.ensure-sc($!package);
            $package-qast := QAST::WVal.new( :value($!package) );
        }
        my $call := QAST::Op.new:
            :op('callmethod'), :name('dispatch:<hyper>'),
            $operand-qast,
            QAST::SVal.new( :value($name) ),
            QAST::SVal.new( :value('dispatch:<!>') ),
            QAST::SVal.new( :value($name) ),
            $package-qast;
        self.args.IMPL-ADD-QAST-ARGS($context, $call);
        $call
    }
}

# A call to a meta-method.
class RakuAST::Call::MetaMethod
  is RakuAST::Call::Methodish
{
    # Not a RakuAST::Name like the other RakuAST::Call::* classes, because metamethod
    # names can only be simple identifiers. Not multiple parts and no colonpairs.
    has str $.name;

    method new(str :$name!, RakuAST::ArgList :$args) {
        my $obj := nqp::create(self);
        nqp::bindattr_s($obj, RakuAST::Call::MetaMethod, '$!name', $name);
        $obj.replace-args($args // RakuAST::ArgList.new);
        $obj
    }

    method visit-children(Code $visitor) {
        $visitor(self.args);
    }

    method default-operator-properties() { OperatorProperties.postfix('.^') }

    method IMPL-POSTFIX-QAST(RakuAST::IMPL::QASTContext $context, Mu $invocant-qast) {
        my $call := QAST::Op.new( :op('p6callmethodhow'), :name($!name), $invocant-qast );
        self.args.IMPL-ADD-QAST-ARGS($context, $call);
        $call
    }

    method can-be-used-with-hyper() { True }

    method IMPL-POSTFIX-HYPER-QAST(RakuAST::IMPL::QASTContext $context, Mu $invocant-qast) {
        # A meta-method acts on the meta-object, so the hyper has no effect: it
        # calls the meta-method once on the operand, matching the legacy
        # frontend (`@a>>.^name` is `@a.^name`).
        self.IMPL-POSTFIX-QAST($context, $invocant-qast)
    }
}

class RakuAST::Call::NameAsMethod
  is RakuAST::Call::Methodish
  does RakuAST::Lookup
  does RakuAST::BeginTime
  does RakuAST::CheckTime
{
    has RakuAST::Name $.name;

    method new(
         RakuAST::Name :$name!,
      RakuAST::ArgList :$args,
                   str :$dispatch
    ) {
        my $obj := nqp::create(self);

        nqp::bindattr($obj, RakuAST::Call::NameAsMethod, '$!name', $name);
        $obj.replace-args($args // RakuAST::ArgList.new);

        $obj.set-dispatcher($dispatch);
        $obj
    }

    method can-be-used-with-hyper() { True }

    method visit-children(Code $visitor) {
        $visitor($!name);
        $visitor(self.args);
    }

    method default-operator-properties() { self.default-properties('.&') }

    method needs-resolution(--> Bool) {
        ?$!name.is-identifier && !$!name.is-indirect-lookup
    }

    method PERFORM-BEGIN(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        # An indirect lookup is a runtime symbolic lookup, so it keeps no
        # compile-time resolution, as with Term::Name.
        my $resolved := $!name.is-indirect-lookup
            ?? Nil
            !! $resolver.resolve-name($!name, :sigil('&'));
        if $resolved {
            self.set-resolution($resolved);
        }

        my constant RETURNISH := nqp::hash(
          'return',    1,
          'return-rw', 1,
          'fail',      1,
          'nextsame',  1,
          'nextwith',  1,
          'EVAL',      1,
          'EVALFILE',  1
        );
        if nqp::existskey(RETURNISH, $!name.canonicalize) {
            my $routine := $resolver.find-attach-target('routine');
            if $routine {
                $routine.set-may-use-return(True);
            }
        }

        Nil
    }

    method PERFORM-CHECK(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        unless self.is-resolved {
            self.PERFORM-BEGIN($resolver, $context);
        }
    }

    method undeclared-symbol-details() {
        RakuAST::UndeclaredSymbolDescription::Routine.new($!name.canonicalize())
    }

    # A role body is compiled when the role is composed, which can precede
    # resolving a routine declared later in the file. Look such a callee up
    # by name at run time.
    method IMPL-CALLEE-QAST(RakuAST::IMPL::QASTContext $context) {
        self.is-resolved
            ?? self.resolution.IMPL-LOOKUP-QAST($context)
            !! QAST::Op.new( :op('getlexouter'), QAST::SVal.new( :value('&' ~ $!name.canonicalize) ) )
    }

    method IMPL-POSTFIX-QAST(RakuAST::IMPL::QASTContext $context, Mu $invocant-qast) {
        unless $!name.is-identifier {
            nqp::die('compiling complex call names NYI')
        }
        my $name-qast  := $!name.is-indirect-lookup
            ?? $!name.IMPL-QAST-INDIRECT-LOOKUP($context, :sigil('&'))
            !! self.IMPL-CALLEE-QAST($context);
        my $dispatcher := self.dispatcher;

        my $call := $dispatcher
            ?? QAST::Op.new(
                :op('callmethod'),
                :name($dispatcher),
                $invocant-qast,
                QAST::SVal.new( :value('dispatch:<var>')),
                $name-qast
            )
            !! QAST::Op.new(
                :op('call'),
                $name-qast,
                $invocant-qast
            );
        self.args.IMPL-ADD-QAST-ARGS($context, $call);
        $call
    }

    method IMPL-POSTFIX-HYPER-QAST(RakuAST::IMPL::QASTContext $context, Mu $operand-qast) {
        my $dispatcher := self.dispatcher;

        # The routine appears twice in the dispatch. A runtime indirect
        # lookup must run once and feed both positions, so its result is
        # bound to a temporary at the first and read back at the second.
        my $name-qast;
        my $name-again;
        if $!name.is-indirect-lookup {
            my str $tmp := QAST::Node.unique('indirect_var_method');
            $name-qast := QAST::Op.new(
                :op('bind'),
                QAST::Var.new( :name($tmp), :scope('local'), :decl('var') ),
                $!name.IMPL-QAST-INDIRECT-LOOKUP($context, :sigil('&'))
            );
            $name-again := QAST::Var.new( :name($tmp), :scope('local') );
        }
        else {
            $name-qast  := self.IMPL-CALLEE-QAST($context);
            $name-again := self.IMPL-CALLEE-QAST($context);
        }

        my $call := $dispatcher
            ?? QAST::Op.new:
                :op('callmethod'), :name('dispatch:<hyper>'),
                $operand-qast,
                $name-qast,
                QAST::SVal.new( :value($dispatcher) ),
                QAST::SVal.new( :value('dispatch:<var>') ),
                $name-again
            !! QAST::Op.new:
                :op('callmethod'), :name('dispatch:<hyper>'),
                $operand-qast,
                $name-qast,
                QAST::SVal.new( :value('dispatch:<var>') ),
                $name-again;
        self.args.IMPL-ADD-QAST-ARGS($context, $call);
        $call
    }
}

class RakuAST::Call::TermAsMethod
  is RakuAST::Call::Methodish
{
    has RakuAST::Term $.callee;

    method new(
         RakuAST::Term :$callee!,
      RakuAST::ArgList :$args,
                   str :$dispatch
    ) {
        my $obj := nqp::create(self);

        nqp::bindattr($obj, RakuAST::Call::TermAsMethod, '$!callee', $callee);
        $obj.replace-args($args // RakuAST::ArgList.new);

        $obj.set-dispatcher($dispatch);
        $obj
    }

    method can-be-used-with-hyper() { True }

    method visit-children(Code $visitor) {
        $visitor($!callee);
        $visitor(self.args);
    }

    method default-operator-properties() { self.default-properties('.&') }

    method IMPL-POSTFIX-QAST(RakuAST::IMPL::QASTContext $context, Mu $invocant-qast) {
        my $dispatcher := self.dispatcher;

        my $call := $dispatcher
            ?? QAST::Op.new(
                :op('callmethod'),
                :name($dispatcher),
                $invocant-qast,
                QAST::SVal.new( :value('dispatch:<var>')),
                $!callee.IMPL-EXPR-QAST($context),
            )
            !! QAST::Op.new(
                :op('callmethod'),
                :name('dispatch:<var>'),
                $invocant-qast,
                $!callee.IMPL-EXPR-QAST($context),
            );
        self.args.IMPL-ADD-QAST-ARGS($context, $call);
        $call
    }

    method IMPL-POSTFIX-HYPER-QAST(RakuAST::IMPL::QASTContext $context, Mu $operand-qast) {
        my $dispatcher := self.dispatcher;

        my $call := $dispatcher
            ?? QAST::Op.new:
                :op('callmethod'), :name('dispatch:<hyper>'),
                $operand-qast,
                $!callee.IMPL-EXPR-QAST($context),
                QAST::SVal.new( :value($dispatcher) ),
                QAST::SVal.new( :value('dispatch:<var>') ),
                $!callee.IMPL-EXPR-QAST($context)
            !! QAST::Op.new:
                :op('callmethod'), :name('dispatch:<hyper>'),
                $operand-qast,
                $!callee.IMPL-EXPR-QAST($context),
                QAST::SVal.new( :value('dispatch:<var>') ),
                $!callee.IMPL-EXPR-QAST($context);
        self.args.IMPL-ADD-QAST-ARGS($context, $call);
        $call
    }
}

# Base role for all stubs
class RakuAST::Stub
  is RakuAST::Term
  does RakuAST::ImplicitLookups
{
    has RakuAST::ArgList $.args;

    method new(RakuAST::ArgList :$args) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::Stub, '$!args', $args);
        $obj
    }

    method visit-children(Code $visitor) {
        $visitor($!args) if nqp::isconcrete($!args);
    }

    method PERFORM-CHECK(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        # A stub in the setting mentions X::StubCode before that class is
        # declared, so the begin time resolution of the implicit lookup
        # comes up empty. Retry now that the whole compilation unit has
        # been parsed, so the emitted code carries the resolved type
        # rather than a run time package walk from GLOBAL.
        my $lookup := self.get-implicit-lookups[0];
        $lookup.PERFORM-CHECK($resolver, $context) unless $lookup.is-resolved;
        True
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [ RakuAST::Type::Simple.from-identifier-parts('X','StubCode') ]
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        my $qast := QAST::Op.new(
          :op<callmethod>, :name<new>,
          self.get-implicit-lookups[0].IMPL-TO-QAST($context)
        );
        if $!args {
            my @args := self.IMPL-UNWRAP-LIST($!args.args);
            if nqp::elems(@args) {
                my $value := @args[0].IMPL-TO-QAST($context);
                $value.named("message");
                nqp::push($qast, $value);
            }
        }

        QAST::Op.new(
          :op<callstatic>, :name('&' ~ self.IMPL-FUNC-NAME),
          $qast
        )
    }
}

# the ... stub
class RakuAST::Stub::Fail
  is RakuAST::Stub
  does RakuAST::BeginTime
{
    method name() { '...' }
    method IMPL-FUNC-NAME() { 'fail' }

    method PERFORM-BEGIN(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        my $routine := $resolver.find-attach-target('routine');
        if $routine {
            $routine.set-may-use-return(True);
        }
    }
}

# the ??? stub
class RakuAST::Stub::Warn
  is RakuAST::Stub
{
    method name() { '???' }
    method IMPL-FUNC-NAME() { 'warn' }
}

# the !!! stub
class RakuAST::Stub::Die
  is RakuAST::Stub
{
    method name() { '!!!' }
    method IMPL-FUNC-NAME() { 'die' }
}
