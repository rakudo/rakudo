# A name. Names range from simple (a single identifier) up to rather more
# complex (including pseudo-packages, interpolated parts, etc.)
class RakuAST::Name
  is RakuAST::Node
  does RakuAST::ImplicitLookups
{
    has List $!parts;
    has List $.colonpairs;

    method new(*@parts, List :$colonpairs) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Name,'$!parts',@parts);

        if $colonpairs {
            for self.IMPL-UNWRAP-LIST($colonpairs) {
                $obj.add-colonpair($_);  # need typechecking
            }
        }

        $obj
    }

    method from-identifier(Str $identifier) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Name,
          '$!parts',nqp::list(RakuAST::Name::Part::Simple.new($identifier))
        );
        $obj
    }

    method from-identifier-parts(*@identifiers) {
        self.from-identifier-list(@identifiers)
    }

    method from-identifier-list(@identifiers) {
        my @parts;
        for @identifiers {
            nqp::istype($_,Str) || nqp::isstr($_)
              ?? @parts.push(RakuAST::Name::Part::Simple.new($_))
              !! nqp::die('Expected identifier parts to be Str, but got ' ~ $_.HOW.name($_));
        }
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Name,'$!parts',@parts);
        $obj
    }

    method add-colonpair(RakuAST::ColonPairish $pair) {
        nqp::push(
          ($!colonpairs
            // nqp::bindattr(self,RakuAST::Name,'$!colonpairs',[])
          ),
          $pair
        )
    }

    method set-colonpairs(@pairs) {
        nqp::bindattr(self,RakuAST::Name,'$!colonpairs',@pairs);
    }

    method colonpairs() {
        nqp::isconcrete($!colonpairs)
          ?? self.IMPL-WRAP-LIST($!colonpairs)
          !! nqp::create(List)
    }

    method parts() { self.IMPL-WRAP-LIST($!parts) }

    method first-part() { nqp::atpos($!parts,0) }

    method last-part() { nqp::atpos($!parts,-1) }

    method root-part() {
        my $parts := $!parts;
        nqp::elems($parts)
          ?? nqp::atpos(
               $parts,
               nqp::isgt_i(nqp::elems($parts),1)
                 && nqp::istype(
                      nqp::atpos($parts,0),RakuAST::Name::Part::EmptyEdge
                    )
             )
          !! nqp::die("Can't get root-part of empty name")
    }

    method is-multi-part(--> Bool) {
        my $parts := $!parts;
        nqp::isgt_i(nqp::elems($parts),1)
          && nqp::not_i(
               nqp::iseq_i(nqp::elems($parts),2)
                 && nqp::istype(
                      nqp::atpos($parts,0),RakuAST::Name::Part::EmptyEdge
                    )
             )
    }

    method is-identifier(--> Bool) {
        my $parts := $!parts;
        my $first := nqp::atpos($parts,0);

        nqp::iseq_i(nqp::elems($parts),1)
          && (nqp::istype($first,RakuAST::Name::Part::Simple)
                || nqp::istype($first,RakuAST::Name::Part::Expression)
                && $first.has-compile-time-name
                && nqp::iseq_i(nqp::index($first.name,'::'),-1)
             )
          || nqp::iseq_i(nqp::elems($parts),2)
               && (nqp::istype($first,RakuAST::Name::Part::EmptyEdge)
                    && (nqp::istype(
                          (my $second := nqp::atpos($parts,1)),
                          RakuAST::Name::Part::Simple
                        )
                        || nqp::istype($second,RakuAST::Name::Part::Expression)
                             && $second.has-compile-time-name
                             && nqp::iseq_i(nqp::index($second.name,'::'),-1)
                       )
                  )
    }

    method is-empty(--> Bool) {
        my $parts := $!parts;
        nqp::iseq_i(nqp::elems($parts),0)
          || (nqp::iseq_i(nqp::elems($parts),1)
               && nqp::atpos($parts,0).is-empty
             )
    }

    method is-anonymous(--> Bool) {
        my $parts := $!parts;
        nqp::iseq_i(nqp::elems($parts),2)
          && nqp::atpos($parts,0).is-empty
          && nqp::atpos($parts,1).is-empty # name is just '::'
    }

    # True when this name denotes a symbol that gets installed in a
    # scope.
    method is-installable(--> Bool) {
        nqp::not_i(self.is-empty) && nqp::not_i(self.is-anonymous)
    }

    method is-simple() {
        my int $n := nqp::elems(my $parts := $!parts);
        my int $i := -1;
        nqp::while(
          nqp::islt_i(++$i,$n)
            && nqp::istype(nqp::atpos($parts,$i),RakuAST::Name::Part::Simple),
          nqp::null
        );

        nqp::iseq_i($i,$n)
    }

    # Return the identifier if there is a single element identifier, or return
    # the empty string.  Can be used to either just check if the object is a
    # simple identifier, or also when the actual identifier is needed.
    method simple-identifier() {
        nqp::isconcrete(self)
          && nqp::iseq_i(nqp::elems(my $parts := $!parts),1)
          && nqp::istype(
               (my $obj := nqp::atpos($parts,0)),RakuAST::Name::Part::Simple
             )
          && ($obj.name // '')
    }

    method is-package-lookup(--> Bool) {
        nqp::elems($!parts)
          && nqp::istype(nqp::atpos($!parts,-1),RakuAST::Name::Part::EmptyEdge)
    }

    method base-name() {
        my @parts := nqp::clone($!parts);
        @parts.pop if self.is-package-lookup;
        my $name := RakuAST::Name.new(|@parts);
        $name.set-colonpairs(nqp::clone($!colonpairs)) if $!colonpairs;
        $name
    }

    method is-indirect-lookup(--> Bool) {
        my int $n := nqp::elems(my $parts := $!parts);
        my int $i := -1;
        nqp::until(
          nqp::iseq_i(++$i,$n)
            || nqp::istype(
                 nqp::atpos($parts,$i),RakuAST::Name::Part::Expression
               ),
          nqp::null
        );

        nqp::islt_i($i,$n)
    }

    method indirect-lookup-part() {
        nqp::atpos(
          (my $parts := $!parts),
          nqp::istype(nqp::atpos($parts,0),RakuAST::Name::Part::EmptyEdge)
        )
    }

    method has-colonpairs(--> Bool) { nqp::istrue($!colonpairs) }

    method IMPL-COLONPAIR-INDEX(str $key) {
        my $colonpairs := $!colonpairs;
        if $colonpairs && (my int $n := nqp::elems($colonpairs)) {
            my int $i := -1;
            nqp::until(
              nqp::iseq_i(++$i,$n)
                || nqp::atpos($colonpairs,$i).key eq $key,
              nqp::null
            );

            $i == $n ?? -1 !! $i
        }
        else {
            -1
        }
    }

    method has-colonpair(str $key) {
        self.IMPL-COLONPAIR-INDEX($key) >= 0
    }

    method first-colonpair($key) {
        (my int $index := self.IMPL-COLONPAIR-INDEX($key)) < 0
          ?? Nil
          !! nqp::atpos($!colonpairs,$index)
    }

    method without-colonpair(str $key) {
        my @parts := nqp::clone($!parts);
        my $name  := RakuAST::Name.new(|@parts);
        if $!colonpairs {
            for $!colonpairs {
                $name.add-colonpair($_)
                  if nqp::not_i(nqp::istype($_,RakuAST::ColonPair))
                  || $_.key ne $key;
            }
        }
        $name
    }

    method without-colonpairs() {
        my @parts := nqp::clone($!parts);
        my $name  := RakuAST::Name.new(|@parts);
        if $!colonpairs {
            for $!colonpairs {
                $name.add-colonpair($_)
                  unless nqp::istype($_,RakuAST::ColonPair);
            }
        }
        $name
    }

    method without-first-part() {
        my @parts := nqp::clone($!parts);
        @parts.shift;
        my $name := RakuAST::Name.new(|@parts);
        $name.set-colonpairs(nqp::clone($!colonpairs)) if $!colonpairs;
        $name
    }

    method visit-children(Code $visitor) {
        if nqp::isconcrete(self) {
            for $!parts {
                $_.visit-children($visitor);
            }
            if $!colonpairs {
                for $!colonpairs {
                    $visitor($_);
                }
            }
        }
    }

    method colonpair-suffix() {
        return '' unless $!colonpairs;

        my str $name := '';
        for $!colonpairs -> $cp {
            if nqp::istype($cp, RakuAST::ColonPairish) {
                CATCH {
                    if nqp::istype(
                         nqp::getpayload($_),RakuAST::Exception::TooComplex
                       ) {
                        my str $content := '';
                        my $origin := nqp::istype($cp,RakuAST::ColonPair::Value)
                          ?? $cp.value.origin
                          !! $cp.origin;
                        if nqp::isconcrete($origin)
                          && nqp::isconcrete($origin.source) {
                            $content := $origin.Str;
                            my int $last := nqp::chars($content) - 1;
                            $content := nqp::substr($content, 1, $last - 1)
                              if nqp::eqat($content,'[',0)
                              && nqp::eqat($content,']',$last)
                              || nqp::eqat($content,'(',0)
                              && nqp::eqat($content,')',$last);
                        }
                        else {
                            $cp.visit-children(-> $child {
                                $content := $content ~ $child.DEPARSE;
                            });
                        }
                        nqp::getpayload($_).set-name($content);
                        nqp::setmessage($_,nqp::getpayload($_).message);
                        $cp.IMPL-THROW-IF-COMPILING(
                          'X::Syntax::Extension::TooComplex', :name($content)
                        );
                    }
                    nqp::rethrow($_);
                }

                $name := $name ~ ':' ~ $cp.canonicalize;
            }
            else {
                nqp::die(
                  'canonicalize NYI for non-simple colonpairs: '
                     ~ $cp.HOW.name($cp)
                );
            }
        }
        $name
    }

    method canonicalize(:$colonpairs) {
        my $canon-parts := nqp::list_s;
        my int $first   := 1;

        for $!parts {
            if nqp::istype($_,RakuAST::Name::Part::Simple) {
                nqp::push_s($canon-parts,$_.name);
            }
            elsif nqp::istype($_,RakuAST::Name::Part::EmptyEdge) {
                nqp::push_s($canon-parts,'') unless $first;
            }
            elsif nqp::istype($_,RakuAST::Name::Part::Expression) {
                if $_.has-compile-time-name {
                    nqp::push_s($canon-parts,$_.name);
                }
                else {
                    nqp::push_s($canon-parts,'') if nqp::elems($!parts) == 1;
                    my $expr := $_.expr;
                    nqp::push_s(
                      $canon-parts,
                      '(' ~ ($expr.origin
                              ?? $expr.origin.Str
                              !! $expr.DEPARSE
                            ) ~ ')'
                    );
                }
            }
            else {
                nqp::die(
                  'canonicalize NYI for non-simple name part '
                    ~ $_.HOW.name($_)
                );
            }
            $first := 0;
        }

        my $name := nqp::join('::',$canon-parts);
        unless nqp::isconcrete($colonpairs) && !$colonpairs {
            $name := $name ~ self.colonpair-suffix;
        }
        $name
    }

    method is-pseudo-package(--> Bool) {
        my $first := nqp::atpos($!parts,0);

        nqp::istype($first,RakuAST::Name::Part::Simple)
          && $first.is-pseudo-package
               || nqp::istype($first,RakuAST::Name::Part::EmptyEdge)
    }

    method is-package-search(--> Bool) {
        nqp::istype(nqp::atpos($!parts,0),RakuAST::Name::Part::EmptyEdge)
    }

    method qualified-with(RakuAST::Name $target) {
        if self.is-global-lookup {
            self.without-first-part
        }
        else {
            my $qualified := nqp::clone(self);
            my @parts := nqp::clone(
              nqp::getattr($target,RakuAST::Name,'$!parts')
            );
            for $!parts {
                nqp::push(@parts,$_);
            }
            nqp::bindattr($qualified,RakuAST::Name,'$!parts',@parts);
            $qualified
        }
    }

    method is-global-lookup(--> Bool) {
        nqp::istype(
          (my $first := nqp::atpos($!parts,0)),
          RakuAST::Name::Part::Simple
        ) && $first.name eq 'GLOBAL'
    }

    method contains-pseudo-package-illegal-for-declaration() {
        my $first := $!parts[0];

        if self.is-identifier && $first.name eq 'GLOBAL' {
            'GLOBAL'
        }

        # Only a leading pseudo-package is illegal; nested it is an
        # ordinary part.
        else {
            nqp::istype($first,RakuAST::Name::Part::Simple)
              && ($first.is-pseudo-package || $first.name eq 'PROCESS')
              ?? $first.name
              !! Nil
        }
    }

    method dump-markers() {
        '【' ~ self.canonicalize ~ '】'
    }

    method IMPL-IS-NQP-OP() {
        nqp::iseq_i(nqp::elems(my $parts := $!parts),2)
          && nqp::istype(nqp::atpos($parts,0),RakuAST::Name::Part::Simple)
          && nqp::atpos($parts,0).name eq 'nqp'
          ?? nqp::atpos($parts,1).name
          !! ''
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [
          RakuAST::Type::Setting.from-identifier('&INDIRECT_NAME_LOOKUP'),
          RakuAST::Type::Setting.from-identifier('PseudoStash'),
        ]
    }

    method IMPL-LOOKUP-PARTS() {
        my @parts := nqp::clone($!parts);

        nqp::shift(@parts)
          if nqp::istype(nqp::atpos(@parts,0),RakuAST::Name::Part::EmptyEdge);

        if nqp::elems(@parts) && $!colonpairs {
            my $final := nqp::pop(@parts);
            $final := RakuAST::Name.from-identifier($final.name);
            $final.set-colonpairs($!colonpairs);
            nqp::push(
              @parts,RakuAST::Name::Part::Simple.new($final.canonicalize)
            );
        }
        @parts
    }

    method IMPL-QAST-PSEUDO-PACKAGE-LOOKUP(
      RakuAST::IMPL::QASTContext  $context, 
                             str :$sigil,
                             str :$twigil
    ) {
        my @parts := self.IMPL-LOOKUP-PARTS;
        my $final := nqp::atpos(@parts,-1);
        my $PseudoStash-lookup := nqp::atpos(self.get-implicit-lookups,1);

        my $result := QAST::Op.new(:op<callmethod>, :name<new>,
          $PseudoStash-lookup.IMPL-TO-QAST($context)
        );

        my int $first := 1;
        for @parts {
            # don't call .WHO on pseudo package itself, index into it instead
            if $first {
                $first := 0;
            }
            else { # get the Stash from all real packages
                $result := QAST::Op.new(:op<who>,$result);
            }
            $result := $_.IMPL-QAST-PSEUDO-PACKAGE-LOOKUP-PART(
              $context, $result, nqp::eqaddr($_,$final), :$sigil, :$twigil
            );
        }
        $result
    }

    method IMPL-QAST-PACKAGE-LOOKUP(
      RakuAST::IMPL::QASTContext  $context,
                              Mu  $start-package,
            RakuAST::Declaration :$lexical,
                             str :$sigil,
                             str :$twigil,
                            Bool :$global-fallback,
                            Bool :$global-root
    ) {
        my $qast;
        my $final := nqp::atpos($!parts,-1);
        my int $first;

        if self.is-global-lookup {
            $qast := QAST::Op.new(:op<getcurhllsym>,
              QAST::SVal.new(:value<GLOBAL>)
            );
            $first := 1;
        }
        elsif $lexical {
            nqp::die('Mismatch between lexical and package name')
                unless $lexical.lexical-name eq nqp::atpos($!parts,0).name;
            $first := 1;
            $qast := $lexical.IMPL-LOOKUP-QAST($context);
        }
        elsif $global-root {

            # Walk every part starting from the merged run-time GLOBAL
            # rather than a package fixed at compile time.
            $qast := QAST::Op.new(:op<getcurhllsym>,
              QAST::SVal.new(:value<GLOBAL>)
            );
        }
        else {
            $qast := QAST::WVal.new(:value($start-package));
        }
        if self.is-pseudo-package {
            $qast := self.IMPL-QAST-PSEUDO-PACKAGE-LOOKUP(
              $context, :$sigil, :$twigil
            );
        }
        else {
            my str $suffix := self.colonpair-suffix;
            for $!parts {
                # skip GLOBAL or lexically found 1st part, already taken care of
                if $first {
                    $first := 0;
                }
                # get the Stash from all real packages
                # Do .WHO on the current package, followed by the index into it
                else {
                    $qast := QAST::Op.new(:op<who>,$qast);
                    $qast := $_.IMPL-QAST-PACKAGE-LOOKUP-PART(
                      $context, $qast, nqp::eqaddr($_,$final),
                      :$sigil, :$twigil, :$global-fallback,
                      :suffix(nqp::eqaddr($_,$final) ?? $suffix !! '')
                    );
                }
            }
        }
        $qast
    }

    method IMPL-QAST-INDIRECT-LOOKUP(
      RakuAST::IMPL::QASTContext  $context,
                             str :$sigil,
                             str :$twigil
    ) {
        my @parts   := self.IMPL-LOOKUP-PARTS;
        # A trailing `::` designates the package itself and adds no lookup
        # chunk, so drop the empty final part.
        nqp::pop(@parts) if nqp::istype(@parts[nqp::elems(@parts) - 1], RakuAST::Name::Part::EmptyEdge);
        my $final   := @parts[nqp::elems(@parts) - 1];
        my $lookups := self.get-implicit-lookups;

        my $qast := QAST::Op.new(:op<call>,
          nqp::atpos($lookups,0).IMPL-TO-QAST($context),
          QAST::Op.new(:op<callmethod>, :name<new>,
            nqp::atpos($lookups,1).IMPL-TO-QAST($context),
          )
        );

        # The runtime lookup takes a single sigil-decoration argument, so a
        # twigil like the `?` of `$?FOO::($bar)` joins the sigil here.
        nqp::push($qast,QAST::SVal.new(:value($sigil ~ $twigil)))
          if $sigil;

        for @parts {
            nqp::push(
              $qast,
              $_.IMPL-QAST-INDIRECT-LOOKUP-PART(
                $context, $qast, nqp::eqaddr($_,$final)
              )
            );
        }
        $qast
    }
}

# Marker role for a part of a name.
class RakuAST::Name::Part {
    method is-pseudo-package() { False }

    method visit-children(Code $visitor) { }

    method is-empty(--> Bool) {
        nqp::die("is-empty not implemented on " ~ self.HOW.name(self));
    }

    method IMPL-PSEUDOS() {
        my constant PSEUDOS := nqp::hash(
          'CALLER', 0, 'CALLERS', 0, 'CLIENT', 0, 'DYNAMIC', 0, 'CORE', 0,
          'LEXICAL', 0, 'MY', 0, 'OUR', 0, 'OUTER', 0, 'OUTERS', 0,
          'SETTING', 0, 'UNIT', 0, 'COMPILING', 0
        )
    }
}

# A simple name part, wrapping a string name.
class RakuAST::Name::Part::Simple
  is RakuAST::Name::Part
{
    has str $.name;

    method new(Str $name) {
        my $obj := nqp::create(self);
        nqp::bindattr_s($obj,RakuAST::Name::Part::Simple,'$!name',$name);
        $obj
    }

    method is-pseudo-package(--> Bool) {
        nqp::existskey(self.IMPL-PSEUDOS,$!name)
    }

    method is-empty(--> Bool) { $!name eq '' }

    # The final part's stash key carries its sigil and, for a variable like
    # `our @.foo`, its twigil, plus any colonpair suffix as in `infix:<+>`.
    # The container is bound into the stash under the full canonicalized name,
    # so the key needs all of them. Earlier parts are keyed by bare name.
    method IMPL-STASH-KEY(
      int $is-final, str $sigil, str $twigil?, str $suffix?
    ) {
        $is-final
          ?? ($sigil ?? $sigil ~ $twigil ~ $!name !! $!name) ~ $suffix
          !! $!name
    }

    method IMPL-QAST-PACKAGE-LOOKUP-PART(
      RakuAST::IMPL::QASTContext  $context,
                              Mu  $qast,
                             Int  $is-final,
                             str :$sigil,
                             str :$twigil,
                            Bool :$global-fallback,
                             str :$suffix
    ) {
        my $op := QAST::Op.new(:op<callmethod>,
          :name($is-final ?? 'AT-KEY' !! 'package_at_key'),
          $qast,
          QAST::SVal.new(:value(self.IMPL-STASH-KEY(
            $is-final, $sigil, $twigil, $suffix)
          ))
        );
        $op.push(QAST::WVal.new(:value(True), :named<global_fallback>))
          if $is-final && $global-fallback;
        $op
    }

    method IMPL-QAST-PSEUDO-PACKAGE-LOOKUP-PART(
      RakuAST::IMPL::QASTContext  $context,
                              Mu  $qast,
                             Int  $is-final,
                             str :$sigil,
                             str :$twigil
    ) {
        QAST::Op.new(:op<call>, :name('&postcircumfix:<{ }>'),
          $qast,
          QAST::SVal.new(
            :value(self.IMPL-STASH-KEY($is-final, $sigil, $twigil))
          )
        )
    }

    method IMPL-QAST-INDIRECT-LOOKUP-PART(
      RakuAST::IMPL::QASTContext  $context,
                              Mu  $qast,
                             Int  $is-final,
                             str :$sigil
    ) {
        QAST::SVal.new(:value(self.IMPL-STASH-KEY($is-final, $sigil)))
    }
}

class RakuAST::Name::Part::Expression
  is RakuAST::Name::Part
{
    has RakuAST::Expression $.expr;

    method new(RakuAST::Expression $expr) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Name::Part::Expression,'$!expr',$expr);
        $obj
    }

    method IMPL-QAST-PSEUDO-PACKAGE-LOOKUP-PART(
      RakuAST::IMPL::QASTContext  $context,
                              Mu  $qast,
                             Int  $is-final,
                             str :$sigil,
                             str :$twigil
    ) {
        QAST::Op.new(:op<call>, :name('&postcircumfix:<{ }>'),
          $qast,
          $!expr.IMPL-TO-QAST($context)
        )
    }

    method IMPL-QAST-PACKAGE-LOOKUP-PART(
      RakuAST::IMPL::QASTContext  $context,
                              Mu  $qast,
                             Int  $is-final,
                             str :$sigil,
                             str :$twigil,
                            Bool :$global-fallback,
                            str :$suffix
    ) {
        QAST::Op.new(:op<callmethod>,
          :name($is-final ?? 'AT-KEY' !! 'package_at_key'),
          $qast,
          $!expr.IMPL-TO-QAST($context)
        )
    }

    method IMPL-QAST-INDIRECT-LOOKUP-PART(
      RakuAST::IMPL::QASTContext  $context,
                              Mu  $qast,
                             Int  $is-final,
                             str :$sigil
    ) {
        $!expr.IMPL-TO-QAST($context)
    }

    method visit-children(Code $visitor) { $visitor($!expr) }

    method has-compile-time-name(--> Bool) {
        nqp::defined(try $!expr.literalize)
    }

    method name() {
        $!expr.literalize
          // nqp::die('Name ' ~ $!expr.DEPARSE ~ ' is not compile-time known')
    }

    method is-empty(--> Bool) {
        nqp::defined(my $name := try $!expr.literalize)
          && (nqp::istype($name, Str) || nqp::isstr($name))
          && $name eq ''
    }

    method is-pseudo-package(--> Bool) {
        nqp::existskey(self.IMPL-PSEUDOS,try self.name)
    }
}

# An empty name part, implying .WHO
class RakuAST::Name::Part::EmptyEdge
  is RakuAST::Name::Part
{
    method new() { nqp::create(self) }

    method IMPL-QAST-PSEUDO-PACKAGE-LOOKUP-PART(
      RakuAST::IMPL::QASTContext  $context,
                              Mu  $qast,
                             Int  $is-final,
                             str :$sigil,
                             str :$twigil
    ) {
        $qast
    }

    method IMPL-QAST-PACKAGE-LOOKUP-PART(
      RakuAST::IMPL::QASTContext  $context,
                              Mu  $qast,
                             Int  $is-final,
                             str :$sigil,
                             str :$twigil,
                            Bool :$global-fallback,
                             str :$suffix
    ) {
        $qast
    }

    method name() { "" }
    method is-empty() { True }
}
