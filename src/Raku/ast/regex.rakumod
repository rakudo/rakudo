# Base marker for all things that may appear as top-level regex syntax.
class RakuAST::Regex
  is RakuAST::Node
  does RakuAST::RegexBody
{
    has str $!alt-nfa-prefix;

    # In a ratchet regex each atom position carries the ratchet on its
    # outermost compiled node, once any significant whitespace is attached, so
    # a quantifier inside can still give its match back across that whitespace
    # while the position as a whole does not backtrack. Callers hand this the
    # compiled QAST of a nested body they embed: a sequence or an alternation
    # overrides it to do nothing, since those ratchet their own terms and
    # branches and stay re-enterable for a further match themselves.
    method IMPL-APPLY-ATOM-RATCHET(Mu $qast, %mods) {
        $qast.backtrack('r')
          if nqp::atkey(%mods,'r')
          && nqp::istype($qast,QAST::Regex)
          && !$qast.backtrack;
        $qast
    }

    method IMPL-REGEX-TOP-LEVEL-QAST(
      RakuAST::IMPL::QASTContext  $context,
                              Mu  $code-object,
                                  %mods,
                             int :$no-scan,
                              Mu :$body-qast,
                             str :$name
    ) {
        # Compile the regex.
        my $regex-qast := $body-qast
          // self.IMPL-REGEX-QAST($context, %mods)
          // QAST::Regex.new( :rxtype<anchor>, :subtype<pass> );
        self.IMPL-APPLY-ATOM-RATCHET($regex-qast, %mods);

        # Store its captures and NFA.
        $code-object.SET_CAPS(
          QRegex::P6Regex::Actions.capnames($regex-qast, 0)
        );
        QRegex::P6Regex::Actions.store_regex_caps(
          $code-object,
          NQPMu,
          QRegex::P6Regex::Actions.capnames($regex-qast, 0)
        );
        QRegex::P6Regex::Actions.store_regex_nfa(
          $code-object, NQPMu, QRegex::NFA.new.addnode($regex-qast)
        );
        self.IMPL-ALT-NFAS($code-object, $regex-qast, $context.sc-handle);

        # Wrap in scan/pass as appropriate.
        my $pass-qast := $name
          ?? QAST::Regex.new(:rxtype<pass>, :$name)
          !! QAST::Regex.new(:rxtype<pass>);

        # A ratchet regex leaves no backtrack point, so its cursor keeps no
        # restart continuation and is not re-entered for a further match.
        $pass-qast.backtrack('r') if nqp::atkey(%mods,'r');
        my $wrap-qast := QAST::Regex.new(:rxtype<concat>,
          $regex-qast,
          $pass-qast
        );
        $wrap-qast.unshift(QAST::Regex.new(:rxtype<scan>))
          unless $no-scan;

        # The QAST regex optimizations run after the NFA is stored, so
        # LTM sees the original shape. The level is pinned: this
        # frontend has no regex optimization switch.
        {
            self.IMPL-SIMPLIFY-BEFORE-ASSERTIONS($wrap-qast);

            # The optimizer relocates a stubbed assertion block into
            # the block passed here. That path needs an assertion argument
            # held as an inline block, which this frontend never emits:
            # the argument is a lexical thunk. So a throwaway block serves,
            # and anything relocated into it after all would vanish from
            # the compiled output, so that is a loud death instead.
            my $parking := QAST::Block.new(QAST::Stmts.new);
            $wrap-qast := QRegex::Optimizer.new.optimize(
              $wrap-qast, $parking, :optimize(2)
            );
            nqp::die('Regex optimizer relocated a block it should not see')
              if nqp::atpos($parking,0).elems;
        }
        $wrap-qast
    }

    # Names each alternation and stores its NFAs on the code object,
    # as QRegex::P6Regex::Actions.alt_nfas does, with the name derived
    # from this regex's source origin and the walk position rather
    # than a fresh counter. Forming the block again then stores the
    # same entries under the same names instead of accreting a second
    # set, and the same source builds the same names, which a
    # reproducible build needs. The walk runs before the regex
    # optimizer touches the tree, so the positions are the source's
    # own and agree between formations. A synthetic regex without an
    # origin mints a name once and keeps it, so forming it again still
    # stores the same entries.
    method IMPL-ALT-NFAS(Mu $code-object, Mu $ast, str $suffix) {
        my str $prefix := $!alt-nfa-prefix;
        unless $prefix {
            my $origin := self.origin;
            $prefix := nqp::isconcrete($origin)
              ?? ~$origin.from
              !! QAST::Node.unique('anon_');
            nqp::bindattr_s(self,RakuAST::Regex,'$!alt-nfa-prefix',$prefix);
        }
        my @counter := nqp::list_i(0);
        self.IMPL-ALT-NFAS-WALK($code-object, $ast, $suffix, $prefix, @counter);
        Nil
    }

    method IMPL-ALT-NFAS-WALK(
      Mu  $code-object,
      Mu  $ast,
      str $suffix,
      str $prefix,
      Mu  @counter
    ) {
        my constant RXTYPES := nqp::hash(
          'subcapture', 0, 'quant', 0,
          'concat',     1, 'altseq', 1, 'conj', 1, 'conjseq', 1
        );

        my str $rxtype := $ast.rxtype;
        if $rxtype eq 'alt' {
            my @alternatives;
            for $ast.list {
                self.IMPL-ALT-NFAS-WALK(
                  $code-object, $_, $suffix, $prefix, @counter
                );
                nqp::push(@alternatives, QRegex::NFA.new.addnode($_));
            }

            my int $i := nqp::atpos_i(@counter,0);
            nqp::bindpos_i(@counter,0,$i + 1);
            $ast.name('alt_nfa_' ~ $prefix ~ '_' ~ $i ~ '_' ~ $suffix);
            QRegex::P6Regex::Actions.store_regex_alt_nfa(
              $code-object, $ast.name, @alternatives
            );
        }
        elsif nqp::not_i(nqp::isnull(my $type := nqp::atkey(RXTYPES,$rxtype))) {
            if $type {
                for $ast.list {
                    self.IMPL-ALT-NFAS-WALK(
                      $code-object, $_, $suffix, $prefix, @counter
                    );
                }
            }
            else {
                self.IMPL-ALT-NFAS-WALK(
                  $code-object, nqp::atpos($ast,0), $suffix, $prefix, @counter
                );
            }
        }
        Nil
    }

    # A `before` assertion invokes its argument's thunk at match time: a
    # method call plus a nested cursor per position tried. An argument
    # that is a single simple check collapses into the corresponding
    # zerowidth atom instead. The thunk's compiled body rides along on
    # the argument reference for LTM, so it is at hand here.
    method IMPL-SIMPLIFY-BEFORE-ASSERTIONS(Mu $node) {
        my int $i := -1;
        my int $n := nqp::elems(@($node));
        nqp::while(
          nqp::islt_i(++$i,$n),
          nqp::if(
            nqp::istype((my $visit := nqp::atpos($node,$i)),QAST::Regex),
            nqp::if(
              nqp::isnull(my $simple := self.IMPL-BEFORE-SIMPLE-ATOM($visit)),
              self.IMPL-SIMPLIFY-BEFORE-ASSERTIONS($visit),
              nqp::bindpos($node,$i,$simple)
            )
          )
        );
        Nil
    }

    # The zerowidth atom a `before` assertion reduces to, or null when it
    # is anything but a simple one. Only a literal, an enumerated
    # character list, a character class, or a character range qualifies,
    # each without case or mark insensitivity, whose zerowidth form the
    # regex engine checks directly. The end of the string decides the
    # negated cases: every qualifying argument demands a character, so
    # the thunk fails there and its negation holds there. A negated
    # argument atom folded into the emitted node would invert that, so
    # it stays a thunk. A negated assertion of the enumerated character
    # list reduces directly, since its negated zerowidth op holds at the
    # end of the string. The class and range ops demand a character even
    # when negated, so their negated forms pair with an anchor to the end
    # of the string in a sequential alternation instead. The class op
    # ignores negation for `.`, so that negated assertion reduces to the
    # anchor alone. The negated literal op fails wherever fewer characters
    # remain than the length, all positions where the negated assertion
    # must hold, so no anchor pairing preserves it and it stays a thunk.
    method IMPL-BEFORE-SIMPLE-ATOM(Mu $qast) {
        return nqp::null()
          unless $qast.rxtype eq 'subrule'
          && $qast.subtype eq 'zerowidth'
          && nqp::iseq_i(nqp::elems($qast),1)
          && nqp::istype((my $fst := nqp::atpos($qast,0)),QAST::NodeList)
          && nqp::iseq_i(nqp::elems($fst),2)
          && nqp::istype((my $fstfst := nqp::atpos($fst,0)),QAST::SVal)
          && nqp::iseq_s($fstfst.value,'before')
          && nqp::istype((my $fstsnd := nqp::atpos($fst,1)),QAST::Var)
          && nqp::istype($fstsnd.ann('orig_qast'),QAST::Regex);

        my $atom := $fstsnd.ann('orig_qast');
        nqp::while(
          nqp::iseq_s($atom.rxtype,'concat')
            && nqp::iseq_i(nqp::elems($atom),1)
            && nqp::istype((my $next := nqp::atpos($atom,0)),QAST::Regex),
          $atom := $next
        );
        return nqp::null() unless $atom.subtype eq '' && !$atom.negate;

        my str $rxtype := $atom.rxtype;
        my int $negate := $qast.negate;
        if $rxtype eq 'literal' {
            $negate
              ?? nqp::null
              !! QAST::Regex.new(:rxtype<literal>, :subtype<zerowidth>,
                   :node($atom.node),
                   nqp::atpos($atom,0)
                 )
        }
        elsif $rxtype eq 'enumcharlist' {
            QAST::Regex.new(:rxtype<enumcharlist>, :subtype<zerowidth>,
              :node($atom.node), :$negate,
              nqp::atpos($atom,0)
            )
        }
        elsif $rxtype eq 'cclass' {
            $negate && $atom.name eq '.'
              ?? QAST::Regex.new(:rxtype<anchor>, :subtype<eos>,
                   :node($atom.node)
                 )
              !! self.IMPL-HOLD-AT-EOS(
                   $negate,
                   QAST::Regex.new(
                    :rxtype<cclass>, :subtype<zerowidth>,
                    :node($atom.node), :$negate, :name($atom.name)
                   )
                 )
        }
        elsif $rxtype eq 'charrange' {
            self.IMPL-HOLD-AT-EOS(
              $negate,
              QAST::Regex.new(
                :rxtype<charrange>, :subtype<zerowidth>,
                :node($atom.node), :$negate,
                nqp::atpos($atom,0),
                nqp::atpos($atom,1),
                nqp::atpos($atom,2)
              )
            )
        }
        else {
            nqp::null()
        }
    }

    # A negated zerowidth atom that demands a character pairs with an
    # anchor to the end of the string in a sequential alternation, which
    # holds there as the reduced assertion must. The positive form passes
    # through: it fails at the end of the string either way.
    method IMPL-HOLD-AT-EOS(int $negate, Mu $qast) {
        $negate
          ?? QAST::Regex.new(:rxtype<altseq>, :node($qast.node),
               QAST::Regex.new(:rxtype<anchor>, :subtype<eos>,
                 :node($qast.node)
               ),
               $qast
             )
          !! $qast
    }

    method IMPL-REGEX-BLOCK-CALL(
      RakuAST::IMPL::QASTContext $context,
                  RakuAST::Block $block
    ) {
        QAST::Stmts.new(
          QAST::Op.new(:op<p6store>,
            QAST::Var.new(:name('$/'), :scope<lexical>),
            QAST::Op.new(:op<callmethod>, :name('MATCH'),
              QAST::Var.new(:name('$¢'), :scope<lexical>),
            )
          ),
          $block.IMPL-TO-QAST($context, :immediate)
        )
    }

    # The node a named capture of this one would capture. Quantification
    # and backtrack modifiers are transparent to capturing, so those
    # wrappers return the target of the atom they wrap.
    method IMPL-CAPTURE-TARGET() { self }

    method IMPL-APPLY-LITERAL-MODS(Mu $qast, %mods) {
        if (my str $subtype := self.IMPL-CASE-MARK(%mods)) {
            $qast.subtype($subtype);
        }
        $qast
    }

    method IMPL-SUBRULE-ALIAS(Mu $qast, str $name) {
        $qast.name($qast.name gt '' ?? $name ~ '=' ~ $qast.name !! $name);
        $qast.subtype('capture');
        $qast
    }
}

# Common role done by all branching regex constructs (alternations and conjunctions).
class RakuAST::Regex::Branching
  is RakuAST::Regex
{
    has Mu $!branches;

    method new(*@branches) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Regex::Branching,'$!branches',@branches);
        $obj
    }

    method branches() {
        self.IMPL-WRAP-LIST($!branches)
    }

    # The branches carry the ratchet below.
    method IMPL-APPLY-ATOM-RATCHET(Mu $qast, %mods) { $qast }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        my $qast := QAST::Regex.new(:rxtype(self.IMPL-QAST-REGEX-TYPE));

        for $!branches {
            my $branch-qast := $_.IMPL-REGEX-QAST($context, %mods)
            # A branch that is a bare internal modifier compiles to Nil. The
            # parser refuses that from 6.e on, but earlier revisions and the
            # RakuAST API still build it. Emit an empty concat so the
            # alternation has a real QAST child for the NFA and capnames
            # helpers.
              || QAST::Regex.new(:rxtype<concat>);

            $branch-qast.backtrack('r')
              if nqp::atkey(%mods,'r')
              && !$branch-qast.backtrack;
            $qast.push($branch-qast);
        }
        $qast
    }

    method visit-children(Code $visitor) {
        for $!branches {
            $visitor($_);
        }
    }
}

# Sequential alternation (||).
class RakuAST::Regex::SequentialAlternation
  is RakuAST::Regex::Branching
{
    method IMPL-QAST-REGEX-TYPE() { 'altseq' }
}

# Sequential conjunction (&&).
class RakuAST::Regex::SequentialConjunction
  is RakuAST::Regex::Branching
{
    method IMPL-QAST-REGEX-TYPE() { 'conjseq' }
}

# Alternation (|).
class RakuAST::Regex::Alternation
  is RakuAST::Regex::Branching
{
    method IMPL-QAST-REGEX-TYPE() { 'alt' }
}

# Conjunction (&).
class RakuAST::Regex::Conjunction
  is RakuAST::Regex::Branching
{
    method IMPL-QAST-REGEX-TYPE() { 'conj' }
}

# A sequence of terms to match, one after the other.
class RakuAST::Regex::Sequence
  is RakuAST::Regex
{
    has Mu $!terms;

    method new(*@atoms) {
        my $obj := nqp::create(self);

        my @terms;
        my @literals;
        my @origins;

        # The span covering the given origins, if any of them is set.
        my sub span-of(@spanned) {
            my $from;
            my $to;
            for @spanned {
                if nqp::isconcrete($_) {
                    $from := $_
                      unless nqp::isconcrete($from) && $from.from <= $_.from;
                    $to   := $_
                      unless nqp::isconcrete($to) && $to.to >= $_.to;
                }
            }
            nqp::isconcrete($from)
              ?? RakuAST::Origin.new($from.from, $to.to, $from.source)
              !! Mu
        }

        # Takes the whitespace wrapper of the last literal, if it had one.
        my sub handle-literals($whitespace) {
            my $literal := RakuAST::Regex::Literal.new(nqp::join('',@literals));
            my $origin  := span-of(@origins);
            $literal.set-origin($origin) if nqp::isconcrete($origin);

            if $whitespace {
                my $wrapper := RakuAST::Regex::WithWhitespace.new($literal);
                my $wrapper-origin := span-of([$origin, $whitespace.origin]);
                $wrapper.set-origin($wrapper-origin)
                  if nqp::isconcrete($wrapper-origin);
                @terms.push($wrapper);
            }
            else {
                @terms.push($literal);
            }
            nqp::setelems(@literals, 0);
            nqp::setelems(@origins, 0);
        }

        for @atoms {
            if nqp::istype($_,RakuAST::Regex::Literal) {
                @literals.push($_.text);
                @origins.push($_.origin);
            }
            elsif nqp::istype($_,RakuAST::Regex::WithWhitespace) {
                my $regex := $_.regex;
                if nqp::istype($regex,RakuAST::Regex::Literal) && @literals {
                    @literals.push($regex.text);
                    @origins.push($regex.origin);
                    handle-literals($_);
                }
                else {
                    handle-literals(False) if @literals;
                    @terms.push($_);
                }
            }
            else {
                handle-literals(False) if @literals;
                @terms.push($_);
            }
        }
        handle-literals(False) if @literals;

        nqp::bindattr($obj,RakuAST::Regex::Sequence,'$!terms',@terms);
        $obj
    }

    method terms() {
        self.IMPL-WRAP-LIST($!terms)
    }

    # The terms carry the ratchet below.
    method IMPL-APPLY-ATOM-RATCHET(Mu $qast, %mods) { $qast }

    # A `\r` directly followed by `\n` matches the single `\r\n` grapheme, so
    # fuse the pair into one literal. As separate atoms neither half matches the
    # combined grapheme. Mirrors the legacy frontend's handling in
    # QRegex::P6Regex::Actions.termish.
    method IMPL-FUSE-CRLF($terms) {
        my @fused;
        my int $i;
        my int $n := nqp::elems($terms);
        while $i < $n {
            my $term := nqp::atpos($terms,$i);
            if $i + 1 < $n
              && nqp::istype($term,RakuAST::Regex::CharClass::CarriageReturn)
              && nqp::not_i($term.negated)
              && nqp::istype(
                   (my $next := nqp::atpos($terms,$i + 1)),
                   RakuAST::Regex::CharClass::Newline
                 )
              && nqp::not_i($next.negated) {
                @fused.push(RakuAST::Regex::Literal.new("\r\n"));
                $i := $i + 2;
            }
            else {
                @fused.push($term);
                $i := $i + 1;
            }
        }
        @fused
    }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        my str $collect-literals := '';
        my @terms;
        for self.IMPL-FUSE-CRLF($!terms) {
            if nqp::istype($_,RakuAST::Regex::Literal) {
                $collect-literals := $collect-literals ~ $_.text;
            }
            else {
                if $collect-literals ne '' {
                    @terms.push(self.IMPL-LIT($collect-literals,%mods));
                    $collect-literals := '';
                }
                my $qast := $_.IMPL-REGEX-QAST($context, %mods);
                if $qast {
                    $qast.backtrack('r')
                      if nqp::atkey(%mods,'r')
                      && !$qast.backtrack;
                    @terms.push($qast);
                }
            }
        }
        @terms.push(self.IMPL-LIT($collect-literals,%mods))
          if $collect-literals ne '';

        # One more round of literal collection after we generated QAST as
        # not only RakuAST::Regex::Literal nodes can create literals
        my $concat := QAST::Regex.new(:rxtype<concat>);
        my $last-term;

        for @terms {
            nqp::istype($_,QAST::Regex)
              && $_.rxtype eq 'literal'
              && nqp::not_i(nqp::istype(nqp::atpos($_,0),QAST::Node))
              && $last-term
              && nqp::istype($last-term,QAST::Regex)
              && $last-term.rxtype eq 'literal'
              && nqp::not_i(nqp::istype(nqp::atpos($last-term,0),QAST::Node))
              && $_.subtype eq $last-term.subtype
              ?? nqp::bindpos(
                   $last-term,
                   0,
                   nqp::concat(nqp::atpos($last-term,0),nqp::atpos($_,0))
                 )
              !! $concat.push($last-term := $_)
        }
        $concat
    }

    method IMPL-LIT(str $text, %mods) {
        self.IMPL-APPLY-LITERAL-MODS(
          QAST::Regex.new(:rxtype<literal>, $text),
          %mods
        )
    }

    method visit-children(Code $visitor) {
        for $!terms {
            $visitor($_);
        }
    }
}

# Marker for all regex terms.
class RakuAST::Regex::Term
  is RakuAST::Regex
{
    method whitespace-wrappable() { True }
}

# Marker for all regex atoms.
class RakuAST::Regex::Atom
  is RakuAST::Regex::Term
{
    method quantifiable() { True }
}

# A literal, unquoted, piece of text appearing in the regex.
class RakuAST::Regex::Literal
  is RakuAST::Regex::Atom
{
    has str $.text;

    method new(str $text) {
        my $obj := nqp::create(self);
        nqp::bindattr_s($obj, RakuAST::Regex::Literal, '$!text', $text);
        $obj
    }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        self.IMPL-APPLY-LITERAL-MODS:
            QAST::Regex.new( :rxtype<literal>, $!text ),
            %mods
    }
}

# The `<sym>` token of a proto regex candidate whose sym is an expression
# (`token foo:sym(EXPR) {...}`) rather than a literal. The matched text is the
# stringified value of the expression, evaluated at BEGIN time like the legacy
# frontend does when forming the candidate name.
class RakuAST::Regex::Sym
  is RakuAST::Regex::Atom
  does RakuAST::CheckTime
{
    has RakuAST::ColonPair $.colonpair;

    method new(RakuAST::ColonPair $colonpair) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Regex::Sym,'$!colonpair',$colonpair);
        $obj
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        # Force the sym value now, BEGIN-evaluating it if it is not a simple
        # compile-time value, so code generation has it. A value that cannot be
        # produced even at BEGIN time throws here, as it does on legacy.
        $!colonpair.IMPL-EVAL-COLONPAIR-VALUE($resolver, $context);
    }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        self.IMPL-APPLY-LITERAL-MODS(
          QAST::Regex.new(:rxtype<literal>,
            nqp::unbox_s(~$!colonpair.IMPL-INTERPRETED-VALUE-OR-NIL)
          ),
          %mods
        )
    }

    method visit-children(Code $visitor) {
        $visitor($!colonpair);
    }
}

# A quoted string appearing in the regex. Covers both standard single/double
# quotes which compile into a literal match of the evaluated string, or
# quote words, which compile into an LTM alternation of literals.
class RakuAST::Regex::Quote
  is RakuAST::Regex::Atom
{
    has RakuAST::QuotedString $.quoted;

    method new(RakuAST::QuotedString $quoted) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Regex::Quote,'$!quoted',$quoted);
        $obj
    }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        my $literal-value := $!quoted.literal-value;
        if nqp::isconcrete($literal-value) {
            if nqp::istype($literal-value,Str) {
                # Really simple string; just match it.
                self.IMPL-APPLY-LITERAL-MODS(
                  QAST::Regex.new(:rxtype<literal>, $literal-value),
                  %mods
                )
            }
            elsif nqp::istype($literal-value, List) {
                # Quote words alternation.
                my $alt := QAST::Regex.new(:rxtype<alt>);
                for self.IMPL-UNWRAP-LIST($literal-value) {
                    $alt.push(
                      self.IMPL-APPLY-LITERAL-MODS(
                        QAST::Regex.new(:rxtype<literal>, $_),
                        %mods
                      )
                    )
                }
                $alt
            }
            else {
                nqp::die('Unexpected quoted string literal value type in regex quote; got ' ~ $literal-value.HOW.name($literal-value));
            }
        }
        else {
            self.IMPL-UNWRAP-LIST($!quoted.processors)
              # Somehow, overly complex quote words construct. Weird.
              ?? nqp::die('Unsupported quoted string literal in regex quote')
              # Complex string that needs interpolation.
              !! QAST::Regex.new(:rxtype<subrule>, :subtype<method>,
                   QAST::NodeList.new(
                     QAST::SVal.new(:value<!LITERAL>),
                     $!quoted.IMPL-TO-QAST($context),
                     QAST::IVal.new(:value(nqp::atkey(%mods,'i') ?? 1 !! 0))
                   )
                 )
        }
    }

    method visit-children(Code $visitor) {
        $visitor($!quoted);
    }
}

# A (non-capturing) regex group, from the [...] syntax.
class RakuAST::Regex::Group
  is RakuAST::Regex::Atom
{
    has RakuAST::Regex $.regex;

    method new(RakuAST::Regex $regex) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Regex::Group,'$!regex',$regex);
        $obj
    }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        $!regex.IMPL-REGEX-QAST($context, nqp::clone(%mods))
    }

    method visit-children(Code $visitor) {
        $visitor($!regex);
    }
}

class RakuAST::Regex::Nested
  is RakuAST::Regex::Atom
{
    has RakuAST::Regex $.goal;
    has RakuAST::Regex $.expr;

    method new(RakuAST::Regex $goal, RakuAST::Regex $expr) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Regex::Nested,'$!goal',$goal);
        nqp::bindattr($obj,RakuAST::Regex::Nested,'$!expr',$expr);
        $obj
    }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        my $goal     := $!goal;
        my $failgoal := QAST::NodeList.new(
          QAST::SVal.new(:value<FAILGOAL>),
          QAST::SVal.new(:value($goal.DEPARSE))
        );

        $failgoal.push(QAST::SVal.new(:value(nqp::atkey(%mods,'dba'))))
          if nqp::existskey(%mods,'dba');

        QAST::Regex.new(:rxtype<goal>,
            $goal.IMPL-APPLY-ATOM-RATCHET(
              $goal.IMPL-REGEX-QAST($context, nqp::clone(%mods)), %mods
            ),
            $!expr.IMPL-APPLY-ATOM-RATCHET(
              $!expr.IMPL-REGEX-QAST($context, nqp::clone(%mods)), %mods
            ),
            QAST::Regex.new(:rxtype<subrule>, :subtype<method>,
              $failgoal
            )
        )
    }

    method visit-children(Code $visitor) {
        $visitor($!goal);
        $visitor($!expr);
    }
}

# A (positional, at least by default) capturing regex group, from the (...) syntax.
class RakuAST::Regex::CapturingGroup
  is RakuAST::Regex::Atom
  does RakuAST::RegexThunk
  does RakuAST::ImplicitDeclarations
{
    has RakuAST::Regex $.regex;

    # Used as part of QAST compilation.
    has str $!unique-name;
    has Mu  $!body-qast;

    method new(RakuAST::Regex $regex) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Regex::CapturingGroup,'$!regex',$regex);
        $obj
    }

    method PRODUCE-IMPLICIT-DECLARATIONS() {
        [
            RakuAST::VarDeclaration::Implicit::RegexCapture.new,
        ]
    }

    method IMPL-THUNKED-REGEX-QAST(RakuAST::IMPL::QASTContext $context) {
        $!regex.IMPL-REGEX-TOP-LEVEL-QAST(
          $context, self.meta-object, nqp::hash,
          :body-qast($!body-qast // nqp::die('Misordered regex compilation')),
          :no-scan
        )
    }

    method IMPL-QAST-DECL-CODE(RakuAST::IMPL::QASTContext $context) {
        # Form the block itself and link it with the meta-object. Install it
        # in the lexpad; we'll look it up when we need it. This means we can
        # avoid closure-cloning it per time we enter it, for example if it is
        # quantified.
        my $block := self.IMPL-QAST-FORM-BLOCK(
          $context, :blocktype<declaration_static>
        );
        self.IMPL-LINK-META-OBJECT($context, $block);
        my $decl := self.IMPL-UNWRAP-LIST(self.get-implicit-declarations())[0];

        QAST::Stmts.new(
          $block,
          self.IMPL-DECLS-PLACED-INLINE
            # Placed in the containing regex's block, whose frame does
            # not carry the implicit declaration, so declare here.
            ?? QAST::Op.new(:op<bind>,
                 QAST::Var.new(:name($decl.name), :scope<lexical>, :decl<var>),
                 self.IMPL-CLOSURE-QAST($context)
               )
            !! $decl.IMPL-BIND-QAST($context, self.IMPL-CLOSURE-QAST($context))
        )
    }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        my $body-qast := $!regex.IMPL-APPLY-ATOM-RATCHET(
          $!regex.IMPL-REGEX-QAST($context, nqp::clone(%mods)), %mods
        );
        nqp::bindattr(self,RakuAST::Regex::CapturingGroup,
          '$!body-qast',$body-qast
        );
        QAST::Regex.new(:rxtype<subrule>, :subtype<capture>,
            QAST::NodeList.new(self.IMPL-UNWRAP-LIST(self.get-implicit-declarations())[0].IMPL-LOOKUP-QAST($context)),
          $body-qast
        )
    }

    method visit-children(Code $visitor) {
        $visitor($!regex);
    }
}

# A named capture, of the form $<name>=quantified-atom.
class RakuAST::Regex::NamedCapture
  is RakuAST::Regex::Atom
{
    has str                  $.name;
    has Bool                 $.array;
    has RakuAST::Regex::Term $.regex;

    method new(str :$name!, Bool :$array, RakuAST::Regex::Term :$regex!) {
        my $obj := nqp::create(self);
        nqp::bindattr_s($obj,RakuAST::Regex::NamedCapture,'$!name',$name);
        nqp::bindattr($obj,RakuAST::Regex::NamedCapture,
          '$!array',$array ?? True !! False
        );
        nqp::bindattr($obj,RakuAST::Regex::NamedCapture,'$!regex',$regex);
        $obj
    }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        my $qast := $!regex.IMPL-APPLY-ATOM-RATCHET(
          $!regex.IMPL-REGEX-QAST($context, %mods), %mods
        );

        if nqp::istype($!regex.IMPL-CAPTURE-TARGET,RakuAST::Regex::Group) {
            # A bracketed group is captured as a whole, no matter its content,
            # also when quantified or backtrack-modified. Its QAST cannot be
            # told apart from that of its content, since the group compiles
            # as a pass-through, so decide by the AST node: the subrule
            # aliasing below must only apply to bare assertions like
            # $<x>=<foo> and their quantified forms.

            $qast := QAST::Regex.new(:rxtype<subcapture>, :name($!name), $qast);
        }
        else {
            my str $rxtype := $qast.rxtype;
            if ($rxtype eq 'quant' || $rxtype eq 'dynquant')
              && nqp::atpos($qast,0).rxtype eq 'subrule' {
                self.IMPL-SUBRULE-ALIAS($qast[0], $!name);
            }
            elsif $rxtype eq 'subrule' {
                self.IMPL-SUBRULE-ALIAS($qast, $!name);
                $qast := QAST::Regex.new(:rxtype<quant>,
                  :min(1), :max(1), $qast
                ) if $!array;
            }
            else {
                $qast := QAST::Regex.new(:rxtype<subcapture>, :name($!name),
                  $qast
                );
            }
        }
        $qast
    }

    method visit-children(Code $visitor) {
        $visitor($!regex);
    }
}

#| The base for all kinds of anchor.
class RakuAST::Regex::Anchor
  is RakuAST::Regex::Atom
{
    method new() {
        nqp::create(self)
    }

    method quantifiable() { False }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        QAST::Regex.new(:rxtype<anchor>, :subtype(self.IMPL-QAST-SUBTYPE))
    }
}

#| The beginning of string (^) anchor.
class RakuAST::Regex::Anchor::BeginningOfString
  is RakuAST::Regex::Anchor
{
    method IMPL-QAST-SUBTYPE() { 'bos' }
}

#| The beginning of line (^^) anchor.
class RakuAST::Regex::Anchor::BeginningOfLine
  is RakuAST::Regex::Anchor
{
    method IMPL-QAST-SUBTYPE() { 'bol' }
}

#| The end of string ($) anchor.
class RakuAST::Regex::Anchor::EndOfString
  is RakuAST::Regex::Anchor
{
    method IMPL-QAST-SUBTYPE() { 'eos' }
}

#| The end of line (^^) anchor.
class RakuAST::Regex::Anchor::EndOfLine
  is RakuAST::Regex::Anchor
{
    method IMPL-QAST-SUBTYPE() { 'eol' }
}

#| The left word boundary (<<) anchor.
class RakuAST::Regex::Anchor::LeftWordBoundary
  is RakuAST::Regex::Anchor
{
    method IMPL-QAST-SUBTYPE() { 'lwb' }
}

#| The right word boundary (>>) anchor.
class RakuAST::Regex::Anchor::RightWordBoundary
  is RakuAST::Regex::Anchor
{
    method IMPL-QAST-SUBTYPE() { 'rwb' }
}

# The start of match marker.
class RakuAST::Regex::MatchFrom
  is RakuAST::Regex::Atom
{
    method new() {
        nqp::create(self)
    }

    method quantifiable() { False }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        QAST::Regex.new(:rxtype<subrule>, :subtype<capture>,
          :backtrack<r>, :name('$!from'),
          QAST::NodeList.new(
            QAST::SVal.new(:value<!LITERAL>),
            QAST::SVal.new(:value(''))
          )
        )
    }
}

# The end of match marker.
class RakuAST::Regex::MatchTo
  is RakuAST::Regex::Atom
{
    method new() {
        nqp::create(self)
    }

    method quantifiable() { False }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        QAST::Regex.new(:rxtype<subrule>, :subtype<capture>,
          :backtrack<r>, :name('$!to'),
          QAST::NodeList.new(
            QAST::SVal.new(:value<!LITERAL>),
            QAST::SVal.new(:value(''))
          )
        )
    }
}

# The base for all kinds of built-in character class. These include "." (match
# anything), \d (digit chars), and also things like \xCAFE because while they
# may in some senses be a literal, they are also possible to negate, in which
# case they imply a class of characters too.
class RakuAST::Regex::CharClass
  is RakuAST::Regex::Atom
{
    method new() {
        nqp::create(self)
    }
}

# The character class matching anything (".").
class RakuAST::Regex::CharClass::Any
  is RakuAST::Regex::CharClass
{
    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        QAST::Regex.new( :rxtype<cclass>, :name<.> )
    }
}

# The base for all negatable built-in character classes.
class RakuAST::Regex::CharClass::Negatable
  is RakuAST::Regex::CharClass
{
    has Bool $.negated;

    method new(Bool :$negated) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Regex::CharClass::Negatable,
          '$!negated',$negated ?? True !! False
        );
        $obj
    }
}

# Done by everything that can appear inside of a user-defined character class
# enumeration (that is, `<[this]>`).
role RakuAST::Regex::CharClassEnumerationElement {
    method codepoint() { Nil }

    method IMPL-CCLASS-ENUM-CHARS(%mods) { '' }

    method IMPL-CCLASS-ENUM-QAST(
      RakuAST::IMPL::QASTContext $context,
                                 %mods,
                            Bool $negate
    ) {
        nqp::die(
          "Missing IMPL-CCLASS-ENUM-QAST implementation on "
            ~ self.HOW.name(self)
        );
    }

    method IMPL-MAYBE-NEGATE(Mu $qast, Bool $negate) {
        $qast.negate(!$qast.negate) if $negate;
        $qast
    }

    # Returns a single-character string if this can potentially serve as a
    # range endpoint, or Nil if not. Does not check if it is a synthetic
    # character.
    method range-endpoint() {
        my str $chars := self.IMPL-CCLASS-ENUM-CHARS({});
        nqp::chars($chars) == 1 ?? $chars !! Nil
    }
}

# The backspace character class (\b, \B). In Raku syntax, this may only appear
# in a character class enumeration.
class RakuAST::Regex::CharClass::BackSpace
  is RakuAST::Regex::CharClass::Negatable
  does RakuAST::Regex::CharClassEnumerationElement
{
    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        QAST::Regex.new(:rxtype<enumcharlist>, :negate(self.negated),
          "\b"
        )
    }

    method IMPL-CCLASS-ENUM-CHARS(%mods) { self.negated ?? "" !! "\b" }

    method IMPL-CCLASS-ENUM-QAST(
      RakuAST::IMPL::QASTContext $context,
                                 %mods,
                            Bool $negate
    ) {
        self.IMPL-MAYBE-NEGATE(self.IMPL-REGEX-QAST($context, %mods), $negate)
    }
}

# The digit character class (\d, \D).
class RakuAST::Regex::CharClass::Digit
  is RakuAST::Regex::CharClass::Negatable
  does RakuAST::Regex::CharClassEnumerationElement
{
    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        QAST::Regex.new(:rxtype<cclass>, :name<d>, :negate(self.negated))
    }

    method IMPL-CCLASS-ENUM-QAST(
      RakuAST::IMPL::QASTContext $context,
                                 %mods,
                            Bool $negate
    ) {
        self.IMPL-MAYBE-NEGATE(self.IMPL-REGEX-QAST($context, %mods), $negate)
    }
}

# The escape character class (\e, \E)
class RakuAST::Regex::CharClass::Escape
  is RakuAST::Regex::CharClass::Negatable
  does RakuAST::Regex::CharClassEnumerationElement
{
    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        QAST::Regex.new(:rxtype<enumcharlist>, :negate(self.negated),
          "\c[27]"
        )
    }

    method IMPL-CCLASS-ENUM-CHARS(%mods) { self.negated ?? "" !! "\c[27]" }

    method IMPL-CCLASS-ENUM-QAST(
      RakuAST::IMPL::QASTContext $context,
                                 %mods,
                            Bool $negate
    ) {
        self.IMPL-MAYBE-NEGATE(self.IMPL-REGEX-QAST($context, %mods), $negate)
    }
}

# The form feed character class (\f, \F)
class RakuAST::Regex::CharClass::FormFeed
  is RakuAST::Regex::CharClass::Negatable
  does RakuAST::Regex::CharClassEnumerationElement
{
    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        QAST::Regex.new(:rxtype<enumcharlist>, :negate(self.negated),
          "\c[12]"
        )
    }

    method IMPL-CCLASS-ENUM-CHARS(%mods) { self.negated ?? "" !! "\c[12]" }

    method IMPL-CCLASS-ENUM-QAST(
      RakuAST::IMPL::QASTContext $context,
                                 %mods,
                            Bool $negate
    ) {
        self.IMPL-MAYBE-NEGATE(self.IMPL-REGEX-QAST($context, %mods), $negate)
    }
}

# The horizontal whitespace character class (\h, \H)
class RakuAST::Regex::CharClass::HorizontalSpace
  is RakuAST::Regex::CharClass::Negatable
  does RakuAST::Regex::CharClassEnumerationElement
{
    method IMPL-HSPACE-CHARS() {
        "\x[09,20,a0,1680,180e,2000,2001,2002,2003,2004,2005,2006,2007,2008,2009,200a,202f,205f,3000]"
    }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        QAST::Regex.new(:rxtype<enumcharlist>, :negate(self.negated),
          self.IMPL-HSPACE-CHARS
        )
    }

    method IMPL-CCLASS-ENUM-CHARS(%mods) {
        self.negated ?? "" !! self.IMPL-HSPACE-CHARS
    }

    method IMPL-CCLASS-ENUM-QAST(
      RakuAST::IMPL::QASTContext $context,
                                 %mods,
                            Bool $negate
    ) {
        self.IMPL-MAYBE-NEGATE(self.IMPL-REGEX-QAST($context, %mods), $negate)
    }
}

# The newline character class (\n, \N).
class RakuAST::Regex::CharClass::Newline
  is RakuAST::Regex::CharClass::Negatable
  does RakuAST::Regex::CharClassEnumerationElement
{
    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        QAST::Regex.new(:rxtype<cclass>, :name<n>, :negate(self.negated))
    }

    method IMPL-CCLASS-ENUM-QAST(
      RakuAST::IMPL::QASTContext $context,
                                 %mods,
                            Bool $negate
    ) {
        self.IMPL-MAYBE-NEGATE(self.IMPL-REGEX-QAST($context, %mods), $negate)
    }
}

# The carriage return character class (\r, \R)
class RakuAST::Regex::CharClass::CarriageReturn
  is RakuAST::Regex::CharClass::Negatable
  does RakuAST::Regex::CharClassEnumerationElement
{
    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        QAST::Regex.new(:rxtype<enumcharlist>, :negate(self.negated),
          "\r"
        )
    }

    method IMPL-CCLASS-ENUM-CHARS(%mods) { self.negated ?? "" !! "\r" }

    method IMPL-CCLASS-ENUM-QAST(
      RakuAST::IMPL::QASTContext $context,
                                 %mods,
                            Bool $negate
    ) {
        self.IMPL-MAYBE-NEGATE(self.IMPL-REGEX-QAST($context, %mods), $negate)
    }
}

# The space character class (\s, \S).
class RakuAST::Regex::CharClass::Space
  is RakuAST::Regex::CharClass::Negatable
  does RakuAST::Regex::CharClassEnumerationElement
{
    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        QAST::Regex.new(:rxtype<cclass>, :name<s>, :negate(self.negated))
    }

    method IMPL-CCLASS-ENUM-QAST(
      RakuAST::IMPL::QASTContext $context,
                                 %mods,
                            Bool $negate
    ) {
        self.IMPL-MAYBE-NEGATE(self.IMPL-REGEX-QAST($context, %mods), $negate)
    }
}

# The tab character class (\t, \T)
class RakuAST::Regex::CharClass::Tab
  is RakuAST::Regex::CharClass::Negatable
  does RakuAST::Regex::CharClassEnumerationElement
{
    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        QAST::Regex.new(:rxtype<enumcharlist>, :negate(self.negated),
          "\t"
        )
    }

    method IMPL-CCLASS-ENUM-CHARS(%mods) { self.negated ?? "" !! "\t" }

    method IMPL-CCLASS-ENUM-QAST(
      RakuAST::IMPL::QASTContext $context,
                                 %mods,
                            Bool $negate
    ) {
        self.IMPL-MAYBE-NEGATE(self.IMPL-REGEX-QAST($context, %mods), $negate)
    }
}

# The vertical whitespace character class (\v, \V)
class RakuAST::Regex::CharClass::VerticalSpace
  is RakuAST::Regex::CharClass::Negatable
  does RakuAST::Regex::CharClassEnumerationElement
{
    # The single vertical-space codepoints. On its own, \v also matches the
    # two-codepoint CR LF grapheme (IMPL-REGEX-QAST appends it); inside a
    # character class it matches only these codepoints.
    method IMPL-VSPACE-CHARS() { "\x[0a,0b,0c,0d,85,2028,2029]" }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        QAST::Regex.new(:rxtype<enumcharlist>, :negate(self.negated),
          self.IMPL-VSPACE-CHARS ~ "\r\n"
        )
    }

    method IMPL-CCLASS-ENUM-CHARS(%mods) {
        self.negated ?? "" !! self.IMPL-VSPACE-CHARS
    }

    method IMPL-CCLASS-ENUM-QAST(
      RakuAST::IMPL::QASTContext $context,
                                 %mods,
                            Bool $negate
    ) {
        self.IMPL-MAYBE-NEGATE(
          QAST::Regex.new(:rxtype<enumcharlist>, :negate(self.negated),
            self.IMPL-VSPACE-CHARS
          ),
          $negate
        )
    }
}

# The word character class (\w, \W).
class RakuAST::Regex::CharClass::Word
  is RakuAST::Regex::CharClass::Negatable
  does RakuAST::Regex::CharClassEnumerationElement
{
    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        QAST::Regex.new(:rxtype<cclass>, :name<w>, :negate(self.negated))
    }

    method IMPL-CCLASS-ENUM-QAST(
      RakuAST::IMPL::QASTContext $context,
                                 %mods,
                            Bool $negate
        ) {
        self.IMPL-MAYBE-NEGATE(self.IMPL-REGEX-QAST($context, %mods), $negate)
    }
}

# A character class containing a specified character or "long character".
# This covers \c13, \c[13,10], \x1F98B, \c[BUTTERFLY], and so forth (the
# node is always constructed with the character(s) resulting from processing
# these sequences).
class RakuAST::Regex::CharClass::Specified
  is RakuAST::Regex::CharClass::Negatable
  does RakuAST::Regex::CharClassEnumerationElement
{
    has str $.characters;
    has Int $.codepoint;

    method new(Bool :$negated, str :$characters!, Int :$codepoint) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Regex::CharClass::Negatable,
          '$!negated',$negated ?? True !! False);
        nqp::bindattr_s($obj,RakuAST::Regex::CharClass::Specified,
          '$!characters',$characters
        );
        nqp::bindattr($obj,RakuAST::Regex::CharClass::Specified,
          '$!codepoint',$codepoint // Int
        );
        $obj
    }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        self.IMPL-QAST($context, %mods, self.negated)
    }

    method IMPL-CCLASS-ENUM-CHARS(%mods) {
        self.negated || nqp::chars($!characters) != 1 ?? "" !! $!characters
    }

    method IMPL-CCLASS-ENUM-QAST(
      RakuAST::IMPL::QASTContext $context,
                                 %mods,
                            Bool $negate
    ) {
        self.IMPL-QAST($context, %mods, self.negated ?? !$negate !! $negate)
    }

    method IMPL-QAST(
      RakuAST::IMPL::QASTContext $context,
                                 %mods,
                            Bool $negated
    ) {
        if $negated {
            # Negated, it is treated like a "long character". Quoting S05:
            # > A consequence of this is that the negated form advances by
            # > a single position (matching as . does) when the long character
            # > doesn't match as a whole
            # Rakudo got this wrong pre-RakuAST; hopefully it's rare enough
            # of a construct that we can get away with doing it right here.
            QAST::Regex.new(:rxtype<concat>,
              QAST::Regex.new(:rxtype<literal>, :subtype<zerowidth>,
                :negate, $!characters
              ),
              QAST::Regex.new(:rxtype<cclass>, :name<.>)
            )
        }
        else {
            # Non-negated, match the character(s)
            QAST::Regex.new(:rxtype<literal>, $!characters)
        }
    }
}

# The nul character class (\0)
class RakuAST::Regex::CharClass::Nul
  is RakuAST::Regex::CharClass
  does RakuAST::Regex::CharClassEnumerationElement
{
    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        QAST::Regex.new: :rxtype<literal>, "\0"
    }

    method IMPL-CCLASS-ENUM-CHARS(%mods) { "\0" }
}

# The base of all kinds of back-reference to a capture.
class RakuAST::Regex::BackReference
  is RakuAST::Regex::Atom
{
    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        QAST::Regex.new(:rxtype<subrule>, :subtype<method>,
          QAST::NodeList.new(
            QAST::SVal.new(:value<!BACKREF>),
            QAST::SVal.new(:value(self.IMPL-CAPTURE-NAME))
          )
        )
    }

    method IMPL-CAPTURE-NAME() {
        nqp::die('IMPL-CAPTURE-NAME not implemented in ' ~ self.HOW.name(self))
    }
}

# A back-reference to a positional capture.
class RakuAST::Regex::BackReference::Positional
  is RakuAST::Regex::BackReference
{
    has int $.index;

    method new(int $index) {
        my $obj := nqp::create(self);
        nqp::bindattr_i($obj, RakuAST::Regex::BackReference::Positional, '$!index', $index);
        $obj
    }

    method IMPL-CAPTURE-NAME() { ~$!index }
}

# A back-reference to a named capture.
class RakuAST::Regex::BackReference::Named
  is RakuAST::Regex::BackReference
{
    has str $.name;

    method new(str $name) {
        my $obj := nqp::create(self);
        nqp::bindattr_s($obj,RakuAST::Regex::BackReference::Named,
          '$!name',$name
        );
        $obj
    }

    method IMPL-CAPTURE-NAME() { $!name }
}

# A statement embedded in a regex, typically used for making a variable
# declaration.
class RakuAST::Regex::Statement
  is RakuAST::Regex::Atom
{
    has RakuAST::Statement $.statement;

    method new(RakuAST::Statement $statement) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Regex::Statement,'$!statement',$statement);
        $obj
    }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        QAST::Regex.new(:rxtype<qastnode>, :subtype<declarative>,
          $!statement.IMPL-TO-QAST($context)
        )
    }

    method visit-children(Code $visitor) { $visitor($!statement) }
}

# A block of code embedded in a regex, executed only for its side-effects.
class RakuAST::Regex::Block
  is RakuAST::Regex::Atom
  does RakuAST::CheckTime
{
    has RakuAST::Block $.block;

    method new(RakuAST::Block $block) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Regex::Block,'$!block',$block);
        $obj
    }

    method quantifiable() { False }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        $!block.body.statement-list.visit-children(-> $statement {
            self.add-sorry(
              $resolver.build-exception('X::Attribute::Regex',
                :symbol($statement.expression.name)
              )
            ) if nqp::istype($statement,RakuAST::Statement::Expression)
                && nqp::istype($statement.expression,RakuAST::Var::Attribute)
        });
    }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        QAST::Regex.new(:rxtype<qastnode>,
          self.IMPL-REGEX-BLOCK-CALL($context, $!block)
        )
    }

    method visit-children(Code $visitor) { $visitor($!block) }
}

# An interpolation of a variable into a regex. While this is typically a
# variable, in fact it could also be a contextualizer like `$(something())`,
# thus it can be constructed with any expression.
class RakuAST::Regex::Interpolation
  is RakuAST::Regex::Atom
  does RakuAST::ImplicitLookups
  does RakuAST::CheckTime
{
    has RakuAST::Expression $.var;
    has Bool                $.sequential;

    method new(RakuAST::Expression :$var, Bool :$sequential) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Regex::Interpolation,'$!var', $var);
        nqp::bindattr($obj,RakuAST::Regex::Interpolation,
          '$!sequential',$sequential ?? True !! False
        );
        $obj
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [
          RakuAST::Type::Setting.from-identifier('PseudoStash'),
        ]
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.add-sorry(
          $resolver.build-exception('X::Attribute::Regex',
            :symbol($!var.name)
          )
        ) if nqp::istype($!var,RakuAST::Var::Attribute);
    }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        my $var := $!var;

        # Look for fast paths.
        if nqp::istype($var,RakuAST::Lookup) && $var.is-resolved {
            my $resolution := $var.resolution;

            if nqp::istype($resolution,RakuAST::VarDeclaration::Constant) {
                my $value := $resolution.compile-time-value;

                # Only a string constant becomes a regex literal. A constant
                # that is not a string (e.g. a list) interpolates at runtime
                # via the slow path below.
                return self.IMPL-APPLY-LITERAL-MODS(
                  QAST::Regex.new(:rxtype<literal>, nqp::unbox_s($value)),
                  %mods
                ) if nqp::istype($value,Str);
            }
            if !nqp::atkey(%mods,'m')
              && nqp::istype($resolution,RakuAST::VarDeclaration::Simple)
              && $resolution.sigil eq '$' {
                my $type := $resolution.type;

                # Certainly a string.
                return QAST::Regex.new(:rxtype<subrule>, :subtype<method>,
                  QAST::NodeList.new(
                    QAST::SVal.new(:value<!LITERAL>),
                    $var.IMPL-TO-QAST($context),
                    QAST::IVal.new(:value(nqp::atkey(%mods,'i') ?? 1 !! 0))
                  )
                ) if $type && $type.is-known-to-be(Str);
            }
        }

        # Fallback to slow path.
        QAST::Regex.new(:rxtype<subrule>, :subtype<method>,
          QAST::NodeList.new(
            QAST::SVal.new(:value<INTERPOLATE>),
            $var.IMPL-TO-QAST($context),
            QAST::IVal.new(:value((nqp::atkey(%mods,'i') ?? 1 !! 0)
                                    + (nqp::atkey(%mods,'m') ?? 2 !! 0)
                                 )
            ),
            QAST::IVal.new(:value(0)),
            QAST::IVal.new(:value($!sequential ?? 1 !! 0)),
            QAST::IVal.new(:value(0)),
            QAST::Op.new(:op<callmethod>, :name<new>,
              nqp::atpos(self.get-implicit-lookups,0).IMPL-TO-QAST($context)
            )
          )
        )
    }

    method visit-children(Code $visitor) { $visitor($!var) }
}

# The base of all regex assertions (things of the form `<...>`, such as subrule
# calls, lookaheads, and user-defined character classes).
class RakuAST::Regex::Assertion
  is RakuAST::Regex::Atom
{
    has int $!allow-eval;

    method IMPL-INTERPOLATE-ASSERTION(
      RakuAST::IMPL::QASTContext $context,
                                 %mods,
                              Mu $expression-qast,
                            Bool $sequential,
                              Mu $PseudoStash
    ) {
        QAST::Regex.new(:rxtype<subrule>, :subtype<method>,
          QAST::NodeList.new(
            QAST::SVal.new(:value<INTERPOLATE_ASSERTION>),
            $expression-qast,
            QAST::IVal.new(:value((nqp::atkey(%mods,'i') ?? 1 !! 0)
                                    + (nqp::atkey(%mods,'m') ?? 2 !! 0)
                                 )
            ),
            QAST::IVal.new(:value($!allow-eval)),
            QAST::IVal.new(:value($sequential ?? 1 !! 0)),
            QAST::IVal.new(:value(1)),
            QAST::Op.new(:op<callmethod>, :name<new>,
              $PseudoStash.IMPL-TO-QAST($context)
            )
          )
        )
    }
}

# An assertion that always passes or always fails.
class RakuAST::Regex::Assertion::PassFail
  is RakuAST::Regex::Assertion
{
    method new() { nqp::create(self) }

    method quantifiable() { False }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        QAST::Regex.new(:rxtype<anchor>, :subtype(self.IMPL-SUBTYPE))
    }
}

# An assertion that always passes.
class RakuAST::Regex::Assertion::Pass
  is RakuAST::Regex::Assertion::PassFail
{
    method IMPL-SUBTYPE() { 'pass' }
}

# An assertion that always fails.
class RakuAST::Regex::Assertion::Fail
  is RakuAST::Regex::Assertion::PassFail
{
    method IMPL-SUBTYPE() { 'fail' }
}

# A named assertion, which may or may not capture. Models `<foo>` and
# `<.foo>`, and also `<foo::bar>`. Forms with arguments or taking a regex
# argument are modeled as subclasses of this.
class RakuAST::Regex::Assertion::Named
  is RakuAST::Regex::Assertion
  does RakuAST::ImplicitLookups
{
    has RakuAST::Name $.name;
    has Bool          $.capturing;

    method new(RakuAST::Name :$name!, Bool :$capturing) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Regex::Assertion::Named,'$!name', $name);
        nqp::bindattr($obj,RakuAST::Regex::Assertion::Named,
          '$!capturing',$capturing ?? True !! False
        );
        $obj
    }

    method set-capturing(Bool $capturing) {
        nqp::bindattr(self, RakuAST::Regex::Assertion::Named, '$!capturing',
            $capturing ?? True !! False);
        Nil
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        my $name := $!name; 

        # A call like <foo> will look for <&foo> and only then do <.foo>
        # (but in both cases it captures).
        if $!capturing && $name.is-identifier {
            [RakuAST::Var::Lexical.new('&' ~ $name.canonicalize)]
        }
        elsif $name.is-identifier || $name.is-indirect-lookup
          && $name.is-multi-part {
            []
        }
        else {
            my @parts := $name.IMPL-UNWRAP-LIST($name.parts);
            [
              RakuAST::Type::Simple.new(
                RakuAST::Name.new(|nqp::slice(@parts,0,nqp::elems(@parts) - 2))
              )
            ]
        }
    }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        self.IMPL-REGEX-QAST-CALL($context)
    }

    method IMPL-REGEX-QAST-CALL(RakuAST::IMPL::QASTContext $context) {
        my $longname := $!name;
        if $longname.is-identifier {
            my str $name := $longname.canonicalize;
            nqp::die('Can only use <sym> token in a proto regex')
              if $name eq 'sym';

            my $lookups := self.get-implicit-lookups;
            my $qast;
            if $!capturing
              && nqp::elems($lookups)
              && (my $lookup := nqp::atpos($lookups,0)).is-resolved
              && nqp::istype(
                   (my $resolution := $lookup.resolution),
                   RakuAST::CompileTimeValue
                 )
              && nqp::istype($resolution.compile-time-value,Regex) {
                my $var-qast := $lookup.IMPL-TO-QAST($context);
                $var-qast.annotate('coderef', $resolution.compile-time-value);
                $qast := QAST::Regex.new(:rxtype<subrule>, :subtype<method>,
                  QAST::NodeList.new($var-qast)
                );
            }

            else {
                $qast := QAST::Regex.new(:rxtype<subrule>,
                  QAST::NodeList.new(QAST::SVal.new(:value($name)))
                );
            }

            if $!capturing {
                $qast.subtype('capture');
                $qast.name($name);
            }
            $qast
        }
        elsif $longname.is-indirect-lookup && !$longname.is-multi-part {
            QAST::Regex.new(:rxtype<subrule>, :subtype<method>,
              QAST::NodeList.new(
                QAST::SVal.new(:value<INDMETHOD>),
                $longname.indirect-lookup-part.IMPL-QAST-INDIRECT-LOOKUP-PART(
                  $context, Mu, 0
                )
              )
            )
        }
        else {
            my @parts := $!name.IMPL-UNWRAP-LIST($!name.parts);
            my @pairs := $!name.IMPL-UNWRAP-LIST($!name.colonpairs);
            my $sub      := nqp::atpos(@parts,-1);
            my $sub-name := RakuAST::Name.new($sub);
            $sub-name.set-colonpairs(@pairs);

            my $lookups := self.get-implicit-lookups;
            my $package := nqp::atpos($lookups,0).meta-object;
            $context.ensure-sc($package);
            my $qast := QAST::Regex.new(:rxtype<subrule>,:subtype<method>,
              QAST::NodeList.new(
                QAST::SVal.new(:value<OTHERGRAMMAR>),
                QAST::WVal.new(:value($package)),
                QAST::SVal.new(:value($sub-name.canonicalize))
              )
            );
            if $!capturing {
                $qast.subtype('capture');
                $qast.name($!name.canonicalize);
            }
            $qast
        }
    }

    method visit-children(Code $visitor) { $visitor($!name) }
}

# A named rule called with args.
class RakuAST::Regex::Assertion::Named::Args
  is RakuAST::Regex::Assertion::Named
{
    has RakuAST::ArgList $.arglist;

    method new(
         RakuAST::Name :$name!,
      RakuAST::ArgList :$arglist,
      RakuAST::ArgList :$args,
                  Bool :$capturing
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Regex::Assertion::Named,'$!name', $name);
        nqp::bindattr($obj,RakuAST::Regex::Assertion::Named,
          '$!capturing',$capturing ?? True !! False);
        nqp::bindattr($obj,RakuAST::Regex::Assertion::Named::Args,
          '$!arglist',$arglist // $args
        );
        $obj
    }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        my $call := self.IMPL-REGEX-QAST-CALL($context);
        $!arglist.IMPL-ADD-QAST-ARGS($context, nqp::atpos($call,0));
        $call
    }

    method visit-children(Code $visitor) {
        $visitor(self.name);
        $visitor($!arglist);
    }
}

# A named rule called with a regex argument.
class RakuAST::Regex::Assertion::Named::RegexArg
  is RakuAST::Regex::Assertion::Named
  does RakuAST::RegexThunk
{
    has RakuAST::Regex $.regex-arg;

    # Used during compilation
    has str $!unique-name;
    has Mu  $!body-qast;

    method new(
       RakuAST::Name :$name!,
      RakuAST::Regex :$regex-arg!,
                Bool :$capturing
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Regex::Assertion::Named,'$!name', $name);
        nqp::bindattr($obj,RakuAST::Regex::Assertion::Named,
          '$!capturing',$capturing ?? True !! False);
        nqp::bindattr($obj,RakuAST::Regex::Assertion::Named::RegexArg,
          '$!regex-arg',$regex-arg
        );
        $obj
    }

    method IMPL-UNIQUE-NAME() {
        (my str $unique-name := $!unique-name)
          ?? $unique-name
          !! nqp::bindattr_s(self,RakuAST::Regex::Assertion::Named::RegexArg,
               '$!unique-name',QAST::Node.unique('!__REGEX_ARG_')
             )
    }

    method IMPL-THUNKED-REGEX-QAST(RakuAST::IMPL::QASTContext $context) {
        $!regex-arg.IMPL-REGEX-TOP-LEVEL-QAST(
          $context, self.meta-object, nqp::hash,
          :body-qast($!body-qast // nqp::die('Misordered regex compilation')),
          :no-scan
        )
    }

    method IMPL-QAST-DECL-CODE(RakuAST::IMPL::QASTContext $context) {
        # Form the block itself and link it with the meta-object. Install it
        # in the lexpad; we'll look it up when we need it. This means we can
        # avoid closure-cloning it per time we enter it, which may help if we
        # are scanning or it's in a quantified thing.
        my $block := self.IMPL-QAST-FORM-BLOCK(
          $context, :blocktype<declaration_static>
        );
        self.IMPL-LINK-META-OBJECT($context, $block);
        QAST::Stmts.new(
          $block,
          QAST::Op.new(:op<bind>,
            QAST::Var.new(:name(self.IMPL-UNIQUE-NAME),
              :scope<lexical>, :decl<var>
            ),
            self.IMPL-CLOSURE-QAST($context)
          )
        )
    }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        my $body-qast := $!regex-arg.IMPL-REGEX-QAST($context, %mods);
        $body-qast := self.IMPL-FLIP-QAST($body-qast)
          if self.name.canonicalize eq 'after';

        $!regex-arg.IMPL-APPLY-ATOM-RATCHET($body-qast, %mods);
        nqp::bindattr(self,RakuAST::Regex::Assertion::Named::RegexArg,
          '$!body-qast',$body-qast
        );

        my $qast     := self.IMPL-REGEX-QAST-CALL($context);
        my $arg-qast :=
          QAST::Var.new(:name(self.IMPL-UNIQUE-NAME), :scope<lexical>);

        # QRegex::NFA reads this annotation to inline a <before ...>
        # argument's regex into the caller's declarative prefix for LTM.
        $arg-qast.annotate('orig_qast', $body-qast);
        nqp::atpos($qast,0).push($arg-qast);
        $qast
    }

    method IMPL-FLIP-QAST($qast) {
        unless nqp::not_i(nqp::istype($qast,QAST::Regex)) {
            my str $rxtype := $qast.rxtype;
            if $rxtype eq 'literal' {
                nqp::bindpos($qast,0,nqp::flip(nqp::atpos($qast,0)));
            }
            elsif $qast.rxtype eq 'concat' {
                my @tmp;
                nqp::while(
                  nqp::elems($qast),
                  @tmp.push($qast.shift)
                );
                nqp::while(
                  nqp::elems(@tmp),
                  $qast.push(self.IMPL-FLIP-QAST(@tmp.pop))
                );
            }
            elsif $rxtype eq 'anchor' {
                my constant SWAPS := nqp::hash(
                  'rwb', 'lwb', 'lwb', 'rwb', 'bol', 'eol',
                  'eol', 'bol', 'bos', 'eos', 'eos', 'bos'
                );
                if (my $swapped := nqp::atkey(SWAPS,$qast.subtype)) {
                    $qast.subtype($swapped);
                }
            }
            else {
                for @($qast) { self.IMPL-FLIP-QAST($_) }
            }
        }
        $qast
    }

    method visit-children(Code $visitor) {
        $visitor(self.name);
        $visitor($!regex-arg);
    }
}

# An alias assertion (where another assertion is given an extra name - or, in
# the case it's anonymous, perhaps just a name).
class RakuAST::Regex::Assertion::Alias
  is RakuAST::Regex::Assertion
{
    has str $.name;
    has RakuAST::Regex::Atom $.assertion;

    method new(str :$name!, RakuAST::Regex::Atom :$assertion!) {
        my $obj := nqp::create(self);
        nqp::bindattr_s($obj,RakuAST::Regex::Assertion::Alias,'$!name',$name);
        nqp::bindattr($obj,RakuAST::Regex::Assertion::Alias,
          '$!assertion',$assertion
        );
        $obj
    }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        my $qast := $!assertion.IMPL-REGEX-QAST($context, %mods);
        $qast.rxtype eq 'subrule'
          ?? self.IMPL-SUBRULE-ALIAS($qast, $!name)
          !! QAST::Regex.new(:name($!name), :rxtype<subcapture>, $qast)
    }

    method visit-children(Code $visitor) { $visitor($!assertion) }
}

# A lookahead assertion (where another assertion is evaluated as a
# zerowidth lookahead, either positive or negative).
class RakuAST::Regex::Assertion::Lookahead
  is RakuAST::Regex::Assertion
{
    has RakuAST::Regex::Atom $.assertion;
    has Bool                 $.negated;

    method new(
      RakuAST::Regex::Atom :$assertion!,
                      Bool :$negated
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Regex::Assertion::Lookahead,
          '$!negated',$negated ?? True !! False);
        nqp::bindattr($obj,RakuAST::Regex::Assertion::Lookahead,
          '$!assertion',$assertion
        );
        $obj
    }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        my $qast := $!assertion.IMPL-REGEX-QAST($context, %mods);

        # An anchor is already zero width, and changing its subtype would
        # turn a failing one into a check that always passes.
        if $qast.rxtype eq 'anchor' {
            $qast.subtype($qast.subtype eq 'fail' ?? 'pass' !! 'fail')
              if $!negated;
        }
        else {
            $qast.subtype('zerowidth');
            $qast.negate(!$qast.negate) if $!negated;
        }
        $qast
    }

    method visit-children(Code $visitor) { $visitor($!assertion) }
}

# An assertion that evaluates a block of code and then interpolates the result,
# treating it as code to be evaluated.
class RakuAST::Regex::Assertion::InterpolatedBlock
  is RakuAST::Regex::Assertion
  does RakuAST::ImplicitLookups
{
    has RakuAST::Block $.block;
    has Bool           $.sequential;

    method new(RakuAST::Block :$block!, Bool :$sequential, Bool :$allow-eval) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Regex::Assertion::InterpolatedBlock,
          '$!block',$block
        );
        nqp::bindattr($obj,RakuAST::Regex::Assertion::InterpolatedBlock,
          '$!sequential',$sequential ?? True !! False
        );
        nqp::bindattr_i($obj,RakuAST::Regex::Assertion,
          '$!allow-eval',$allow-eval ?? 1 !! 0
        );
        $obj
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [ RakuAST::Type::Setting.from-identifier('PseudoStash') ]
    }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        self.IMPL-INTERPOLATE-ASSERTION(
          $context,
          %mods,
          self.IMPL-REGEX-BLOCK-CALL($context, $!block),
          $!sequential,
          nqp::atpos(self.get-implicit-lookups,0)
        )
    }

    method visit-children(Code $visitor) { $visitor($!block) }
}

# An assertion that does a variable lookup and then interpolates the result,
# treating it as code to be evaluated.
class RakuAST::Regex::Assertion::InterpolatedVar
  is RakuAST::Regex::Assertion
  does RakuAST::ImplicitLookups
  does RakuAST::CheckTime
{
    has RakuAST::Expression $.var;
    has Bool                $.sequential;

    method new(
      RakuAST::Expression :$var!,
                     Bool :$sequential,
                     Bool :$allow-eval
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Regex::Assertion::InterpolatedVar,
          '$!var',$var
        );
        nqp::bindattr($obj,RakuAST::Regex::Assertion::InterpolatedVar,
          '$!sequential',$sequential ?? True !! False
        );
        nqp::bindattr_i($obj,RakuAST::Regex::Assertion,
          '$!allow-eval', $allow-eval ?? 1 !! 0
        );
        $obj
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [ RakuAST::Type::Setting.from-identifier('PseudoStash') ]
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.add-sorry(
          $resolver.build-exception('X::Attribute::Regex',
            :symbol($!var.name)
          )
        ) if nqp::istype($!var,RakuAST::Var::Attribute);
    }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        self.IMPL-INTERPOLATE-ASSERTION(
          $context,
          %mods,
          $!var.IMPL-TO-QAST($context),
          $!sequential,
          nqp::atpos(self.get-implicit-lookups,0)
        )
    }

    method visit-children(Code $visitor) { $visitor($!var) }
}

# An assertion of the form <&foo> or <&foo($arg)>, which resolves the callable
# (typically a lexical rules) and then calls it.
class RakuAST::Regex::Assertion::Callable
  is RakuAST::Regex::Assertion
{
    has RakuAST::Term    $.callee;
    has RakuAST::ArgList $.arglist;

    method new(
         RakuAST::Term :$callee!,
      RakuAST::ArgList :$arglist,
      RakuAST::ArgList :$args
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Regex::Assertion::Callable,
          '$!callee',$callee
        );
        nqp::bindattr($obj,RakuAST::Regex::Assertion::Callable,
          '$!arglist',$arglist // $args // RakuAST::ArgList
        );
        $obj
    }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        my $node-list := QAST::NodeList.new(
          QAST::SVal.new(:value<CALL_SUBRULE>),
          $!callee.IMPL-TO-QAST($context)
        );
        $!arglist.IMPL-ADD-QAST-ARGS($context, $node-list)
          if $!arglist;
        QAST::Regex.new(:rxtype<subrule>, :subtype<method>, $node-list)
    }

    method visit-children(Code $visitor) {
        $visitor($!callee);
        $visitor($!arglist) if nqp::isconcrete($!arglist);
    }
}

# An assertion that evaluates a block of code and then decides whether to match
# based on the boolification of the produced result.
class RakuAST::Regex::Assertion::PredicateBlock
  is RakuAST::Regex::Assertion
{
    has RakuAST::Block $.block;
    has Bool           $.negated;

    method new(
      RakuAST::Block :$block!,
                Bool :$negated
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Regex::Assertion::PredicateBlock,
          '$!negated',$negated ?? True !! False
        );
        nqp::bindattr($obj,RakuAST::Regex::Assertion::PredicateBlock,
          '$!block',$block
        );
        $obj
    }

    method quantifiable() { False }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        QAST::Regex.new(:rxtype<qastnode>, :subtype<zerowidth>,
          :negate($!negated ?? 1 !! 0),
          self.IMPL-REGEX-BLOCK-CALL($context, $!block)
        )
    }

    method visit-children(Code $visitor) { $visitor($!block) }
}

# An assertion containing one or more character class elements.
class RakuAST::Regex::Assertion::CharClass
  is RakuAST::Regex::Assertion
{
    has Mu $!elements;

    method new(*@elements) {
        my $obj := nqp::create(self);
        nqp::die(
          'RakuAST::Regex::Assertion::CharClass must have at least one element'
        ) unless nqp::elems(@elements);

        for @elements {
            nqp::die(
              'Can only construct a RakuAST::Regex::Assertion::CharClass with elements of type RakuAST::Regex::CharClassElement'
            ) unless nqp::istype($_,RakuAST::Regex::CharClassElement);
        }

        nqp::bindattr($obj,RakuAST::Regex::Assertion::CharClass,
          '$!elements',@elements
        );
        $obj
    }

    method elements() {
        self.IMPL-WRAP-LIST($!elements)
    }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        my $elements := $!elements;

        # Compile the first element.
        my $first := nqp::atpos($elements,0);
        my $qast  := $first.IMPL-CCLASS-QAST($context, %mods, True);

        # Add further elements, exactly how depending on the exact nature of
        # the elements
        my int $n := nqp::elems($!elements);
        if $n > 1 {
            my int $i;  # skip first
            while ++$i < $n {
                my $elem := nqp::atpos($elements,$i);
                my $elem-qast := $elem.IMPL-CCLASS-QAST($context, %mods, False);
                if !$elem.negated {
                    $qast := QAST::Regex.new(:rxtype<alt>, $qast, $elem-qast);
                }

                # An enumeration with nothing in it compiles to an anchor that
                # fails, and subtracting nothing leaves the class alone.
                elsif $elem-qast.rxtype ne 'anchor' {

                    # A subtracted element compiles negated, so a zerowidth
                    # check of it ahead of the class built so far excludes its
                    # characters. A subtracted enumeration with more than one
                    # part already compiles to that check, ahead of the `.`
                    # that consumes the character.
                    # Mirrors QRegex::P6Regex::Actions.assertion:sym<[>.
                    my $check;
                    if $elem-qast.rxtype eq 'concat' {
                        $check := nqp::atpos($elem-qast,0);
                    }
                    else {
                        $elem-qast.subtype('zerowidth');
                        $check := QAST::Regex.new(:rxtype<conj>,
                          :subtype<zerowidth>, $elem-qast
                        );
                    }
                    $qast := QAST::Regex.new(:rxtype<concat>, $check, $qast);
                }
            }
        }

        $qast
    }

    method visit-children(Code $visitor) {
        for $!elements {
            $visitor($_);
        }
    }
}

class RakuAST::Regex::Assertion::Recurse
  is RakuAST::Regex::Assertion
{
    method new() { nqp::create(self) }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        QAST::Regex.new(:rxtype<subrule>, :subtype<method>,
          QAST::NodeList.new(
            QAST::SVal.new(:value<RECURSE>)
          )
        )
    }
}

# The base of all user-defined character class elements.
class RakuAST::Regex::CharClassElement
  is RakuAST::Node
{
    has Bool $.negated;
}

# A character class element that calls another rule (for example, <-alpha>).
class RakuAST::Regex::CharClassElement::Rule
  is RakuAST::Regex::CharClassElement
{
    has str $.name;

    method new(str :$name!, Bool :$negated) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Regex::CharClassElement,
          '$!negated',$negated ?? True !! False
        );
        nqp::bindattr_s($obj,RakuAST::Regex::CharClassElement::Rule,
          '$!name',$name
        );
        $obj
    }

    method IMPL-CCLASS-QAST(
      RakuAST::IMPL::QASTContext $context,
                                 %mods,
                            Bool $first
    ) {
        my $negate := self.negated;
        my $name := QAST::NodeList.new(QAST::SVal.new( :value($!name) ));
        $negate && $first
          ?? QAST::Regex.new(:rxtype<concat>,
               QAST::Regex.new(:rxtype<subrule>, :subtype<zerowidth>, :$negate,
                 $name
               ),
               QAST::Regex.new(:rxtype<cclass>, :name<.>)
             )
          !! QAST::Regex.new(:rxtype<subrule>, :subtype<method>, :$negate,
               $name
             )
    }
}

# A character class element that tests a Unicode property.
class RakuAST::Regex::CharClassElement::Property
  is RakuAST::Regex::CharClassElement
{
    has str                 $.property;
    has Bool                $.inverted;
    has RakuAST::Expression $.predicate;

    method new(
                      str :$property!,
                     Bool :$inverted,
      RakuAST::Expression :$predicate,
                     Bool :$negated
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr_s($obj,RakuAST::Regex::CharClassElement::Property,
          '$!property',$property
        );
        nqp::bindattr($obj,RakuAST::Regex::CharClassElement::Property,
          '$!inverted',$inverted ?? True !! False
        );
        nqp::bindattr($obj,RakuAST::Regex::CharClassElement::Property,
          '$!predicate',$predicate // RakuAST::Expression
        );
        nqp::bindattr($obj,RakuAST::Regex::CharClassElement,
          '$!negated',$negated ?? True !! False
        );
        $obj
    }

    method IMPL-CCLASS-QAST(
      RakuAST::IMPL::QASTContext $context,
                                 %mods,
                            Bool $first
    ) {
        my $negate := self.negated ?? !$!inverted !! $!inverted;
        my $qast := QAST::Regex.new(:rxtype<uniprop>, :$negate, $!property);

        $qast.push($!predicate.IMPL-TO-QAST($context))
          if $!predicate;

        $qast
    }

    method visit-children(Code $visitor) {
        $visitor($!predicate) if nqp::isconcrete($!predicate);
    }
}

# A character class element that is a user-defined enumeration of characters,
# including characters, ranges, and backslash sequences.
class RakuAST::Regex::CharClassElement::Enumeration
  is RakuAST::Regex::CharClassElement
  does RakuAST::CheckTime
{
    has Mu $!elements;

    method new(List :$elements!, Bool :$negated) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Regex::CharClassElement,
          '$!negated',$negated ?? True !! False
        );
        nqp::bindattr($obj, RakuAST::Regex::CharClassElement::Enumeration,
          '$!elements',self.IMPL-UNWRAP-LIST($elements)
        );
        $obj
    }

    method elements() {
        self.IMPL-WRAP-LIST($!elements)
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        if nqp::elems($!elements) {
            for $!elements {
                self.add-sorry(
                  $resolver.build-exception('X::AdHoc',
                    :payload("Character classes can only be built with RakuAST::Regex::CharClassEnumerationElement objects,\n not with " ~ $_.HOW.name($_) ~ " elements")
                  )
                ) unless nqp::istype(
                           $_,RakuAST::Regex::CharClassEnumerationElement
                         );
            }
        }
        else {
            self.add-worry(
              $resolver.build-exception('X::AdHoc',
                :payload("Character classes without elements will never match")
              )
            )
        }
    }

    method IMPL-CCLASS-QAST(
      RakuAST::IMPL::QASTContext $context,
                                 %mods,
                            Bool $first
    ) {
        my $negated := self.negated;

        # Go through the elements, which either produce characters to go into an
        # enumeration or a QAST node.
        my str $enum := '';
        my @alts;
        for $!elements {
            my str $enum-contrib := $_.IMPL-CCLASS-ENUM-CHARS(%mods);
            $enum-contrib
              ?? ($enum := nqp::concat($enum,$enum-contrib))
              !! @alts.push(
                   $_.IMPL-CCLASS-ENUM-QAST($context, %mods, $negated)
                 );
        }

        # If we collected characters, add the enumeration to the alternation
        # parts we'll compile into.
        if $enum {
            $enum := self.IMPL-FOLD-ENUM($enum, %mods, @alts)
              if nqp::atkey(%mods,'i') || nqp::atkey(%mods,'m');
            @alts.push(self.IMPL-ENUMCHARLIST-QAST($enum, %mods))
              if $enum;
        }

        nqp::iseq_i(nqp::elems(@alts),1)
          # A single alternation part can compile into just that.
          ?? nqp::atpos(@alts,0)
          !! nqp::elems(@alts)
            ?? $negated
              ?? QAST::Regex.new(:rxtype<concat>,
                   QAST::Regex.new(:rxtype<conj>, :subtype<zerowidth>, |@alts),
                   QAST::Regex.new(:rxtype<cclass>, :name<.>)
                 )
              !! QAST::Regex.new(:rxtype<alt>, |@alts)
            # An empty enumation always fails.
            !! QAST::Regex.new(:rxtype<anchor>, :subtype<fail>)
    }

    method IMPL-ENUMCHARLIST-QAST(str $chars, %mods) {
        QAST::Regex.new(:rxtype<enumcharlist>, :negate(self.negated),
          :subtype(%mods<m> ?? 'ignoremark' !! ''),
          $chars
        )
    }

    # Folds the assembled entries for ignoremark and ignorecase. This happens
    # after assembly since adjacent entries can form one grapheme. A folded
    # entry that would form one with the entry before it is pushed onto @alts
    # as an enumeration of its own. A case form that is not a single
    # character cannot be an entry and is left out.
    method IMPL-FOLD-ENUM(str $entries, %mods, @alts) {
        my str $folded := '';
        my int $ignorecase := nqp::ifnull(nqp::atkey(%mods,'i'),0);
        my int $ignoremark := nqp::ifnull(nqp::atkey(%mods,'m'),0);
        my int $n := nqp::chars($entries);
        my int $i := -1;
        while ++$i < $n {
            my str $c := $ignoremark
              ?? nqp::chr(nqp::ordbaseat($entries,$i))
              !! nqp::substr($entries,$i,1);
            $folded := self.IMPL-ADD-ENTRY($folded, $c, %mods, @alts);

            if $ignorecase {
                for nqp::fc($c),nqp::uc($c),nqp::lc($c),nqp::tc($c) -> str $form
                {
                    $folded := self.IMPL-ADD-ENTRY($folded, $form, %mods, @alts)
                      if nqp::iseq_i(nqp::chars($form),1)
                      && nqp::isne_s($form,$c);
                }
            }
        }
        $folded
    }

    method IMPL-ADD-ENTRY(str $folded, str $c, %mods, @alts) {
        my str $joined := $folded ~ $c;
        if nqp::index($folded, $c) >= 0 {
            $folded
        }
        elsif nqp::chars($joined) == nqp::chars($folded) + 1 {
            $joined
        }
        else {
            @alts.push(self.IMPL-ENUMCHARLIST-QAST($c, %mods));
            $folded
        }
    }

    method visit-children(Code $visitor) {
        for $!elements {
            $visitor($_);
        }
    }
}

# A single character in a character class enumeration (for example,
# the "a" in `<[a]>`).
class RakuAST::Regex::CharClassEnumerationElement::Character
  is RakuAST::Node
  does RakuAST::Regex::CharClassEnumerationElement
{
    has str $.character;

    method new(str $character) {
        my $obj := nqp::create(self);
        nqp::bindattr_s($obj,
          RakuAST::Regex::CharClassEnumerationElement::Character,
          '$!character',$character
        );
        $obj
    }

    method IMPL-CCLASS-ENUM-CHARS(%mods) { $!character }
}

# A range of characters in a character class enumeration, for example the a..f
# in `<[a..f]>`. Constructed with two integer codepoints, which means that a
# number of problems are not possible at the AST level.
class RakuAST::Regex::CharClassEnumerationElement::Range
  is RakuAST::Node
  does RakuAST::CheckTime
  does RakuAST::Regex::CharClassEnumerationElement
{
    has int $.from;
    has int $.to;

    method new(int :$from!, int :$to!) {
        my $obj := nqp::create(self);
        nqp::bindattr_i($obj,RakuAST::Regex::CharClassEnumerationElement::Range,
          '$!from',$from
        );
        nqp::bindattr_i($obj,RakuAST::Regex::CharClassEnumerationElement::Range,
          '$!to', $to
        );
        $obj
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.add-sorry(
          $resolver.build-exception('X::AdHoc',
            :payload("Illegal reversed character range")
          )
        ) if $!from > $!to;
    }

    method IMPL-CCLASS-ENUM-QAST(
      RakuAST::IMPL::QASTContext $context,
                                 %mods,
                            Bool $negate
    ) {
        QAST::Regex.new(:rxtype<charrange>, :$negate,
          self.IMPL-CASE-MARK(%mods),
          QAST::IVal.new(:value($!from)),
          QAST::IVal.new(:value($!to))
        )
    }
}

# The base of all internal modifiers.
class RakuAST::Regex::InternalModifier
  is RakuAST::Regex::Atom
{
    has  str $.modifier;  # for proper deparsing
    has Bool $.negated;

    method new(Str :$modifier, Bool :$negated) {
        my $obj := nqp::create(self);
        nqp::bindattr_s($obj,RakuAST::Regex::InternalModifier,
          '$!modifier',$modifier // self.key
        );
        nqp::bindattr($obj,RakuAST::Regex::InternalModifier,
          '$!negated',$negated ?? True !! False
        );
        $obj
    }

    method quantifiable()         { False }
    method whitespace-wrappable() { False }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        nqp::bindkey(%mods,self.key,!self.negated);
        Nil
    }
}

# The ignorecase internal modifier.
class RakuAST::Regex::InternalModifier::IgnoreCase
  is RakuAST::Regex::InternalModifier
{
    method key() { 'i' }
}

# The ignoremark internal modifier.
class RakuAST::Regex::InternalModifier::IgnoreMark
  is RakuAST::Regex::InternalModifier
{
    method key() { 'm' }
}

# The ratchet internal modifier.
class RakuAST::Regex::InternalModifier::Ratchet
  is RakuAST::Regex::InternalModifier
{
    method key() { 'r' }
}

# The sigspace internal modifier.
class RakuAST::Regex::InternalModifier::Sigspace
  is RakuAST::Regex::InternalModifier
{
    method key() { 's' }
}

# The dba internal modifier, which names the current part of the regex
# for error reporting purposes.
class RakuAST::Regex::InternalModifier::Dba
  is RakuAST::Regex::InternalModifier
{
    has Str $.name;

    method new(str :$name!) {
        my $obj := nqp::create(self);
        nqp::bindattr_s($obj,RakuAST::Regex::InternalModifier,
          '$!modifier','dba'
        );
        nqp::bindattr($obj,RakuAST::Regex::InternalModifier,'$!negated',False);
        nqp::bindattr($obj,RakuAST::Regex::InternalModifier::Dba,
          '$!name',nqp::box_s($name,Str)
        );
        $obj
    }

    method key() { 'dba' }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        my str $name := self.name;
        nqp::bindkey(%mods,'dba',$name);
        QAST::Regex.new(:rxtype<dba>, :$name)
    }
}

# A quantified atom in a regex - that is, an atom with a quantifier and
# optional separator.
class RakuAST::Regex::QuantifiedAtom
  is RakuAST::Regex::Term
  does RakuAST::CheckTime
{
    has RakuAST::Regex::Atom       $.atom;
    has RakuAST::Regex::Quantifier $.quantifier;
    has RakuAST::Regex::Term       $.separator;
    has Bool                       $.trailing-separator;

    method new(
            RakuAST::Regex::Atom :$atom!,
      RakuAST::Regex::Quantifier :$quantifier!,
            RakuAST::Regex::Term :$separator,
                            Bool :$trailing-separator
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Regex::QuantifiedAtom,'$!atom',$atom);
        nqp::bindattr($obj,RakuAST::Regex::QuantifiedAtom,
          '$!quantifier',$quantifier
        );
        nqp::bindattr($obj,RakuAST::Regex::QuantifiedAtom,
          '$!separator',$separator // RakuAST::Regex::Term
        );
        nqp::bindattr($obj,RakuAST::Regex::QuantifiedAtom,
          '$!trailing-separator',$trailing-separator ?? True !! False
        );
        $obj
    }

    method replace-atom(RakuAST::Regex::Atom $atom) {
        nqp::bindattr(self,RakuAST::Regex::QuantifiedAtom,'$!atom',$atom);
        Nil
    }

    method IMPL-CAPTURE-TARGET() { $!atom.IMPL-CAPTURE-TARGET }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.add-sorry(
          $resolver.build-exception('X::Syntax::Regex::NonQuantifiable')
        ) unless $!atom.quantifiable;
    }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        my $atom  := $!atom.IMPL-REGEX-QAST($context, %mods);
        my $quant := $!quantifier.IMPL-QAST-QUANTIFY($context, $atom, %mods);

        if $!separator {
            my $separator-qast := $!separator.IMPL-APPLY-ATOM-RATCHET(
              $!separator.IMPL-REGEX-QAST($context, %mods),
              %mods
            );
            $quant.push($separator-qast);
            $!trailing-separator
              ?? QAST::Regex.new(:rxtype<concat>,
                   $quant,
                   QAST::Regex.new(:rxtype<quant>, :min(0), :max(1),
                   #NOTE this has to be the same QAST object as pushed into
                   # quant, so it'll get the same capture group assigned.
                     $separator-qast,
                   )
                 )
              !! $quant
        }
        else {
            $quant
        }
    }

    method visit-children(Code $visitor) {
        $visitor($!atom);
        $visitor($!quantifier);
        $visitor($!separator) if nqp::isconcrete($!separator);
    }
}

# The base of all regex quantifiers.
class RakuAST::Regex::Quantifier
  is RakuAST::Node
{
    has RakuAST::Regex::Backtrack $.backtrack;

    method new(RakuAST::Regex::Backtrack :$backtrack) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::Regex::Quantifier, '$!backtrack',
            nqp::istype($backtrack, RakuAST::Regex::Backtrack)
                ?? $backtrack
                !! RakuAST::Regex::Backtrack);
        $obj
    }

    method visit-children(Code $visitor) {
        $visitor($!backtrack) if nqp::isconcrete($!backtrack);
    }
}

# The zero or one (?) quantifier.
class RakuAST::Regex::Quantifier::ZeroOrOne
  is RakuAST::Regex::Quantifier
{
    method IMPL-QAST-QUANTIFY(
      RakuAST::IMPL::QASTContext $context,
                              Mu $qast,
                                 %mods
    ) {
        self.backtrack.IMPL-QAST-APPLY(
          QAST::Regex.new(:rxtype<quant>, :subtype<item>, :min(0), :max(1),
            $qast
          ),
          %mods
        )
    }
}

# The zero or more (*) quantifier.
class RakuAST::Regex::Quantifier::ZeroOrMore
  is RakuAST::Regex::Quantifier
{
    method IMPL-QAST-QUANTIFY(
      RakuAST::IMPL::QASTContext $context,
                              Mu $qast,
                                 %mods
    ) {
        self.backtrack.IMPL-QAST-APPLY(
          QAST::Regex.new(:rxtype<quant>, :min(0), :max(-1), $qast),
          %mods
        )
    }
}

# The one or more (+) quantifier.
class RakuAST::Regex::Quantifier::OneOrMore
  is RakuAST::Regex::Quantifier
{
    method IMPL-QAST-QUANTIFY(
      RakuAST::IMPL::QASTContext $context,
                              Mu $qast,
                                 %mods
    ) {
        self.backtrack.IMPL-QAST-APPLY(
          QAST::Regex.new(:rxtype<quant>, :min(1), :max(-1), $qast),
          %mods
        )
    }
}

# The literal range (** 1..5) quantifier.
class RakuAST::Regex::Quantifier::Range
  is RakuAST::Regex::Quantifier
  does RakuAST::CheckTime
{
    has Int  $.min;
    has Int  $.max;
    has Bool $.excludes-min;
    has Bool $.excludes-max;

    method new(
                            Int :$min,
                            Int :$max,
                           Bool :$excludes-max,
                           Bool :$excludes-min,
      RakuAST::Regex::Backtrack :$backtrack
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Regex::Quantifier,
          '$!backtrack',nqp::istype($backtrack,RakuAST::Regex::Backtrack)
                          ?? $backtrack
                          !! RakuAST::Regex::Backtrack
        );
        nqp::bindattr($obj,RakuAST::Regex::Quantifier::Range,
          '$!min', $min // Int
        );
        nqp::bindattr($obj,RakuAST::Regex::Quantifier::Range,
          '$!max',$max // Int
        );
        nqp::bindattr($obj,RakuAST::Regex::Quantifier::Range,
          '$!excludes-min',$excludes-min ?? True !! False
        );
        nqp::bindattr($obj,RakuAST::Regex::Quantifier::Range,
          '$!excludes-max',$excludes-max ?? True !! False
        );
        $obj
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.add-sorry(
          $resolver.build-exception('X::Syntax::Regex::QuantifierValue',
            :empty-range
          )
        ) if nqp::defined($!max)
          && nqp::islt_i(
               ($!max - ($!excludes-max ?? 1 !! 0)),
               ($!min // 0 + ($!excludes-min ?? 1 !! 0))
             );
    }

    method IMPL-QAST-QUANTIFY(
      RakuAST::IMPL::QASTContext $context,
                              Mu $qast,
                                 %mods
    ) {
        my int $min := $!min // 0;
        ++$min if $!excludes-min;

        my int $max := -1;
        if nqp::defined($!max) {
            $max := $!max;
            --$max if $!excludes-max;
        }

        self.backtrack.IMPL-QAST-APPLY(
          QAST::Regex.new(:rxtype<quant>, :$min, :$max, $qast),
          %mods
        )
    }
}

# The block range (** {$n..$m}) quantifier.
class RakuAST::Regex::Quantifier::BlockRange
  is RakuAST::Regex::Quantifier
{
    has RakuAST::Block $.block;

    method new(
                 RakuAST::Block :$block!,
      RakuAST::Regex::Backtrack :$backtrack
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Regex::Quantifier,
          '$!backtrack',nqp::istype($backtrack,RakuAST::Regex::Backtrack)
             ?? $backtrack
             !! RakuAST::Regex::Backtrack
        );
        nqp::bindattr($obj,RakuAST::Regex::Quantifier::BlockRange,
          '$!block',$block
        );
        $obj
    }

    method IMPL-QAST-QUANTIFY(
      RakuAST::IMPL::QASTContext $context,
                              Mu $qast,
                                 %mods
    ) {
        self.backtrack.IMPL-QAST-APPLY(
          QAST::Regex.new(:rxtype<dynquant>,
            $qast,
            QAST::Op.new(:op<callmethod>, :name<DYNQUANT_LIMITS>,
              QAST::Var.new(:name('$¢'), :scope<lexical>),
              RakuAST::Regex.IMPL-REGEX-BLOCK-CALL($context, $!block)
            ),
          ),
          %mods
        )
    }

    method visit-children(Code $visitor) {
        $visitor(self.backtrack) if nqp::isconcrete(self.backtrack);
        $visitor($!block);
    }
}

# An atom followed by a backtracking modifier.
class RakuAST::Regex::BacktrackModifiedAtom
  is RakuAST::Regex::Term
{
    has RakuAST::Regex::Atom      $.atom;
    has RakuAST::Regex::Backtrack $.backtrack;

    method new(
           RakuAST::Regex::Atom :$atom!,
      RakuAST::Regex::Backtrack :$backtrack!
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Regex::BacktrackModifiedAtom,
          '$!atom',$atom
        );
        nqp::bindattr($obj,RakuAST::Regex::BacktrackModifiedAtom,
          '$!backtrack',$backtrack
        );
        $obj
    }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        my $atom := $!atom.IMPL-REGEX-QAST($context, %mods);
        $atom.backtrack
          ?? $atom
          !! $!backtrack.IMPL-QAST-APPLY($atom, %mods)
    }

    method IMPL-CAPTURE-TARGET() { $!atom.IMPL-CAPTURE-TARGET }

    method visit-children(Code $visitor) {
        $visitor($!atom);
        $visitor($!backtrack);
    }
}

# Backtracking modifiers.
class RakuAST::Regex::Backtrack
  is RakuAST::Node
{
    # These classes purely exist as markers and don't need to be
    # instantiated.  However, some people might do that and then
    # find deparsing doesn't work because deparsing only checks
    # for the type objects.  Alternately, we could make calling
    # .new here a worry, but that also seems a bit over the top.
    # So just return the type object as if .new was never called.
    method new() { self }

    # A default quantifier carries no backtrack of its own. In a ratchet
    # regex the enclosing atom position applies the ratchet via
    # IMPL-APPLY-ATOM-RATCHET, once any significant whitespace is attached.
    method IMPL-QAST-APPLY(Mu $qast, %mods) {
        $qast
    }
}
class RakuAST::Regex::Backtrack::Greedy
  is RakuAST::Regex::Backtrack
{
    method IMPL-QAST-APPLY(Mu $qast, %mods) {
        $qast.backtrack('g');
        $qast
    }
}
class RakuAST::Regex::Backtrack::Frugal
  is RakuAST::Regex::Backtrack
{
    method IMPL-QAST-APPLY(Mu $qast, %mods) {
        $qast.backtrack('f');
        $qast
    }
}
class RakuAST::Regex::Backtrack::Ratchet
  is RakuAST::Regex::Backtrack
{
    method IMPL-QAST-APPLY(Mu $qast, %mods) {
        $qast.backtrack('r');
        $qast
    }
}

# A regex atom or term followed by some whitespace
class RakuAST::Regex::WithWhitespace
  is RakuAST::Regex::Atom
{
    has RakuAST::Regex::Term $.regex;

    method new(RakuAST::Regex::Term $regex) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Regex::WithWhitespace,'$!regex',$regex);
        $obj
    }

    method IMPL-REGEX-QAST(RakuAST::IMPL::QASTContext $context, %mods) {
        my $qast := $!regex.IMPL-REGEX-QAST($context, %mods);
        nqp::atkey(%mods,'s')
          ?? QAST::Regex.new(:rxtype<concat>,
               $qast,
               QAST::Regex.new:
                 :rxtype<subrule>, :subtype<method>, :name<ws>,
                 QAST::NodeList.new(QAST::SVal.new( :value('ws') ))
             )
          !! $qast
    }

    method visit-children(Code $visitor) {
        $visitor($!regex);
    }
    method whitespace-wrappable() { False }
}
