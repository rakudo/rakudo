# A blockoid represents the block part of some kind of code declaration.
class RakuAST::Blockoid
  is RakuAST::Node
  does RakuAST::SinkPropagator
  does RakuAST::BeginTime
{
    has RakuAST::StatementList $.statement-list;

    method new(RakuAST::StatementList $statement-list?) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::Blockoid, '$!statement-list',
            $statement-list // RakuAST::StatementList.new);
        $obj
    }

    method propagate-sink(Bool $is-sunk) {
        $!statement-list.propagate-sink($is-sunk, :has-block-parent(True))
    }

    method visit-children(Code $visitor) {
        $visitor($!statement-list);
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        $!statement-list.to-begin-time($resolver, $context); # In case it's the default we created in the ctor.
        Nil
    }

    method IMPL-TO-QAST(RakuAST::IMPL::QASTContext $context, :$immediate) {
        my $stmts := $!statement-list.IMPL-TO-QAST($context);
        $stmts.push(QAST::WVal.new( :value(Nil) ))
          if $stmts.elems == 0;
        $stmts
    }

    method IMPL-CAN-INTERPRET() { $!statement-list.IMPL-CAN-INTERPRET }

    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx) {
        $!statement-list.IMPL-INTERPRET($ctx)
    }
}

# Marker for what may serve as the body of a regex declaration.
role RakuAST::RegexBody {}

class RakuAST::OnlyStar
  is RakuAST::Blockoid
  is RakuAST::Term
  does RakuAST::RegexBody
{
    method new() {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::Blockoid, '$!statement-list',
          RakuAST::StatementList.new);
        $obj
    }

    method IMPL-TO-QAST(RakuAST::IMPL::QASTContext $context, :$immediate) {
        nqp::findmethod(RakuAST::Expression, 'IMPL-TO-QAST')(self, $context)
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        True  # `{*}` dispatches to candidates, so it is never useless when sunk
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        # The dispatch op is the only code in an onlystar body, and a
        # frame's location, as reported by Code.file and Code.line, comes
        # from its first annotation. Carry the origin on a statement node
        # so the frame is annotated at all. Without one the location
        # degrades to the bytecode file, which breaks consumers that
        # recognize setting routines by the SETTING:: file prefix, the
        # way Routine.IS-SETTING-ONLY-D does for the smartmatch
        # dispatcher's junction handling.
        self.IMPL-SET-NODE(
          QAST::Stmts.new(
            QAST::Op.new(:op<dispatch>,
              QAST::SVal.new(:value<boot-resume>),
              QAST::IVal.new(:value(nqp::const::DISP_ONLYSTAR))
            )
          ),
          :key
        );
    }

    method IMPL-REGEX-TOP-LEVEL-QAST(
      RakuAST::IMPL::QASTContext  $context,
                              Mu  $code-object,
                                  %mods,
                             int :$no-scan,
                              Mu :$body-qast,
                             str :$name
    ) {
        QAST::Op.new(:op<callmethod>, :name<!protoregex>,
          QAST::Var.new(:name('self'), :scope<local>),
          QAST::SVal.new(:value($name))
        )
    }
}

# Marker for all code-y things.
role RakuAST::Code
  does RakuAST::ParseTime
{
    has Bool $.custom-args;
    has Mu   $!qast-block;
    has int  $!fired-by-its-scope;
    has str  $!cuid;

    # A BEGIN-time use forces compilation ahead of the unit's optimize
    # walk, and the QAST block that compilation forms is cached. These
    # record that the cache was formed early, and with what arguments,
    # so the block can be re-formed once the marks are known.
    has int $!begin-time-cached;

    # Set when a dynamic compilation forms this block, so the sites that
    # hand out a closure of it or declare it bind its do to the running
    # compilation.
    has int $!dynamically-compiled;
    has str $!begin-cache-blocktype;
    has Mu $!begin-cache-expression;

    # Set when the early block holds a stand-in, such as a heredoc that awaited
    # its body, so the block is formed again for the unit even when it is not
    # optimized.
    has int $!begin-cache-form-again;

    # The dynamic compilation that last formed the block, so one compilation
    # forms a stand-in again at most once.
    has Mu $!begin-cache-formed-in;

    # A control-flow statement (if/unless/with/without/while/until/loop) runs
    # its branch inline, so `&?BLOCK` inside it means the enclosing real block,
    # not the branch. Such branches are marked here to be skipped when locating
    # the block `&?BLOCK` refers to.
    has int $!immediate-block-user-body;

    # Set once this block has grown the implicit `&?BLOCK` lexical, so a second
    # reference does not add a duplicate declaration.
    has int $!has-block-variable;

    method set-immediate-block-user-body() {
        nqp::bindattr_i(self, RakuAST::Code, '$!immediate-block-user-body', 1);
    }
    method is-immediate-block-user-body(--> Bool) {
        $!immediate-block-user-body
    }

    method set-custom-args() {
        nqp::bindattr(self, RakuAST::Code, '$!custom-args', True);
    }

    method signature() { Nil }

    method PERFORM-PARSE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        Nil
    }

    # Ensure this block declares the implicit `&?BLOCK` lexical, bound to its
    # own code object. A reference to `&?BLOCK` requests this on the innermost
    # enclosing real block, so inner control-flow branches resolve `&?BLOCK`
    # lexically to it regardless of whether they end up as their own frame.
    method IMPL-ENSURE-BLOCK-VARIABLE() {
        unless $!has-block-variable {
            nqp::bindattr_i(self, RakuAST::Code, '$!has-block-variable', 1);
            self.add-generated-lexical-declaration(
              RakuAST::VarDeclaration::Implicit::CurrentBlock.new
            );
        }
    }

    method IMPL-EXTRA-BEGIN-TIME-DECLS(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        []
    }

    # The node whose code object and QAST block stand for this one. A
    # thunk with a block body hands out that block's, so the block is
    # also the node carrying the dynamic compilation mark and the QAST
    # block a closure of it binds.
    method IMPL-CODE-CARRIER() { self }

    # Whether the scope the code belongs to declares the code, as one binding
    # its lexical or firing it as a phaser does, so the closure that scope
    # takes has it as its outer.
    method IMPL-DECLARED-BY-ITS-SCOPE() { $!fired-by-its-scope }

    # Marks code that runs apart from where it sits, as the block of a will
    # trait does, which the scope declaring its target declares.
    method IMPL-SET-FIRED-BY-ITS-SCOPE() {
        nqp::bindattr_i(self, RakuAST::Code, '$!fired-by-its-scope', 1);
        Nil
    }

    # Whether the code was stubbed at BEGIN time, as code in the tree is.
    method IMPL-STUBBED() { $!cuid }

    method IMPL-CLOSURE-QAST(
      RakuAST::IMPL::QASTContext  $context,
                            Bool :$regex,
                            Bool :$callers
    ) {
        my $carrier := self.IMPL-CODE-CARRIER;
        if nqp::eqaddr($carrier, self) {
            my $code-obj := self.meta-object;
            $context.ensure-sc($code-obj);
            self.IMPL-QAST-BLOCK($context, :blocktype<declaration_static>);

            my $clone := QAST::Op.new(:op<callmethod>, :name<clone>,
              QAST::WVal.new(:value($code-obj)).annotate_self(
                'past_block', $!qast-block
              ).annotate_self('code_object', $code-obj)
            );

            self.IMPL-TWEAK-REGEX-CLONE($context, $clone) if $regex;

            my $closure := QAST::Op.new(
              :op($callers ?? 'p6capturelexwhere' !! 'p6capturelex'),
              $clone
            );
            if $!dynamically-compiled && !$context.is-precompilation-mode {
                my $stmts := QAST::Stmts.new(
                  self.IMPL-DYNAMIC-DO-REBIND-QAST($context)
                );

                # A block clone copies its NEXT, LAST, QUIT and CLOSE
                # phasers, so those bind here. The block's own declarations
                # run after the clone has taken its copy.
                if nqp::istype(self, RakuAST::ScopePhaser) {
                    my $phaser-binds := self.IMPL-PHASER-DO-REBINDS(
                      $context, :captured
                    );
                    $stmts.push($phaser-binds) if $phaser-binds.elems;
                }
                $stmts.push($closure);
                $stmts
            }
            else {
                $closure
            }
        }
        else {
            $carrier.IMPL-CLOSURE-QAST($context, :$regex, :$callers)
        }
    }

    # A dynamic compilation binds the do it produced, whose outer is a
    # snapshot of the compile-time scope. A unit run as a script emits the
    # same block again, and a closure captured at BEGIN time keeps running
    # the dynamic frame, so both compilations stay live at runtime. Each
    # site that clones the code object first binds its do to the block of
    # the compilation that is running, so the clone captures that frame.
    # A clone registered before the dynamic compilation never captured a
    # frame, so it gets a fresh do from that block as well. A precompiled
    # unit needs none of this: loading it binds every do to its own
    # frames.
    method IMPL-DYNAMIC-DO-REBIND-QAST(RakuAST::IMPL::QASTContext $context) {
        my $code-obj := self.meta-object;
        if (my $block := $!qast-block) {
            my $stmts := QAST::Stmts.new(
              QAST::Op.new(:op<bindattr>,
                QAST::WVal.new(:value($code-obj)),
                QAST::WVal.new(:value(Code)),
                QAST::SVal.new(:value('$!do')),
                QAST::BVal.new(:value($block))
              )
            );

            if (my $clones :=
              nqp::atkey($context.sub-id-to-cloned-code-objects,$!cuid)
            ) {
                for $clones -> $clone {
                    $context.ensure-sc($clone);
                    my str $name := $stmts.unique('dynamic_do');
                    $stmts.push(QAST::Stmt.new(
                      QAST::Op.new(:op<bind>,
                        QAST::Var.new(:$name, :scope<local>, :decl<var>),
                        QAST::Op.new(:op<clone>, QAST::BVal.new(:value($block)))
                      ),
                      # The fresh do takes its code object before the clone
                      # binds it, so a call racing this rebind never runs a
                      # do that answers for the original.
                      QAST::Op.new(:op<setcodeobj>,
                        QAST::Var.new(:$name, :scope<local>),
                        QAST::WVal.new(:value($clone))
                      ),
                      QAST::Op.new(:op<bindattr>,
                        QAST::WVal.new(:value($clone)),
                        QAST::WVal.new(:value(Code)),
                        QAST::SVal.new(:value('$!do')),
                        QAST::Var.new(:$name, :scope<local>)
                      )
                    ));
                }
            }
            $stmts
        }
        else {
            nqp::die('IMPL-DYNAMIC-DO-REBIND-QAST needs QAST block formed')
        }
    }

    method IMPL-QAST-BLOCK(
      RakuAST::IMPL::QASTContext  $context,
                             str :$blocktype,
             RakuAST::Expression :$expression
    ) {
        my $carrier := self.IMPL-CODE-CARRIER;

        if nqp::eqaddr($carrier, self) {
            self.IMPL-FINISH-CODE-OBJECT($context, :$blocktype, :$expression)
              unless $!qast-block;
            self.IMPL-MAYBE-REBUILD-BEGIN-TIME-CACHED-BLOCK($context);
            $!qast-block
        }
        else {
            $carrier.IMPL-QAST-BLOCK($context, :$blocktype, :$expression)
        }
    }

    # Whether the unit's optimize phase will run, read from the compile
    # options the way the compiler's optimize stage reads them, so code
    # compiled ahead of the unit is optimized only when the unit is.
    method IMPL-UNIT-OPTIMIZES() {
        (my $compiling := nqp::getlexdyn('%*COMPILING'))
          && nqp::ishash(my $options := nqp::atkey($compiling,'%?OPTIONS'))
          && (my $optimize := nqp::atkey($options,'optimize'))
          ?? nqp::not_i($optimize eq 'off' || $optimize eq '0')
          !! 1
    }

    # Form the block of a code object the unit's optimize phase has not
    # reached, with the optimize walk and the lowering run over it first,
    # since the unit's emission reuses the cached block as it is.
    method IMPL-QAST-BLOCK-AHEAD-OF-UNIT(
               RakuAST::Resolver  $resolver,
      RakuAST::IMPL::QASTContext  $context,
                             str :$blocktype,
             RakuAST::Expression :$expression
    ) {
        unless $!qast-block || !self.IMPL-UNIT-OPTIMIZES {

            # A thunk holds no children, so the walk over one starts
            # from the expression it wraps.
            my $node := nqp::isconcrete($expression) ?? $expression !! self;
            self.IMPL-OPTIMIZE-AHEAD-OF-UNIT($resolver, $context, :$node);
            RakuAST::IMPL::VarLowering.analyze-routine($node, $resolver);

            # XXX running this for the side-effects???
            self.IMPL-QAST-BLOCK($context, :$blocktype, :$expression);

            # The unit's walk settles the marks again with every
            # declaration of the scope in view, and its emission re-forms
            # a cached block that takes the re-formation.
            if self.IMPL-REBUILD-ELIGIBLE && !$!begin-time-cached {
                nqp::bindattr_i(self,RakuAST::Code,'$!begin-time-cached',1);
                nqp::bindattr_s(self,RakuAST::Code,'$!begin-cache-blocktype',
                  $blocktype
                );
                nqp::bindattr(self,RakuAST::Code,'$!begin-cache-expression',
                  $expression
                );
            }
        }
        self.IMPL-QAST-BLOCK($context, :$blocktype, :$expression)
    }

    # Whether the QAST block has been formed.
    method IMPL-HAS-QAST-BLOCK() { nqp::isconcrete($!qast-block) }

    method IMPL-DYNAMICALLY-COMPILED() { $!dynamically-compiled }

    # Which code nodes take the re-formation.
    method IMPL-REBUILD-ELIGIBLE() { 0 }

    method IMPL-BEGIN-TIME-CACHED() { $!begin-time-cached }

    # The unit re-forms the block between its optimize walk and its emission.
    # A dynamic compilation re-forms a stand-in in code it does not compile
    # on its own, and leaves the cache marked for the unit.
    method IMPL-MAYBE-REBUILD-BEGIN-TIME-CACHED-BLOCK(
      RakuAST::IMPL::QASTContext $context
    ) {
        if $!begin-time-cached && self.IMPL-REBUILD-ELIGIBLE {
            if !nqp::getlexdyn('$*IMPL-COMPILE-DYNAMICALLY') {
                self.IMPL-REBUILD-BEGIN-TIME-CACHED-BLOCK($context)
                  if $context.optimize-performed
                  || $!begin-cache-form-again;
            }
            elsif $!begin-cache-form-again
              && !nqp::eqaddr(nqp::getlexdyn('$*IMPL-DYNAMIC-ROOT'), self) {
                my $compilation := nqp::getlexdyn('$*IMPL-DYNAMIC-COMPILATION');
                my int $again := 1;
                unless nqp::eqaddr($!begin-cache-formed-in, $compilation) {
                    nqp::bindattr(self,RakuAST::Code,'$!begin-cache-formed-in',
                      $compilation
                    );
                    {
                        my $*IMPL-FORM-AGAIN := 0;
                        self.IMPL-REBUILD-BEGIN-TIME-CACHED-BLOCK($context);
                        $again := $*IMPL-FORM-AGAIN;
                    }
                    nqp::bindattr_i(self,RakuAST::Code,'$!begin-time-cached',1);
                    nqp::bindattr_i(self, RakuAST::Code,
                      '$!begin-cache-form-again',$again
                    );
                }
                $*IMPL-FORM-AGAIN := 1
                  if $again && nqp::getlexdyn('$*IMPL-FORM-AGAIN');
            }
        }
        Nil
    }

    method IMPL-FINISH-CODE-OBJECT(
      RakuAST::IMPL::QASTContext  $context,
                             str :$blocktype,
             RakuAST::Expression :$expression
    ) {
        my $*IMPL-FORM-AGAIN := 0;
        my $block := self.IMPL-QAST-FORM-BLOCK(
          $context, :$blocktype, :$expression
        );
        self.IMPL-LINK-META-OBJECT($context, $block);
        nqp::bindattr(self,RakuAST::Code,'$!qast-block',$block);
        if nqp::getlexdyn('$*IMPL-COMPILE-DYNAMICALLY') {
            nqp::bindattr_i(self,RakuAST::Code,'$!begin-time-cached',     1);
            nqp::bindattr_i(self,RakuAST::Code,'$!dynamically-compiled',  1);

            nqp::bindattr_i(self,RakuAST::Code,'$!begin-cache-form-again',1)
              if $*IMPL-FORM-AGAIN;

            nqp::bindattr(self,RakuAST::Code,'$!begin-cache-formed-in',
              nqp::getlexdyn('$*IMPL-DYNAMIC-COMPILATION')
            );
            if self.IMPL-REBUILD-ELIGIBLE {
                nqp::bindattr_s(self,RakuAST::Code,'$!begin-cache-blocktype',
                  $blocktype
                );
                nqp::bindattr(self,RakuAST::Code,'$!begin-cache-expression',
                  $expression
                );
            }
        }
    }

    # Re-form the cached QAST block from the AST once the optimize walk
    # has set its marks, grafting the result into the same QAST::Block
    # object. The graft keeps the object every registration holds: the
    # code ref block list, the compstuff fixups, and the cuid all keep
    # resolving to the block the unit emits.
    # A context serialized by the early compilation rebinds its lexicals
    # by name into this frame at load, so the unused implicits keep
    # their names as bare slots during this emission.
    method IMPL-REBUILD-BEGIN-TIME-CACHED-BLOCK(
      RakuAST::IMPL::QASTContext $context
    ) {
        nqp::bindattr_i(self,RakuAST::Code,'$!begin-time-cached',0);

        my $block := $!qast-block;
        self.signature.IMPL-RESET-SIGNATURE-PARAMS()
          if nqp::can(self,'signature')
          && nqp::isconcrete(self.signature);

        self.placeholder-signature.IMPL-RESET-SIGNATURE-PARAMS()
          if nqp::can(self,'placeholder-signature')
          && nqp::isconcrete(self.placeholder-signature);

        my $*EMIT-BEGIN-SHAPE := 1;
        my $formed := self.IMPL-QAST-FORM-BLOCK($context,
          :blocktype($!begin-cache-blocktype),
          :expression($!begin-cache-expression)
        );
        $block.set_children($formed.list);
        $block.arity($formed.arity);
        $block.custom_args($formed.custom_args);
        $block.has_exit_handler($formed.has_exit_handler);

        nqp::bindattr($block,QAST::Block,'%!symbol',
          nqp::getattr($formed, QAST::Block,'%!symbol')
        );
        nqp::bindattr($block,QAST::Block,'%!local_debug_map',
          nqp::getattr($formed,QAST::Block,'%!local_debug_map')
        );

        if nqp::ishash(
          my %ann := nqp::getattr($formed,QAST::Node,'%!annotations')
        ) {
            for %ann {
                $block.annotate(nqp::iterkey_s($_), nqp::iterval($_));
            }
        }
        self.IMPL-ON-BLOCK-REBUILT($block);
        Nil
    }

    # What a node does to its re-formed block.
    method IMPL-ON-BLOCK-REBUILT(Mu $block) { }

    # The block compiled when the code is compiled on its own, given the block
    # another compilation formed for it.
    method IMPL-BLOCK-COMPILED-ALONE(
      RakuAST::IMPL::QASTContext $context,
                              Mu $block
    ) {
        $block
    }

    method IMPL-STUB-CODE(
              RakuAST::Resolver $resolver,
     RakuAST::IMPL::QASTContext $context
    ) {
        my $code-obj := self.meta-object;
        my str $cuid := QAST::Block.next-cuid;
        nqp::bindattr_s(self,RakuAST::Code,'$!cuid',$cuid);

        # Stash it under the QAST block unique ID.
        nqp::bindkey($context.sub-id-to-code-object,$cuid,$code-obj);

        $context.record-parse-time-resolver($cuid, $resolver.clone);

        my $precomp;
        my $compiler-thunk := {
            my $*IMPL-COMPILE-DYNAMICALLY := 1;
            my $*IMPL-DYNAMIC-COMPILATION := nqp::list;
            my $*IMPL-DYNAMIC-ROOT        := self;

            my int $formed-before := self.IMPL-HAS-QAST-BLOCK;
            my $block := self.IMPL-QAST-BLOCK-AHEAD-OF-UNIT(
              $resolver, $context, :blocktype<declaration_static>
            );
            $block := self.IMPL-BLOCK-COMPILED-ALONE($context, $block)
              if $formed-before;
            $precomp := self.IMPL-COMPILE-DYNAMICALLY(
              $resolver, $context, $block
            );
        };

        my $stub := nqp::freshcoderef(sub (*@pos, *%named) {
            my $code-obj := nqp::getcodeobj(nqp::curcode);
            $compiler-thunk() unless $precomp;

            unless nqp::isnull($code-obj) {
                my $result := $code-obj(|@pos, |%named);

                # This stub is NQP code, so a native return arrives boxed
                # into NQP's bootstrap types, not the Raku ones.
                my $signature := nqp::getattr($code-obj,Code,'$!signature');
                my $returns := nqp::isconcrete($signature)
                  ?? nqp::ifnull(
                       nqp::getattr($signature,Signature,'$!returns'),
                       Mu
                     )
                  !! Mu;

                return nqp::objprimspec($returns)
                  ?? nqp::hllizefor($result,'Raku')
                  !! $result;
            }
        });

        nqp::bindattr($code-obj,Code,'$!do',$stub);
        nqp::markcodestatic($stub);
        nqp::markcodestub($stub);
        nqp::setcodeobj($stub,$code-obj);

        # Create the compiler stuff array and stick it in the code object.
        # Also add cleanup task to remove it again later.
        nqp::bindattr($code-obj,Code,'@!compstuff',nqp::list(
          nqp::null,
          $compiler-thunk, # Used by multi-dispatcher to force compilation
          sub ($orig, $clone) {
              my $do := nqp::getattr($clone, Code, '$!do');
              nqp::markcodestub($do);
              $context.add-cleanup-task(sub () {
                  nqp::bindattr($clone,Code,'@!compstuff',nqp::null);
              });
              $context.add-clone-for-cuid($clone, $cuid);
          }
        ));

        $context.add-cleanup-task(sub () {
            nqp::bindattr($code-obj,Code,'@!compstuff',nqp::null);
        });
        $context.register-stubbed-code-object($code-obj);

        $stub
    }

    method IMPL-LINK-META-OBJECT(
      RakuAST::IMPL::QASTContext $context,
                              Mu $block
    ) {
        # Obtain the meta-object and connect it to the code block.
        my $code-obj := self.meta-object;
        $context.ensure-sc($code-obj);

        # Associate QAST block with code object, which will ensure it is
        # fixed up as needed.
        $block.code_object($code-obj);

        # @!compstuff is null on a re-compile of a shared AST: the
        # previous compile's cleanup nulled it and $!begin-performed
        # keeps IMPL-STUB-CODE from re-running.
        my @compstuff := nqp::ifnull(
          nqp::getattr($code-obj,Code,'@!compstuff'),
          nqp::bindattr($code-obj,Code,'@!compstuff',nqp::list)
        );

        my str $cuid := $!cuid;
        $block.set-cuid($cuid);

        # A code object stubbed during another compilation (a tree from
        # Str.AST handed to EVAL, for example) is unknown to this context,
        # so IMPL-FIXUP-COMPILED-CODEREFS would never bind its freshly
        # compiled code ref. Register it here so the fixup finds it.
        my %cuid-to-code-object := $context.sub-id-to-code-object();
        nqp::bindkey(%cuid-to-code-object,$cuid,$code-obj)
          unless nqp::existskey(%cuid-to-code-object,$cuid);

        # The stubbing context schedules the cleanup that nulls @!compstuff.
        # When another compilation links the code object, that task lives on
        # a context that never finalizes (Str.AST abandons its parse context)
        # or already ran, so this compilation must null the compiler state
        # itself or the compiler thunk leaks into the serialized graph.
        unless $context.has-stubbed-code-object($code-obj) {
            $context.add-cleanup-task(sub () {
                nqp::bindattr($code-obj,Code,'@!compstuff',nqp::null);
            });
        }

        my $fixups := QAST::Stmts.new;
        # We need to do a fixup of the code block for the non-precompiled case.
        unless $context.is-precompilation-mode {
            $fixups.push(
              QAST::Op.new(:op<bindattr>,
                QAST::WVal.new(:value($code-obj)),
                QAST::WVal.new(:value(Code)),
                QAST::SVal.new(:value('$!do')),
                QAST::BVal.new(:value($block))
              )
            );

            my $push-clone-fixup := sub ($clone) {
                my str $name := $fixups.unique('tmp_block_fixup');
                $fixups.push(
                  QAST::Stmt.new(
                    QAST::Op.new(:op<bind>,
                      QAST::Var.new(:$name, :scope<local>, :decl<var>),
                      QAST::Op.new(:op<clone>, QAST::BVal.new(:value($block)))
                    ),
                    QAST::Op.new(:op<bind>,
                      QAST::Var.new(:name('$!do'), :scope<attribute>,
                        QAST::WVal.new(:value($clone)),
                        QAST::WVal.new(:value(Code))
                      ),
                      QAST::Var.new(:$name, :scope<local>),
                    ),
                    QAST::Op.new(:op<setcodeobj>,
                      QAST::Var.new(:$name, :scope<local>),
                      QAST::WVal.new(:value($clone))
                    )
                  )
                );
            };
            nqp::bindpos(@compstuff,2,sub ($orig, $clone) {
                $context.ensure-sc($clone);
                $context.add-cleanup-task(sub () {
                    nqp::bindattr($clone, Code, '@!compstuff', nqp::null());
                });
                $context.add-clone-for-cuid($clone, $cuid);
                $push-clone-fixup($clone);
            });

            # A clone made before this point, by BEGIN-time code such as
            # `.wrap` cloning the routine it wraps, was registered by the
            # stub-time callback, which has no code block to build a fixup
            # from. Give each one the same load-time replacement of its
            # compile-time do, so it closes over the runtime frames.
            my %clones := $context.sub-id-to-cloned-code-objects;
            if nqp::existskey(%clones,$cuid) {
                for nqp::atkey(%clones,$cuid) -> $clone {
                    $context.ensure-sc($clone);
                    $push-clone-fixup($clone);
                }
            }
            nqp::bindpos(@compstuff,3,$fixups);
        }

        nqp::bindpos(@compstuff,0,$block);

        $context.add-code-ref(nqp::getattr($code-obj,Code,'$!do'),$block);
        $context.add-fixup-task(-> { $fixups });
        $context.mark-code-object-finalized($code-obj);
    }

    method IMPL-FIXUP-DYNAMICALLY-COMPILED-BLOCK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context,
                              Mu $block
    ) {
        # Parse-time resolver if still cached; else call-site resolver.
        my $parse-time-resolver :=
          $context.parse-time-resolver($!cuid) || $resolver;
        my $visit-children;

        my @blocks;
        my $current-block;
        my $visit-block := sub ($block) {
            nqp::push(@blocks,$current-block := nqp::hash);
            $visit-children($block);
            nqp::pop(@blocks);
            $current-block := nqp::elems(@blocks)
              ?? nqp::atpos(@blocks,nqp::elems(@blocks) - 1)
              !! NQPMu;
        }

        # Return 1 if declared in compunit, 0 if not.  Uses local cache
        my %seen;
        my sub declared-in-cu(str $name) {
            my int $i := -1;
            my int $n := nqp::elems(@blocks);
            nqp::until(
              nqp::iseq_i(++$i,$n)
                || nqp::existskey(nqp::atpos(@blocks,$i),$name),
              nqp::null
            );
            nqp::islt_i($i,$n)                # was found?
              && nqp::bindkey(%seen,$name,1)  # set in cache, return flag
        }

        # Logic for visiting a given variable
        my $visit-var := sub ($var) {
            my constant SCOPES := nqp::hash(
              'attribute',    0,
              'attributeref', 0,
              'positional',   0,
              'associative',  0
            );
            my constant SPECIALS := nqp::hash(
              '$_', 0, '$/', 0, '$!', 0, '$¢', 0
            );

            my str $scope := $var.scope;
            $visit-children($var) if nqp::existskey(SCOPES,$scope);

            my str $decl := $var.decl;
            my str $name := $var.name;

            my sub add-name-as-static($value) {
                $context.ensure-sc($value);
                nqp::bindkey(%seen,$name,1);
                nqp::atpos($block,0).push(
                  QAST::Var.new(:$name, :scope<lexical>, :decl<static>, :$value)
                );
            }

            my sub declare-name-as-lexical-var() {
                nqp::bindkey(%seen,$name,1);
                nqp::atpos($block,0).push(
                  QAST::Var.new(:$name, :scope<lexical>, :decl<var>)
                );
            }

            if $decl {
                $current-block{$name} := $var;
                if $decl eq 'param' {
                    $visit-children($var);
                    my $default := $var.default;
                    $visit-children(QAST::Stmts.new($default)) if $default;
                }
            }
            else {
                if ($scope eq 'lexical' || $scope eq 'lexicalref')
                  && nqp::not_i(declared-in-cu($name))
                  && nqp::not_i(nqp::existskey(%seen,$name)) {
                    my $value := $var.ann('compile-time-value');
                    if nqp::not_i(nqp::eqaddr($value,NQPMu)) {
                        nqp::bindkey(%seen,$name,1);
                        nqp::atpos($block,0).push(
                          QAST::Var.new(:$name, :scope<lexical>, :decl<static>,
                            :$value
                          )
                        );
                    }

                    # The specials $_, $/, $! and $¢ live in a frame of the
                    # calling code, but the declaration they resolve to
                    # produces a fresh container as its compile-time value.
                    # Skipping them keeps their references late-bound, so
                    # the runtime lookup reaches the caller's container.
                    elsif nqp::not_i(nqp::existskey(SPECIALS,$name)) {
                        my $lexical := $parse-time-resolver.resolve-lexical($name);
                        my $of := $lexical && nqp::istype(
                          $lexical,RakuAST::VarDeclaration::Simple
                        ) ?? $lexical.IMPL-OF-TYPE
                          !! Mu;
                        my int $primspec := nqp::objprimspec($of);

                        # A native scalar has no container to share, and a
                        # native slot cannot hold a static value for runtime
                        # frames to copy. Declare a fresh slot of the same
                        # native type. A write to it stays local to this
                        # compiled code.
                        if $lexical && $primspec && $lexical.sigil eq '$' {
                            $context.ensure-sc($of);
                            nqp::bindkey(%seen,$name,1);
                            my $slot := QAST::Var.new(
                              :$name, :scope<lexical>, :decl<var>, :returns($of)
                            );
                            # An int or num slot starts out as 0, but a str
                            # slot starts out as a VM-level null string, so
                            # bind its empty-string default explicitly.
                            nqp::atpos($block,0).push($primspec == 3
                              ?? QAST::Op.new(:op<bind>, $slot, QAST::SVal.new)
                              !! $slot
                            );
                        }

                        # Any other by-reference use stays late-bound for
                        # the runtime lookup to satisfy.
                        elsif $scope eq 'lexicalref' {
                        }

                        elsif $lexical
                          && nqp::not_i(nqp::istype(
                               $lexical,RakuAST::Declaration::External
                             ))
                          && nqp::not_i(nqp::istype(
                               $lexical,RakuAST::CompileTimeValue
                             ))
                          && nqp::not_i(nqp::eqat($name,'!__REGEX_CAPTURE_',0))

                          # A dynamic variable (a `*` twigil) resolves by a
                          # runtime stack-walk, not from a lexical container, so
                          # leave it to the handling below.
                          && nqp::not_i(nqp::eqat($name,'*',1)) {

                            # A declared but non-constant lexical in an active
                            # scope (for example a sigilless `my \x` or a `my
                            # $x`), unbound at this BEGIN point. Reproduce the
                            # value it holds there, as the legacy frontend does
                            # by referring to it in place.
                            if nqp::index('$@%&',nqp::substr($name,0,1)) >= 0 {

                                # A sigil'd variable has a container. When the
                                # declaration can produce it, bind that very
                                # container here: the declaration's frame need
                                # not exist at BEGIN time (a routine's, for a
                                # trait argument like `is memoized(my %h)`),
                                # and runtime frames start from a copy of it,
                                # so a BEGIN-time write is visible at runtime.
                                # An anonymous declaration has no name for
                                # other code to share the container through,
                                # so it, and anything else without a producible
                                # container, stays late-bound for the runtime
                                # lookup to satisfy.
                                if nqp::istype(
                                     $lexical,RakuAST::VarDeclaration::Simple
                                   )
                                  && nqp::not_i(nqp::istype(
                                       $lexical,
                                       RakuAST::VarDeclaration::Anonymous
                                     ))
                                  && nqp::not_i(nqp::objprimspec(
                                        my $value := $lexical.meta-object
                                     )) {
                                    add-name-as-static($value);
                                }
                            }
                            else {
                                # A sigilless binding has no container, so a
                                # late-bound lookup would yield a raw VMNull. Its
                                # unbound value is Mu, so inline that.
                                my $mu := $parse-time-resolver.resolve-lexical-constant('Mu');
                                add-name-as-static(
                                  $mu ?? $mu.compile-time-value !! Mu
                                );
                            }
                        }
                        else {
                            my $decl := $parse-time-resolver.resolve-lexical-constant($name);
                            if $decl {
                                # Ensure any required lookups are resolved
                                $decl.to-begin-time($resolver, $context);

                                add-name-as-static($decl.compile-time-value);
                            }

                            elsif nqp::eqat($name,'__enter_phaser_result_',0) {
                                # The block whose ENTER phaser it holds
                                # the result of declares it, which the
                                # runtime lookup reaches.
                            }

                            elsif nqp::eqat($name,'!__REGEX_CAPTURE_',0) {
                                # A regex capture lexical is bound and
                                # used within this compiled unit, but its
                                # declaration lives in an enclosing scope
                                # outside the unit. Declare it here, as
                                # that scope otherwise would.
                                declare-name-as-lexical-var;
                            }

                            elsif nqp::eqat($name,'!HEADER_VALUE_',0) {
                                # The body of a package binds this on entry,
                                # which BEGIN time precedes, so it stays
                                # unbound and the lookup falls back to the
                                # value it resolved to.
                                declare-name-as-lexical-var;
                            }

                            elsif RakuAST::Package.IMPL-IS-META-NAME($name) {
                                # Nothing in scope declares this meta-object
                                # name, as when the header of a package looks
                                # past its own, so it is Mu here and check
                                # time reports it.
                                my $mu := $parse-time-resolver.resolve-lexical-constant('Mu');
                                add-name-as-static(
                                  $mu ?? $mu.compile-time-value !! Mu
                                );
                            }
                            else {
                                nqp::die("Could not find a compile-time-value for lexical $name");
                            }
                        }
                    }
                }
            }
            $var
        }

        # A flattened body block lands in the frame as a statement list
        # rather than a block of its own, and a run may skip it.
        my int $flattened;

        # A native return Want holds a call and a clone of it that repeats
        # across its alternatives, and both share the argument subtrees. A
        # shared node is fixed up once and its result reused. Walking each
        # occurrence would take time exponential in the call nesting depth.
        # An entry holds its original node, since the walk drops originals
        # it replaces and a dead node's object id can go to a new node.
        my %fixed;
        $visit-children := sub ($node) {
            my int $i := -1;
            my int $n := nqp::elems($node);
            while nqp::islt_i(++$i,$n) {
                my $visit := nqp::atpos($node,$i);
                my str $key;
                my $entry;

                if nqp::istype($visit,QAST::Node) {
                    $key   := nqp::objectid($visit);
                    $entry := nqp::atkey(%fixed,$key);
                    if nqp::not_i(nqp::isnull($entry))
                      && nqp::eqaddr(nqp::atpos($entry,0),$visit) {
                        nqp::bindpos($node,$i,nqp::atpos($entry,1));
                        next;
                    }

                    $entry := nqp::list($visit);
                    $visit := $visit.shallow_clone;
                    nqp::bindpos($node,$i,$visit);
                }

                if nqp::istype($visit,QAST::Op) {
                    my constant OPS := nqp::hash(
                      'call',        0,
                      'callstatic',  0,
                      'chain',       0,
                      'chainstatic', 0
                    );

                    if nqp::existskey(OPS,$visit.op)
                      && (my str $name := $visit.name)
                      && nqp::not_i(declared-in-cu($name)) {
                        my $routine :=
                          $parse-time-resolver.resolve-lexical-constant($name);

                        if $routine {
                            my $value := $routine.compile-time-value;
                            $context.ensure-sc($value);
                            $visit.name(nqp::null);
                            $visit.unshift(QAST::WVal.new(:$value));
                        }
                        elsif nqp::elems(@blocks) == 2 && !$flattened {
                            # we're in top level block (excluding wrapper)
                            # and not in a flattened body, so routines would
                            # definitely get called.  Can't do so if we
                            # couldn't find it.
                            my %unk := nqp::hash(
                              $name,
                              [self.origin ?? self.origin.as-match.line !! -1]
                            );
                            $resolver.build-exception('X::Undeclared::Symbols',
                              :unk_routines(nqp::hllizefor(%unk,'Raku'))
                            ).throw
                        }
                        # else leave in runtime lookup for post-declared subs
                    }
                    $visit-children($visit)
                }

                elsif nqp::istype($visit,QAST::Block) {
                    $visit-block($visit);
                }

                elsif nqp::istype($visit,QAST::Stmt)
                  || nqp::istype($visit,QAST::Stmts)
                  || nqp::istype($visit,QAST::ParamTypeCheck) {

                    if $visit.ann('flattened-body') {
                        ++$flattened;
                        $visit-children($visit);
                        --$flattened
                    }
                    else {
                        $visit-children($visit);
                    }
                }

                elsif nqp::istype($visit,QAST::Var) {
                    nqp::bindpos($node,$i,$visit-var($visit));
                }

                elsif nqp::istype($visit,QAST::Want)
                  || nqp::istype($visit,QAST::Regex)
                  || nqp::istype($visit, QAST::NodeList) {
                    $visit-children($visit);
                }

                if $key {
                    nqp::push($entry,nqp::atpos($node,$i));
                    nqp::bindkey(%fixed,$key,$entry);
                }
            }
        }

        $visit-block($block);
    }

    # The optimize walk over a code object compiled ahead of the unit's
    # optimize phase, or over the node given in its place, with the code
    # object's parse-time resolver so names resolve in its declaring scope.
    method IMPL-OPTIMIZE-AHEAD-OF-UNIT(
               RakuAST::Resolver  $resolver,
      RakuAST::IMPL::QASTContext  $context,
                   RakuAST::Node :$node
    ) {
        my $walked := nqp::isconcrete($node) ?? $node !! self;
        my $walk-resolver := $context.parse-time-resolver($!cuid) || $resolver;

        # The check phase settles sink states only after this compilation,
        # and the walk and the lowering read them.
        $walked.IMPL-CALCULATE-SINK();
        my $*NO-CT-DISPATCH :=
          nqp::existskey(nqp::getenvhash,'RAKUDO_NO_CT_DISPATCH');
        my int $enclosing-ahead      := $walk-resolver.IMPL-AHEAD-OF-UNIT-WALK;
        my int $enclosing-structural := $walk-resolver.IMPL-STRUCTURAL-WALK;
        my int $scope-depth          := $walk-resolver.IMPL-SCOPE-DEPTH;
        my int $package-depth        := $walk-resolver.IMPL-PACKAGE-DEPTH;

        $walk-resolver.IMPL-SET-AHEAD-OF-UNIT-WALK(
          1, nqp::istrue(nqp::getlexdyn('$*COMPILING_CORE_SETTING'))
        );

        # The resolver outlives this walk, so its stacks and flags go back
        # to what they were, whether the walk returns or throws.
        {
            CATCH {
                $walk-resolver.IMPL-UNWIND-SCOPES($scope-depth);
                $walk-resolver.IMPL-UNWIND-PACKAGES($package-depth);
                $walk-resolver.IMPL-SET-AHEAD-OF-UNIT-WALK(
                  $enclosing-ahead, $enclosing-structural
                );
                nqp::rethrow($_);
            }
            $walked.IMPL-OPTIMIZE($walk-resolver);

            # The walk offers each child to the marks, so an expression
            # walked as the top node takes its own marks here.
            $walked.IMPL-OPTIMIZE-EXPRESSION($walk-resolver, $walked)
              if nqp::isconcrete($node);
        }
        $walk-resolver.IMPL-SET-AHEAD-OF-UNIT-WALK(
          $enclosing-ahead, $enclosing-structural
        );
        Nil
    }

    method IMPL-COMPILE-DYNAMICALLY(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context,
                              Mu $block
    ) {
        nqp::bindattr_i(self,RakuAST::Code,'$!dynamically-compiled',1);

        my $wrapper := QAST::Block.new(QAST::Stmts.new, nqp::clone($block));
        my $first   := nqp::atpos($wrapper,0);
        $wrapper.annotate('DYN_COMP_WRAPPER', 1);

        # Parse-time resolver if still cached; else call-site resolver.
        my $parse-time-resolver :=
          $context.parse-time-resolver($!cuid) || $resolver;
        my $package := $parse-time-resolver.current-package;
        $context.ensure-sc($package);

        my $comp-unit := $resolver.find-attach-target("compunit");
        # When $comp-unit.is-eval, all required declarations will be
        # included in QAST when ForeignCode::EVAL calls
        # RakuAST::CompUnit::IMPL-TO-QAST-COMP-UNIT.
        # Other forms of dynamic compilation (CHECK, most notably) need
        # to manually add the $comp-unit's implicit declarations to the
        # QAST pre-amble. This is in order for CHECK-time lexical lookups
        # into UNIT::<*> to resolve even as the $comp-unit is still in the
        # process of compiling.

        if !$comp-unit.is-eval
          && (my @decls := $comp-unit.PRODUCE-IMPLICIT-DECLARATIONS) {
            for @decls {
                if nqp::istype($_,RakuAST::VarDeclaration::Implicit) {
                    # CompUnit's generated $?PACKAGE points to the
                    # generated GLOBAL, so we update it here.  (Otherwise
                    # all sorts of subtle side effects occur with eg
                    # `use experimental :pack`)
                    $_.set-value($package) if $_.lexical-name eq '$?PACKAGE';
                    $first.push($_.IMPL-QAST-DECL($context))
                }
            }
        }
        else {
            $first.push(
              RakuAST::VarDeclaration::Implicit::Special.new(
                :name('$_')
              ).IMPL-QAST-DECL($context)
            );
            $first.push(
              RakuAST::VarDeclaration::Implicit::Special.new(
                :name('$/')
              ).IMPL-QAST-DECL($context)
            );
            $first.push(
              QAST::Var.new(:name('$?PACKAGE'), :scope<lexical>, :decl<static>,
                :value($package)
              )
            );

            # An EVAL run here exports into the EXPORT package of the unit,
            # unless the code sees an EXPORT declared by the user, which an
            # enclosing unit's implicit one holds once a package reuses it.
            my $export  := $resolver.export-package;
            my $visible := $resolver.resolve-lexical-in-scopes('EXPORT');
            unless nqp::eqaddr($export, Mu)
              || nqp::isconcrete($visible)
              && (!nqp::istype(
                     $visible, RakuAST::VarDeclaration::Implicit::Constant
                   ) || !nqp::eqaddr(
                           $visible.compile-time-value,
                           $resolver.enclosing-export-package
                         )
                 ) {
                $context.ensure-sc($export);
                $first.push(
                  QAST::Var.new(:name<EXPORT>,
                    :scope<lexical>, :decl<static>, :value($export)
                  )
                );
            }
        }

        # Mark the frame as code of the unit being compiled, so a begin-time
        # indirect lookup can consult the compiler's resolver from it. The
        # marker is this compilation's identity token: foreign code run
        # during a begin-time effect has no frame carrying it, and a frame
        # from another compilation carries a different one.
        my $marker := $context.begin-time-marker;
        $context.ensure-sc($marker);
        $first.push(
          QAST::Var.new(:name<!BEGIN_TIME_MARKER>,
            :scope<lexical>, :decl<static>, :value($marker)
          )
        );

        # The variables go ahead of the code, as the fixup below resolves a name
        # the code uses only once the declaration of it has gone by.
        my $variables := QAST::Stmts.new;
        my $code := QAST::Stmts.new;
        for self.IMPL-EXTRA-BEGIN-TIME-DECLS($resolver, $context) {

            # A code node the compiled block takes a closure of, one a
            # scope outside this compilation declares, or what the frame
            # around declares.
            if nqp::istype($_,QAST::Node) {
                $variables.push($_);
            }
            elsif nqp::istype($_,RakuAST::VarDeclaration::Implicit::State)
              || nqp::istype($_,RakuAST::VarDeclaration::Simple) {
                $variables.push($_.IMPL-QAST-DECL($context));
            }
            elsif nqp::istype($_,RakuAST::Code)
              && (!nqp::istype($_,RakuAST::Declaration)
                    || $_.IMPL-DECLARED-BY-ITS-SCOPE
                 ) {
                $code.push($_.IMPL-QAST-DECL-CODE($context));
            }
            elsif nqp::istype($_,RakuAST::CompileTimeValue) {
                my $value := $_.compile-time-value;
                $context.ensure-sc($value);
                $variables.push(
                  QAST::Var.new(:name($_.lexical-name),
                    :scope<lexical>, :decl<static>, :$value
                  )
                );
            }
        }
        $first.push($variables);
        $first.push($code);

        self.IMPL-FIXUP-DYNAMICALLY-COMPILED-BLOCK(
          $resolver, $context, $wrapper
        );

        my $qast-compunit := QAST::CompUnit.new(
          $wrapper, :hll<Raku>, :sc($context.sc()), :compilation_mode(0)
        );
        my $comp     := $*HLL-COMPILER // nqp::getcomp("Raku");
        my $from     := $comp.qast-stage;
        my $precomp  := $comp.compile($qast-compunit, :$from, :compunit_ok(1));
        my $mainline := $comp.backend.compunit_mainline($precomp);

        # Wire the wrapper's outer to the resolver's setting so :name lookups
        # for setting symbols resolve instead of returning VMNull.  Anchored
        # on the setting (always reaches setting symbols) rather than the
        # dynamic caller (which may not, under nested AST EVAL).  Same trick
        # ForeignCode::EVAL uses for AST-form EVAL.
        my $outer-ctx := $resolver.setting;
        nqp::forceouterctx($mainline, $outer-ctx)
          unless nqp::isnull($outer-ctx);
        $mainline();

        # Fix up Code object associations (including nested blocks).
        # We un-stub any code objects for already-compiled inner blocks
        # to avoid wasting re-compiling them, and also to help make
        # parametric role outer chain work out. Also set up their static
        # lexpads, if they have any.
        my @coderefs := $comp.backend.compunit_coderefs($precomp);
        $context.IMPL-FIXUP-COMPILED-CODEREFS(
          @coderefs, $block.cuid, :drain-compstuff-fixups
        )
    }

    # Some things get cloned many times with an outer lexical scope that
    # we never enter. This makes sure we capture them as needed.

    # When code runs at BEGIN time, such as role bodies and BEGIN
    # blocks, we need to ensure we get lexical outers fixed up
    # properly when deserializing after pre-comp. To do this we
    # make a list of closures, which each point to the outer
    # context. These survive serialization and thus point at what
    # has to be fixed up.
    method IMPL-BEGIN-TIME-LEXICAL-FIXUP(
      RakuAST::IMPL::QASTContext $context,
                              Mu $block,
           RakuAST::LexicalFixup $lexical-fixup
    ) {
        my int $has_nested_blocks;
        my $todo := nqp::list($block);
        while $todo {
            my $stmts := nqp::shift($todo);
            for @($stmts) {
                if nqp::istype($_, QAST::Block) {
                    $has_nested_blocks := 1;
                    last;
                }
                nqp::push($todo,$_) if nqp::istype($_,QAST::Stmts);
            }
        }

        if $has_nested_blocks {

            # Parse-time resolver from the QASTContext side table; this path
            # runs at compile time and the caller doesn't have its own
            # resolver to fall back to.
            my $resolver            := $context.parse-time-resolver($!cuid);
            my $throwaway_block_ast := RakuAST::Block.new(:!implicit-topic);
            $throwaway_block_ast.set-implicit-topic(False);
            $throwaway_block_ast.set-no-implicit-match();
            $throwaway_block_ast.to-begin-time($resolver, $context);

            my $throwaway_block_qast := $throwaway_block_ast.IMPL-QAST-BLOCK(
              $context, :blocktype<declaration>
            );
            $throwaway_block_qast.name('!LEXICAL_FIXUP');
            $throwaway_block_qast.annotate('outer', $block);
            nqp::atpos($block,1).push($throwaway_block_qast);

            my $throwaway_block := $throwaway_block_ast.meta-object;
            $context.ensure-sc($throwaway_block);

            # Create a list and put it in the SC.
            my $fixup_list := RakuAST::IMPL::FixupList.new($context.sc-handle);
            $context.ensure-sc($fixup_list);

            # Set up capturing code.
            my $c_block_ast := RakuAST::Block.new(:!implicit-topic);
            $c_block_ast.set-no-implicit-match();
            $c_block_ast.to-begin-time($resolver, $context);
            my $c_block := $c_block_ast.IMPL-QAST-BLOCK(
              $context, :blocktype<declaration_static>
            );
            $c_block.name('!LEXICAL_FIXUP_CSCOPE');
            $context.ensure-sc($c_block);

            # Return a QAST node that we can push the dummy closure.
            my $fixup := QAST::Op.new(:op<callmethod>, :name<add_unresolved>,
              QAST::WVal.new(:value($fixup_list))
            );

            $fixup.push(
              QAST::Op.new(:op<p6capturelex>,
                QAST::Op.new(:op<callmethod>, :name<clone>,
                  QAST::WVal.new(:value($throwaway_block)).annotate_self(
                    'past_block',
                    $throwaway_block_qast
                  ).annotate_self('code_object', $throwaway_block)
                )
              )
            );
            nqp::atpos($block,1).push($fixup);

            $lexical-fixup.set-block($c_block_ast, $fixup_list);
            [$throwaway_block_qast, $fixup]
        }

        # no nested blocks
        else {
            []
        }
    }

    method IMPL-APPEND-SIGNATURE-RETURN(
      RakuAST::IMPL::QASTContext $context,
                              Mu $qast-stmts
    ) {
        my $signature := self.signature;
        $qast-stmts.push($signature.returns.IMPL-TO-QAST($context))
          if $signature && $signature.provides-return-value;
        $qast-stmts
    }
}

# Declares a role's body with the fixup that makes the frame of the scope
# declaring them the body's outer, whatever thunk the role is evaluated in.
class RakuAST::LexicalFixup
  is RakuAST::Node
  does RakuAST::Declaration
{
    has RakuAST::Block           $!block;
    has RakuAST::IMPL::FixupList $!fixup-list;
    has Mu                       $!role;

    method new(Mu $role) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::LexicalFixup,'$!block',RakuAST::Block);
        nqp::bindattr($obj,RakuAST::LexicalFixup,'$!fixup-list',LexicalFixup);
        nqp::bindattr($obj,RakuAST::LexicalFixup,'$!role',$role);
        $obj.replace-scope('my');
        $obj
    }

    method set-block(
                RakuAST::Block $block,
      RakuAST::IMPL::FixupList $fixup-list
    ) {
        nqp::bindattr(self,RakuAST::LexicalFixup,'$!block',$block);
        nqp::bindattr(self,RakuAST::LexicalFixup,'$!fixup-list',$fixup-list);
    }

    method IMPL-QAST-DECL(RakuAST::IMPL::QASTContext $context) {
        my $stmts := QAST::Stmts.new(
          $!role.IMPL-QAST-BODY($context, :blocktype<immediate>)
        );

        if (my $block := $!block) {
            $stmts.push($block.IMPL-QAST-DECL-CODE($context));
            $stmts.push(QAST::Op.new(:op<callmethod>, :name<resolve>,
              QAST::WVal.new(:value($!fixup-list)),
              QAST::Op.new(:op<takeclosure>,
                $block.IMPL-QAST-BLOCK(
                  $context, :blocktype<declaration_static>)
                ),
              )
            );
        }
        $stmts
    }

    method lexical-name() { '' }
}

# The base of all expression thunks, which produce a code object of some kind
# that wraps the thunk.
class RakuAST::ExpressionThunk
  is RakuAST::Node
  does RakuAST::Code
  does RakuAST::Meta
  does RakuAST::BeginTime
{
    has RakuAST::ExpressionThunk $.next;
    has RakuAST::Signature       $!signature;

    # A callback producing QAST (or Mu) to run at the start of the thunk body,
    # before the wrapped expression. A callback, not stored QAST, because its
    # content (a loop's NEXT phasers) is only known once the body compiles.
    has Mu $!prelude-producer;

    # The expression the block was formed around, for a compilation of
    # the thunk on its own.
    has RakuAST::Expression $!formed-expression;

    # Set on a thunk compiled on its own, as a constant's value is, with no
    # scope around it to declare the guards of its state initializers.
    has int $!compiled-alone;

    # Set when the thunk's user takes a value in the thunk's place, as a
    # thunky operator does with its operands.
    has int $!user-takes-value;

    # Set when the thunk evaluates to its expression's `.not`, as the
    # condition of an until loop does.
    has int $!negated;

    method new() { nqp::create(self) }

    method set-next(RakuAST::ExpressionThunk $next) {
        nqp::bindattr(self, RakuAST::ExpressionThunk, '$!next', $next);
        Nil
    }

    method needs-sink-call() { False }
    method thunk-kind() { self.HOW.name(self) }
    method thunk-details() { '' }
    method declare-topic() { False }

    method IMPL-SET-COMPILED-ALONE() {
        nqp::bindattr_i(self, RakuAST::ExpressionThunk, '$!compiled-alone', 1);
        Nil
    }

    method IMPL-COMPILED-ALONE() { $!compiled-alone }

    method IMPL-SET-USER-TAKES-VALUE() {
        nqp::bindattr_i(self,RakuAST::ExpressionThunk,'$!user-takes-value',1);
        Nil
    }

    method IMPL-USER-TAKES-VALUE() { $!user-takes-value }

    method IMPL-SET-NEGATED() {
        nqp::bindattr_i(self, RakuAST::ExpressionThunk, '$!negated', 1);
        Nil
    }

    # Whether the thunk declares the implicit state of a node of its
    # expression. A state guard, and a `once` outside a curry, which is code of
    # its own, belong to the frame around, unless a thunk is compiled alone.
    method IMPL-DECLARES-IMPLICIT-STATE(RakuAST::Node $node, :$alone) {
        nqp::istype($node,RakuAST::ImplicitDeclarations)
          && ($alone || !nqp::istype($node,RakuAST::StateInitGuard)
                && (!nqp::istype($node,RakuAST::StatementPrefix::Once)
                      || nqp::istype(self,RakuAST::PrimeThunk)
                   )
             )
    }

    method IMPL-SET-PRELUDE-PRODUCER(Mu $producer) {
        nqp::bindattr(self,RakuAST::ExpressionThunk,'$!prelude-producer',
          $producer
        );
        Nil
    }

    # A block another compilation formed, as a role body forms those of the
    # code in it, has a prelude taking closures of routines only that
    # compilation holds. Compiled on its own, the thunk forms a block of its own.
    method IMPL-BLOCK-COMPILED-ALONE(
      RakuAST::IMPL::QASTContext $context,
                              Mu $block
    ) {
        if nqp::isconcrete($!prelude-producer) {
            my $own := self.IMPL-QAST-FORM-BLOCK(
              $context,
              :blocktype<declaration_static>,
              :expression($!formed-expression)
            );
            $own.code_object(self.meta-object);
            $own.set-cuid($block.cuid);
            $own
        }
        else {
            $block
        }
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.IMPL-STUB-CODE($resolver, $context);
        Nil
    }

    # A compilation of the thunk at BEGIN time declares the expression
    # when it is code the thunk does not, and what the frame around
    # declares for it. One on its own, as a constant's value is, declares
    # the code a scope around would too.
    method IMPL-EXTRA-BEGIN-TIME-DECLS(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        my $formed-expression := $!formed-expression;

        my @decls := self.IMPL-DECLS-LEFT-AROUND($context);
        if $!compiled-alone {
            nqp::push(@decls,$_)
              for $formed-expression.IMPL-SCOPE-OWNED-CODE-WITHIN;
        }

        if nqp::istype($formed-expression,RakuAST::Code)
          && !$formed-expression.IMPL-CODE-DECLARED-BY-THUNK {
            nqp::unshift(@decls,$formed-expression);

            # A statement prefix leaves its state to the scope around it, the
            # anonymous state among it already in the list.
            if nqp::can($formed-expression,'IMPL-STATE-FOR-SCOPE-AROUND') {
                my %listed;
                nqp::bindkey(%listed,nqp::objectid($_),1) for @decls;

                for $formed-expression.IMPL-STATE-FOR-SCOPE-AROUND {
                    nqp::push(@decls,$_)
                      unless nqp::atkey(%listed,nqp::objectid($_));
                }
            }
        }
        @decls
    }

    # What the frame around the thunk declares for the expression, its
    # variables, state guards and multi candidates. A thunk compiled on
    # its own leaves to its compilation only the anonymous state its
    # block does not declare.
    method IMPL-DECLS-LEFT-AROUND(RakuAST::IMPL::QASTContext $context) {
        my @decls;
        if nqp::isconcrete(my $formed-expression := $!formed-expression) {
            my int $alone := $!compiled-alone;
            my %seen;
            my $collect := -> $node {
                unless nqp::existskey(%seen,nqp::objectid($node)) {
                    nqp::bindkey(%seen,nqp::objectid($node),0);

                    if nqp::istype($node,RakuAST::ImplicitDeclarations)
                      && !self.IMPL-DECLARES-IMPLICIT-STATE($node, :$alone) {
                        for self.IMPL-UNWRAP-LIST(
                          $node.get-implicit-declarations()
                        ) -> $decl {
                            nqp::push(@decls,$decl)
                              if nqp::istype(
                                   $decl,
                                   RakuAST::VarDeclaration::Implicit::State
                                 )
                              && $decl.is-simple-lexical-declaration;
                        }
                    }

                    if nqp::istype($node,RakuAST::VarDeclaration::Simple)
                      && $node.is-simple-lexical-declaration {
                        nqp::push(@decls,$node)
                          if nqp::istype(
                               $node,RakuAST::VarDeclaration::Anonymous
                             )
                          ?? $node.scope eq 'state'
                          !! nqp::not_i($alone);
                    }

                    if nqp::not_i($alone)
                      && nqp::istype($node,RakuAST::Routine)
                      && $node.multiness eq 'multi'
                      && $node.IMPL-DECLARED-BY-ITS-SCOPE {
                        my $lexical :=
                          $node.IMPL-CANDIDATE-BEGIN-TIME-DECL($context);
                        nqp::push(@decls,$lexical) if nqp::isconcrete($lexical);
                    }
                }
            };
            $collect($formed-expression);

            my @todo := [$formed-expression];
            while @todo {
                @todo.shift.visit-children(-> $node {
                    $collect($node);
                    @todo.push($node)
                      unless nqp::istype($node,RakuAST::LexicalScope);
                });
            }
        }
        @decls
    }

    # Called to produce the QAST::Block for the thunk, which should be pushed
    # into the passed `$target`. If there is a next thunk in `$!next` then it
    # should be compiled recursively and the expression passed along; otherwise,
    # the expression itself should be compiled and used as the body.
    method IMPL-THUNK-CODE-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $target,
             RakuAST::Expression $expression
    ) {
        # Link and push the produced code block.
        $target.push(self.IMPL-QAST-BLOCK($context, :$expression));
    }

    # Whether the thunk produces a block of its own. One that does not
    # emits its code into the block of the thunk wrapping it.
    method IMPL-FORMS-BLOCK() { True }

    # Whether the thunk declares the code it evaluates, as one forming a block
    # does unless it is compiled on its own, which leaves that to its wrapper.
    method IMPL-DECLARES-EVALUATED-CODE() {
        self.IMPL-FORMS-BLOCK && !$!compiled-alone
    }

    # Whether the expression is evaluated in this thunk's block, which is
    # then where the code and variables declared in the expression belong.
    # When a thunk further in forms a block of its own, that block evaluates
    # it, and declaring them here as well would give a nested block the
    # wrong static outer.
    method IMPL-EVALUATES-EXPRESSION() {
        my $next := $!next;
        nqp::while(
          $next && !$next.IMPL-FORMS-BLOCK,
          $next := $next.next
        );
        !$next
    }

    method IMPL-QAST-FORM-BLOCK(
      RakuAST::IMPL::QASTContext  $context,
                             str :$blocktype,
             RakuAST::Expression :$expression!
    ) {
        nqp::bindattr(self,RakuAST::ExpressionThunk,'$!formed-expression',
          $expression
        );

        # From the block, compiling the signature.
        my $signature := self.IMPL-GET-OR-PRODUCE-SIGNATURE;
        my $stmts     := QAST::Stmts.new;

        for self.IMPL-UNWRAP-LIST($signature.parameters) {
            $stmts.push($_.target.IMPL-QAST-DECL($context))
              if $_.target.lexical-name ne '$_'
              || self.declare-topic;
        }
        $stmts.push($signature.IMPL-QAST-BINDINGS($context));
        my $block := self.IMPL-SET-NODE(
          QAST::Block.new($stmts, :blocktype<declaration_static>),
          :key
        );

        for self.IMPL-UNWRAP-LIST($signature.parameters) {
            my $target := $_.target;
            $block.add_local_debug_mapping(
              $target.IMPL-LOWERED-LOCAL-NAME, $target.lexical-name
            ) if nqp::istype($target,RakuAST::ParameterTarget::Term)
              && $target.IMPL-LOWERED-LOCAL-NAME;
        }

        $stmts := QAST::Stmts.new;
        my int $evaluates-expression := self.IMPL-EVALUATES-EXPRESSION;
        my int $alone := $evaluates-expression
          && $expression.IMPL-THUNK-COMPILED-ALONE;

        if nqp::istype(self,RakuAST::ImplicitDeclarations) {
            for self.IMPL-UNWRAP-LIST(self.get-implicit-declarations) -> $decl {
                nqp::push($stmts,$decl.IMPL-QAST-DECL($context))
                  if $decl.is-simple-lexical-declaration;
            }
        }

        if $evaluates-expression
          && self.IMPL-DECLARES-IMPLICIT-STATE($expression, :$alone) {
            for self.IMPL-UNWRAP-LIST(
              $expression.get-implicit-declarations
            ) -> $decl {
                nqp::push($stmts,$decl.IMPL-QAST-DECL($context))
                  if nqp::istype($decl,RakuAST::VarDeclaration::Implicit::State)
                  && $decl.is-simple-lexical-declaration;
            }
        }

        # A `my`-scoped anonymous variable declared in the expression can
        # never be named from outside, so it belongs to this thunk. Emit
        # its # declaration here rather than leaving it in the enclosing
        # scope, where a thunk compiled on its own (as a constant's value
        # is) would not find its storage. State variables keep their own
        # persistence machinery.
        my sub anon-decl($node) {
            nqp::istype($node,RakuAST::VarDeclaration::Anonymous)
              && $node.scope eq 'my'
        };

        nqp::push($stmts,$expression.IMPL-QAST-DECL($context))
          if $evaluates-expression && anon-decl($expression);

        # A signature literal, package or code scope the thunk evaluates
        # declares what it holds, so the thunk does not walk into it.
        my int $evaluates-scope := $evaluates-expression
          && (nqp::istype($expression,RakuAST::FakeSignature)
                || nqp::istype($expression,RakuAST::Package)
                || nqp::istype($expression, RakuAST::Code)
                    && nqp::istype($expression, RakuAST::LexicalScope)
             );

        my @code-todo;
        nqp::push(@code-todo,$expression)
          if $evaluates-expression && nqp::not_i($evaluates-scope);

        while @code-todo {
            my $visit := @code-todo.shift;

            $visit.visit-children(-> $node {
                if self.IMPL-DECLARES-IMPLICIT-STATE($node, :$alone) {
                    for self.IMPL-UNWRAP-LIST(
                      $node.get-implicit-declarations
                    ) -> $decl {
                        nqp::push($stmts,$decl.IMPL-QAST-DECL($context))
                          if nqp::istype(
                               $decl,RakuAST::VarDeclaration::Implicit::State
                             )
                          && $decl.is-simple-lexical-declaration;
                    }
                }
                nqp::push($stmts, $node.IMPL-QAST-DECL($context))
                  if anon-decl($node);

                @code-todo.push($node)
                  unless nqp::istype($node,RakuAST::LexicalScope);
            });
        }

        if $evaluates-expression {

            # Code the thunk evaluates has this block as its outer, so a topic
            # the thunk declares is the one it sees.
            if nqp::istype($expression,RakuAST::FakeSignature) {
                $stmts.push(
                  $expression.block.IMPL-QAST-DECL-CODE($context)
                );
            }
            elsif nqp::istype($expression,RakuAST::Package) {
                $stmts.push(
                  $expression.IMPL-QAST-DECLS-WHERE-EVALUATED($context)
                );
            }
            elsif $expression.IMPL-CODE-DECLARED-BY-THUNK {
                $stmts.push(
                  $expression.IMPL-QAST-DECL-CODE($context)
                );
            }

            unless $evaluates-scope {
                my $nested-blocks :=
                  $expression.IMPL-QAST-NESTED-BLOCK-DECLS($context);
                $stmts.push($nested-blocks) if $nested-blocks;
            }
        }

        $block.push($stmts) if $stmts.list;
        $block.arity($signature.arity);

        if nqp::isconcrete($!prelude-producer) {
            my $prelude := $!prelude-producer($context);
            $block.push($prelude) if nqp::isconcrete($prelude);
        }

        # If there's an inner thunk the body evaluates to that.
        if $!next {
            $!next.IMPL-THUNK-CODE-QAST(
              $context, nqp::atpos($block,nqp::elems($block) - 1), $expression
            );
            my $value := $!next.IMPL-THUNK-VALUE-QAST($context);
            $block.push(self.IMPL-NEGATE-IF-SET($value)) if $value;
        }

        # Otherwise, we evaluate to the expression.
        else {
            my $qast := self.IMPL-THUNK-TWEAK-EXPRESSION(
              $context, $expression.IMPL-EXPR-QAST($context)
            );
            $qast := QAST::Op.new(:op<p6sink>, $qast )
              if $expression.needs-sink-call && $expression.sunk;

            $qast := self.IMPL-NEGATE-IF-SET($qast);

            # A thunk compiled on its own at BEGIN time is located at the start
            # of its expression, so its frame reports the file and line of it.
            $block.push($!compiled-alone
              ?? $expression.IMPL-SET-NODE(QAST::Stmts.new($qast), :start)
              !! $qast
            );
        }

        $block
    }

    method IMPL-NEGATE-IF-SET(Mu $qast) {
        $!negated
          ?? QAST::Op.new(:op<callmethod>, :name<not>, $qast)
          !! $qast
    }

    # Produces a Code object that corresponds to the thunk.
    method IMPL-THUNK-VALUE-QAST(RakuAST::IMPL::QASTContext $context) {
        my $qast := self.IMPL-CLOSURE-QAST($context);
        $qast.annotate('thunked', 1);
        $qast;
    }

    # The type of code object produced. Defaults to Code; override to produce
    # something else.
    method IMPL-THUNK-OBJECT-TYPE() { Code }

    # The signature for the code object produced. Defaults to the empty
    # signature; override to produce something else
    method IMPL-THUNK-SIGNATURE() { RakuAST::Signature.new }

    # A method to tweak the expression QAST that is produced. Override it
    # to do such a tweak.
    method IMPL-THUNK-TWEAK-EXPRESSION(
      RakuAST::IMPL::QASTContext $context,
                              Mu $qast
    ) {
        $qast
    }

    # A callback for when the thunk meta-object is produced, potentially to
    # update some other meta-object that wants to reference it.
    method IMPL-THUNK-META-OBJECT-PRODUCED(Mu $meta) { }

    method IMPL-GET-OR-PRODUCE-SIGNATURE() {
        $!signature
          // nqp::bindattr(self,RakuAST::ExpressionThunk,'$!signature',
               self.IMPL-THUNK-SIGNATURE
             )
    }

    method PRODUCE-META-OBJECT(:$resolver, :$context) {
        my $code      := nqp::create(self.IMPL-THUNK-OBJECT-TYPE);
        my $signature := self.IMPL-GET-OR-PRODUCE-SIGNATURE;

        nqp::bindattr($code,Code, '$!signature',$signature.meta-object);
        nqp::bindattr($signature.meta-object,Signature,'$!code',$code);
        self.IMPL-THUNK-META-OBJECT-PRODUCED($code);
        $code
    }

    method IMPL-UPDATE-SIGNATURE() {
        if self.has-meta-object{
            my $code := self.meta-object;
            nqp::bindattr(self,RakuAST::ExpressionThunk,'$!signature',
              self.IMPL-THUNK-SIGNATURE
            );
            my $signature := $!signature;
            nqp::bindattr($code,Code,'$!signature',
              my $meta-object := $signature.meta-object
            );
            nqp::bindattr($meta-object,Signature,'$!code',$code);
            self.IMPL-THUNK-META-OBJECT-PRODUCED($code);
        }
    }
}

# A code object that can have placeholder parameters.
role RakuAST::PlaceholderParameterOwner {
    # Any placeholder parameters that have been attached
    has Mu $!attached-placeholder-parameters;

    # A map grouping placeholder parameters by name, for error checking and
    # compilation.
    has Mu $!placeholder-map;

    # Cached generated placeholder signature.
    has RakuAST::Signature $!placeholder-signature;

    method add-placeholder-parameter(
      RakuAST::VarDeclaration::Placeholder $placeholder
    ) {
        nqp::bindattr(self,RakuAST::PlaceholderParameterOwner,
         '$!attached-placeholder-parameters',[]
        ) unless nqp::islist($!attached-placeholder-parameters);

        my str $name := $placeholder.lexical-name;
        if self.IMPL-HAS-PARAMETER($name)
          || (self.IMPL-IS-IN-METHOD
                || nqp::istype(self, RakuAST::Methodish)
             ) && $name eq '%_' {

            # matches an explicitly declared parameter
            $placeholder.IMPL-ALREADY-DECLARED(True);
        }
        else {
            for $!attached-placeholder-parameters {
                if $_.lexical-name eq $name {
                    # same placeholder is used multiple times
                    $placeholder.IMPL-ALREADY-DECLARED(True);
                    return Nil;
                }
            }
            nqp::push($!attached-placeholder-parameters,$placeholder);
        }
        Nil
    }

    method has-placeholder-parameters() {
        $!attached-placeholder-parameters
    }

    # Gets the placeholder signature. Only reliable after resolution
    # has taken place.
    method placeholder-signature() {
        if self.has-placeholder-parameters {
            if $!placeholder-signature {
                $!placeholder-signature
            }
            else {
                # Helper sub to insert placeholder at correct sorted location
                my sub insert($placeholder, @target) {
                    my str $name := nqp::substr($placeholder.lexical-name,1);

                    my int $i := -1;
                    my int $n := nqp::elems(@target);
                    nqp::while(
                      nqp::islt_i(++$i,$n)
                        && nqp::isge_s(
                             $name,
                             nqp::substr(nqp::atpos(@target,$i).lexical-name,1)
                           ),
                      nqp::null
                    );

                    nqp::splice(@target,[$placeholder],$i,0);
                }

            # Group and sort parameters.
                my @positionals;
                my @nameds;
                my @slurpies;
                for self.IMPL-PLACEHOLDER-MAP {
                    my $placeholder := nqp::atpos($_.value,0);

                    nqp::istype(
                       $placeholder,
                       RakuAST::VarDeclaration::Placeholder::Positional
                    ) ?? insert($placeholder, @positionals)
                      !! nqp::istype(
                           $placeholder,
                           RakuAST::VarDeclaration::Placeholder::Named
                         ) ?? insert($placeholder, @nameds)
                           !! $placeholder.lexical-name eq '@_'  # @_ before %_
                             ?? @slurpies.unshift($placeholder)
                             !! @slurpies.push($placeholder);
                }

                # Add to signature.
                my @parameters;
                for @positionals, @nameds, @slurpies -> @placeholders {
                    for @placeholders {
                        nqp::push(@parameters,$_.generate-parameter);
                    }
                }

                nqp::bindattr(self,RakuAST::PlaceholderParameterOwner,
                  '$!placeholder-signature',
                  RakuAST::Signature.new(:@parameters)
                )
            }
        }

        # no placeholders
        else {
            Nil
        }
    }

    method IMPL-IS-IN-METHOD() { False }
    method IMPL-HAS-PARAMETER(Str $name) { False }

    method IMPL-PLACEHOLDER-MAP() {
        if nqp::ishash($!placeholder-map) {
            $!placeholder-map
        }
        else {
            my %map;
            if self.has-placeholder-parameters {
                for $!attached-placeholder-parameters -> $param {
                    my str $key := $param.lexical-name;
                    nqp::push(
                      nqp::ifnull(
                        nqp::atkey(%map,$key),
                        nqp::bindkey(%map,$key,nqp::list)
                      ),
                      $param
                    );
                }
            }
            nqp::bindattr(self,RakuAST::PlaceholderParameterOwner,
              '$!placeholder-map',%map
            )
        }
    }
}

role RakuAST::ScopePhaser {
    has Bool $!has-exit-handler;
    has Bool $!is-loop-body;
    has List $!ENTER;
    has List $!LEAVE;
    has List $!KEEP;
    has List $!LEAVE-ORDER;
    has List $!UNDO;
    has List $!FIRST;
    has List $!NEXT;
    has List $!LAST;
    has List $!PRE;
    has List $!POST;
    has List $!QUIT;
    has List $!TEMP; # Really not yet implemented.
    has List $!CLOSE;
    has RakuAST::Block $!let;
    has RakuAST::Block $!temp;
    has int $!next-enter-phaser-result;
    has int $!needs-result;
    has int $!has-any-phaser;

    # The FIRST trigger container is minted once per phaser owner, so a
    # formation that runs again reuses it instead of leaving another
    # serialized container behind.
    has Mu $!first-trigger-container;

    method add-phaser(
      Str $name,
      RakuAST::StatementPrefix::Phaser $phaser,
      :$has-exit-handler
    ) {
        my $attr := '$!' ~ $name;
        my $list := nqp::getattr(self, RakuAST::ScopePhaser, $attr);
        $list := nqp::bindattr(self, RakuAST::ScopePhaser, $attr, [])
          unless $list;

        for $list {
            if nqp::eqaddr($_, $phaser) {
                return;
            }
        }
        nqp::push($list, $phaser);
        nqp::bindattr(self, RakuAST::ScopePhaser, '$!has-exit-handler', True)
          if $has-exit-handler;
        nqp::bindattr_i(self,RakuAST::ScopePhaser,'$!has-any-phaser',1);
    }

    method add-leave-phaser(RakuAST::StatementPrefix::Phaser $phaser) {
        self.add-phaser('LEAVE', $phaser, :has-exit-handler(True));
        self.IMPL-ADD-PHASER-TO-LEAVE-ORDER('LEAVE', $phaser);
    }

    method add-keep-phaser(RakuAST::StatementPrefix::Phaser $phaser) {
        self.add-phaser('KEEP', $phaser, :has-exit-handler(True));
        self.IMPL-ADD-PHASER-TO-LEAVE-ORDER('KEEP', $phaser);
    }

    method add-undo-phaser(RakuAST::StatementPrefix::Phaser $phaser) {
        self.add-phaser('UNDO', $phaser, :has-exit-handler(True));
        self.IMPL-ADD-PHASER-TO-LEAVE-ORDER('UNDO', $phaser);
    }

    # The scope names the phaser's result lexical here. A phaser node
    # added outside a parse never reaches begin time, so it has to supply
    # its own meta-object.
    method add-enter-phaser(RakuAST::StatementPrefix::Phaser::Enter $phaser) {
        self.add-phaser('ENTER', $phaser);
        $phaser.set-result-name('__enter_phaser_result_' ~ $!next-enter-phaser-result);
        nqp::bindattr_i(self, RakuAST::ScopePhaser, '$!next-enter-phaser-result', $!next-enter-phaser-result + 1);
        Nil
    }

    method set-needs-result(Bool $needs-result) {
        nqp::bindattr_i(self, RakuAST::ScopePhaser, '$!needs-result', $needs-result ?? 1 !! 0);
    }

    method needs-result() {
        return 1 if $!needs-result;
        if nqp::istype(self, RakuAST::Meta) {
            my $phasers := nqp::getattr(self.meta-object, Block, '$!phasers');
            nqp::ishash($phasers) && (
                nqp::existskey($phasers, 'UNDO')
                || nqp::existskey($phasers, 'KEEP')
                || nqp::existskey($phasers, 'POST')
            ) ?? 2 !! 0
        }
        else {
            0
        }
    }

    method set-has-let() {
        nqp::bindattr(self, RakuAST::ScopePhaser, '$!has-exit-handler', True);
        nqp::bindattr(self, RakuAST::ScopePhaser, '$!let', RakuAST::Block.new(:implicit-topic(False)));
    }

    method set-has-temp() {
        nqp::bindattr(self, RakuAST::ScopePhaser, '$!has-exit-handler', True);
        nqp::bindattr(self, RakuAST::ScopePhaser, '$!temp', RakuAST::Block.new(:implicit-topic(False)));
    }

    # Primarily used to detect whether a phaser has been applied appropriately (some only work on loops)
    method set-is-loop-body() {
        nqp::bindattr(self, RakuAST::ScopePhaser, '$!is-loop-body', True);
    }

    method is-loop-body() {
        nqp::getattr(self, RakuAST::ScopePhaser, '$!is-loop-body') // False
    }

    method has-loop-phasers() {
        return True if $!FIRST || $!NEXT || $!LAST;
        if nqp::istype(self, RakuAST::Meta) {
            my $phasers := nqp::getattr(self.meta-object, Block, '$!phasers');
            nqp::ishash($phasers) && (
                nqp::existskey($phasers, 'FIRST')
                || nqp::existskey($phasers, 'NEXT')
                || nqp::existskey($phasers, 'LAST')
            ) ?? True !! False
        }
        else {
            False
        }
    }

    method has-any-phasers() {
        $!has-any-phaser
          || (nqp::istype(self,RakuAST::Meta)
               && nqp::isconcrete(
                    nqp::getattr(self.meta-object,Block,'$!phasers')
                  )
             )
    }

    method has-phaser(str $name --> Bool) {
        $!has-any-phaser
          && nqp::elems(
               nqp::getattr(self,RakuAST::ScopePhaser,'$!' ~ $name) // nqp::list
             )
    }

    method add-list-to-code-object(Str $attr, $code-object) {
        my $list := nqp::getattr(self, RakuAST::ScopePhaser, $attr);
        if $list {
            my $name := nqp::substr($attr,2);  # $!FOO -> FOO
            for $list {
                $code-object.add_phaser($name, $_.meta-object);
            }
        }
    }

    method add-phasers-to-code-object($code-object) {
        self.add-list-to-code-object('$!ENTER', $code-object);
        self.add-list-to-code-object('$!FIRST', $code-object);
        self.add-list-to-code-object( '$!NEXT', $code-object);
        self.add-list-to-code-object( '$!LAST', $code-object);
        self.add-list-to-code-object( '$!QUIT', $code-object);
        self.add-list-to-code-object(  '$!PRE', $code-object);
        self.add-list-to-code-object( '$!POST', $code-object);
        self.add-list-to-code-object('$!CLOSE', $code-object);

        if $!LEAVE-ORDER {
            for $!LEAVE-ORDER {
                $code-object.add_phaser($_[0], $_[1].meta-object);
            }
        }

        if $!let {
            $code-object.add_phaser('UNDO', $!let.meta-object);
        }
        if $!temp {
            $code-object.add_phaser('LEAVE', $!temp.meta-object);
        }
    }

    method add-phasers-handling-code(RakuAST::IMPL::QASTContext $context, Mu $qast) {
        my $block := nqp::istype(self, RakuAST::Code) ?? self.meta-object !! NQPMu;
        my $phasers := nqp::isconcrete($block) ?? nqp::getattr($block, Block, '$!phasers') !! NQPMu;

        unless $context.is-precompilation-mode {
            my $rebinds := self.IMPL-PHASER-DO-REBINDS($context);
            $qast[0].push($rebinds) if $rebinds.elems;
        }

        if $!has-exit-handler || self.needs-result > 1 || $phasers && (nqp::istype($phasers, Code) || nqp::existskey($phasers, 'LEAVE') || nqp::existskey($phasers, 'POST')) {
            $qast.has_exit_handler(1);
        }

        if $!PRE || $phasers && nqp::ishash($phasers) && nqp::existskey($phasers, 'PRE') {
            my $pre-setup := QAST::Stmts.new;
            my %seen;
            if $!PRE {
                for $!PRE {
                    $pre-setup.push($_.IMPL-CALLISH-QAST($context));
                    %seen{nqp::objectid($_.meta-object)} := 1;
                }
            }
            if $block {
                my $pre-phasers := $block.phasers('PRE');
                if nqp::isconcrete($pre-phasers) {
                    for $pre-phasers.FLATTENABLE_LIST {
                        unless %seen{nqp::objectid($_)} {
                            $context.ensure-sc($_);
                            $pre-setup.push(QAST::Op.new(:op<call>, QAST::WVal.new(:value($_))));
                        }
                    }
                }
            }

            $qast[0].push(QAST::Op.new( :op('p6setpre') ));
            $qast[0].push($pre-setup);
            $qast[0].push(QAST::Op.new( :op('p6clearpre') ));
        }

        if $!FIRST || $phasers && nqp::ishash($phasers) && nqp::existskey($phasers, 'FIRST') {
            my $first-setup := QAST::Stmts.new;
            my $calls := QAST::Stmts.new(
                QAST::Op.new(:op<call>, :name<&infix:<=>>,
                    QAST::Var.new(:scope<lexical>, :name<!phaser_first_triggered>),
                    QAST::WVal.new(:value(True))
                )
            );
            my $container := $!first-trigger-container;
            unless nqp::isconcrete($container) {
                my $descriptor := ContainerDescriptor.new(:of(Bool), :name('!phaser_first_triggered'), :default(False), :dynamic(0));
                $container := nqp::create(Scalar);
                nqp::bindattr($container, Scalar, '$!descriptor', $descriptor);
                nqp::bindattr($container, Scalar, '$!value', False);
                nqp::bindattr(self, RakuAST::ScopePhaser, '$!first-trigger-container', $container);
            }
            $context.ensure-sc($container);
            $first-setup.push(
                QAST::Var.new(:scope<lexical>, :name<!phaser_first_triggered>, :decl<statevar>, :value($container))
            );
            $first-setup.push(
                QAST::Op.new(:op<unless>,
                    QAST::Var.new(:scope<lexical>, :name<!phaser_first_triggered>),
                    $calls
                )
            );
            my %seen;
            if $!FIRST {
                for $!FIRST {
                    $calls.push($_.IMPL-CALLISH-QAST($context));
                    %seen{nqp::objectid($_.meta-object)} := 1;
                }
            }
            if $block {
            my $first-phasers := $block.phasers('FIRST');
                if nqp::isconcrete($first-phasers) {
                    for $first-phasers.FLATTENABLE_LIST {
                        unless %seen{nqp::objectid($_)} {
                            $context.ensure-sc($_);
                            $calls.push(QAST::Op.new(:op<call>, QAST::WVal.new(:value($_))));
                        }
                    }
                }
            }
            $qast[0].push: $first-setup;
        }

        if $!ENTER || $phasers && nqp::ishash($phasers) && nqp::existskey($phasers, 'ENTER') {
            my $enter-setup := QAST::Stmts.new;
            my %seen;
            if $!ENTER {
                for $!ENTER {
                    my $result-name := $_.result-name;
                    $enter-setup.push(
                      QAST::Op.new(
                        :op<bind>,
                        QAST::Var.new( :name($result-name), :scope<lexical>, :decl<var> ),
                        $_.IMPL-CALLISH-QAST($context)
                      )
                    );
                    %seen{nqp::objectid($_.meta-object)} := 1;
                }
            }
            if nqp::isconcrete($block) && nqp::ishash($phasers) && nqp::existskey($phasers, 'ENTER') {
                my $enter-phasers := nqp::atkey($phasers, 'ENTER');
                if nqp::isconcrete($enter-phasers) {
                    my int $i;
                    my int $n := nqp::elems($enter-phasers);
                    while $i < $n {
                        my $p := nqp::atpos($enter-phasers, $i);
                        unless %seen{nqp::objectid($p)} {
                            $context.ensure-sc($p);
                            $enter-setup.push(QAST::Op.new(:op<call>, QAST::WVal.new(:value($p))));
                        }
                        $i := $i + 1;
                    }
                }
            }
            self.IMPL-ADD-ENTER-PHASERS-TO-QAST($qast, $enter-setup);
        }

        if $!let {
            self.IMPL-ADD-PHASER-QAST($context, $!let, '!LET-RESTORE', $qast);
        }
        if $!temp {
            self.IMPL-ADD-PHASER-QAST($context, $!temp, '!TEMP-RESTORE', $qast);
        }

        if $!LAST || $!NEXT || $!QUIT || $!CLOSE
            || $phasers && nqp::ishash($phasers) && (
                   nqp::existskey($phasers, 'LAST')
                || nqp::existskey($phasers, 'NEXT')
                || nqp::existskey($phasers, 'QUIT')
                || nqp::existskey($phasers, 'CLOSE')
            )
        {
            $qast[0].push(
              QAST::Op.new(
                :op('callmethod'),
                :name('!capture_phasers'),
                QAST::Op.new(
                  :op('getcodeobj'),
                  QAST::Op.new(:op('curcode'))
                )
              )
            );
        }

        if $!LEAVE || $!KEEP || $!UNDO || $!POST
            || $phasers && (nqp::istype($phasers, Code) || nqp::ishash($phasers) && (
                   nqp::existskey($phasers, 'LEAVE')
                || nqp::existskey($phasers, 'KEEP')
                || nqp::existskey($phasers, 'UNDO')
                || nqp::existskey($phasers, 'POST')
            ))
        {
            $qast.annotate('WANTMEPLEASE',1);
        }
    }

    # The phasers this scope fires.
    method IMPL-FIRED-PHASERS() {
        my @phasers;
        my %seen;
        for ['$!ENTER', '$!LEAVE', '$!KEEP', '$!UNDO', '$!FIRST', '$!NEXT', '$!LAST',
             '$!PRE', '$!POST', '$!QUIT', '$!CLOSE', '$!TEMP'] -> $attr {
            my $list := nqp::getattr(self, RakuAST::ScopePhaser, $attr);
            if $list {
                for $list -> $phaser {
                    unless nqp::existskey(%seen, nqp::objectid($phaser)) {
                        %seen{nqp::objectid($phaser)} := 1;
                        nqp::push(@phasers, $phaser);
                    }
                }
            }
        }
        @phasers
    }

    method IMPL-ADD-PHASER-TO-LEAVE-ORDER(Str $type, RakuAST::StatementPrefix::Phaser $phaser) {
        my $list := nqp::getattr(self, RakuAST::ScopePhaser, '$!LEAVE-ORDER');
        $list := nqp::bindattr(self, RakuAST::ScopePhaser, '$!LEAVE-ORDER', [])
          unless $list;

        for $list {
            if nqp::eqaddr($_, $phaser) {
                return;
            }
        }
        nqp::push($list, [$type, $phaser]);
    }

    # A phaser fires as the code object the routine holds, with no
    # closure site of its own, so a routine compiled dynamically binds
    # each phaser's do to the running compilation at whichever site
    # reaches the phaser. A thunked phaser shares its blorst's code
    # object when the blorst is code, and a phaser that is not code
    # itself, such as QUIT, hands its blorst out the same way. A
    # thunked phaser whose blorst is a bare statement is itself the
    # code object. In each case the rebind reads the node the dynamic
    # compilation marked.
    method IMPL-PHASER-DO-REBINDS(RakuAST::IMPL::QASTContext $context, :$captured) {
        my $stmts := QAST::Stmts.new;
        my @nodes;
        # A block clone copies its NEXT, LAST, QUIT and CLOSE phasers,
        # so a clone site binds those ahead of the clone. Entering the
        # block binds them all, which is the only site a loop body that
        # runs immediate, with no clone of its own, ever reaches. The
        # captured names are the ones BOOTSTRAP !clone_phasers copies
        # and !capture_phasers walks, and have to stay in step with them.
        my @names := $captured
            ?? ['$!NEXT', '$!LAST', '$!QUIT', '$!CLOSE']
            !! ['$!ENTER', '$!FIRST', '$!NEXT', '$!LAST', '$!QUIT',
                '$!CLOSE', '$!PRE', '$!POST'];
        for @names {
            my $list := nqp::getattr(self, RakuAST::ScopePhaser, $_);
            if $list {
                nqp::push(@nodes, $_) for $list;
            }
        }
        unless $captured {
            if $!LEAVE-ORDER {
                nqp::push(@nodes, $_[1]) for $!LEAVE-ORDER;
            }
            nqp::push(@nodes, $!let) if $!let;
            nqp::push(@nodes, $!temp) if $!temp;
        }
        for @nodes {
            my $code := nqp::can($_, 'blorst') && nqp::istype($_.blorst, RakuAST::Block)
                ?? $_.blorst
                !! $_;
            if $code.IMPL-DYNAMICALLY-COMPILED {
                $code.IMPL-QAST-BLOCK($context, :blocktype<declaration_static>);
                $stmts.push($code.IMPL-DYNAMIC-DO-REBIND-QAST($context));
            }
        }
        $stmts
    }

    method IMPL-ADD-ENTER-PHASERS-TO-QAST(QAST::Node $qast, QAST::Node $enter-setup) {
        $qast[0].push($enter-setup);
    }

    method IMPL-STUB-PHASERS(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        if $!let {
            $!let.IMPL-BEGIN($resolver, $context);
            $!let.IMPL-STUB-CODE($resolver, $context);
        }
        if $!temp {
            $!temp.IMPL-BEGIN($resolver, $context);
            $!temp.IMPL-STUB-CODE($resolver, $context);
        }
    }

    method IMPL-ADD-PHASER-QAST(
      RakuAST::IMPL::QASTContext $context,
      RakuAST::Block             $phaser,
      Str                        $value_stash,
      QAST::Block                $block
    ) {
        $block[0].push(QAST::Op.new(
            :op('bind'),
            QAST::Var.new( :name($value_stash), :scope('lexical'), :decl('var') ),
            QAST::Op.new(
              :op('create'),
              QAST::WVal.new( :value(IterationBuffer)))));
        $block.symbol($value_stash, :scope('lexical'));

        # The phaser's cached block survives a re-formation of the routine
        # that owns it, so this method can run against the same block
        # twice. The restore loop must go in once, while the attachment
        # below must land in every formation's children.
        my $phaser-block := $phaser.IMPL-QAST-BLOCK($context, :blocktype('declaration_static'));
        unless $phaser-block.ann('phaser-restore-added') {
            $phaser-block.annotate('phaser-restore-added', 1);
            $phaser-block.push(QAST::Op.new(
                :op('while'),
                QAST::Op.new(
                    :op('elems'),
                    QAST::Var.new( :name($value_stash), :scope('lexical') )),
                QAST::Op.new(
                    :op('if'),
                    QAST::Op.new(
                        :op('iscont'),
                        QAST::Op.new(
                            :op('atpos'),
                            QAST::Var.new( :name($value_stash), :scope('lexical') ),
                            QAST::IVal.new( :value(0) ))),
                    QAST::Op.new( # p6store is for Scalar
                        :op('p6store'),
                        QAST::Op.new(
                            :op('shift'),
                            QAST::Var.new( :name($value_stash), :scope('lexical') )),
                        QAST::Op.new(
                            :op('shift'),
                            QAST::Var.new( :name($value_stash), :scope('lexical') ))),
                    QAST::Op.new( # Otherwise we restore by means of the container itself
                        :op('callmethod'),
                        :name('TEMP-LET-RESTORE'),
                        QAST::Op.new(
                            :op('shift'),
                            QAST::Var.new( :name($value_stash), :scope('lexical') )),
                        QAST::Op.new(
                            :op('shift'),
                            QAST::Var.new( :name($value_stash), :scope('lexical') ))))));
        }

        # Add as phaser.
        $block[0].push($phaser-block);
    }

    # Take the phasers of the given kind away, leaving none, so another
    # scope can own them.
    method IMPL-TAKE-PHASERS(str $phaser-name) {
        my $attr := '$!' ~ $phaser-name;
        my $list := nqp::getattr(self, RakuAST::ScopePhaser, $attr);
        nqp::bindattr(self, RakuAST::ScopePhaser, $attr, nqp::null());
        $list // []
    }
}

# A block, either without signature or with only a placeholder signature.
class RakuAST::Block
  is RakuAST::Term
  does RakuAST::Blorst
  does RakuAST::LexicalScope
  does RakuAST::Code
  does RakuAST::PlaceholderParameterOwner
  does RakuAST::ScopePhaser
  does RakuAST::StubbyMeta
  does RakuAST::BlockStatementSensitive
  does RakuAST::SinkPropagator
  does RakuAST::ImplicitDeclarations
  does RakuAST::ImplicitLookups
  does RakuAST::Doc::DeclaratorTarget
  does RakuAST::BeginTime
  does RakuAST::AttachTarget
{
    has RakuAST::Blockoid $.body;

    # Should this block have an implicit topic, in the absence of a (perhaps
    # placeholder) signature?
    # 0 = no implicit topic
    # 1 = optional implicit topic
    # 2 = required implicit topic
    # 3 = required implicit topic populated from exception
    has int $!implicit-topic-mode;

    # Should this block declare a fresh implicit `$/`?
    has int $!fresh-match;

    # Set on blocks whose QAST merges into a frame that already declares
    # the implicit specials, such as the compilation unit mainline, so
    # they must not declare an implicit `$/` of their own.
    has int $!no-implicit-match;

    # Should this block declare a fresh implicit `$!`?
    has int $!fresh-exception;

    has int $!is-in-method;
    has int $!may-have-signature;

    # Set by the lexical-to-local lowering analysis on the sunk body of a
    # loop statement when everything the block does is provably
    # frame-independent: every declaration it makes is a lowered local or
    # an unused implicit, nothing reaches its lexicals by name, and it
    # has no phasers or handlers. The loop then emits the body's
    # statements inline instead of calling the block each iteration.
    has int $!flatten-approved;

    method new(RakuAST::Blockoid :$body,
                            Bool :$implicit-topic,
                            Bool :$required-topic,
                            Bool :$exception,
                            Bool :$may-have-signature,
        RakuAST::Doc::Declarator :$WHY,
              # ignored, just for compatability with Routine
              RakuAST::Signature :$signature,
              # ignored for now, see #5997
                             str :$multiness
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Block,'$!body',
          $body // RakuAST::Blockoid.new
        );
        $obj.set-may-have-signature($may-have-signature);
        nqp::bindattr_i($obj,RakuAST::Block,'$!may-have-signature',
          $may-have-signature ?? 1 !! 0
        );
        $obj.set-implicit-topic(
          $implicit-topic // True,
          :required($required-topic),
          :$exception
        );
        $obj.set-WHY($WHY);
        $obj
    }

    # Helper method to return if there are any whenevers in this block,
    # either directly, or in any embedded blocks.
    method any-whenevers() { self.body.statement-list.any-whenevers }

    method may-have-signature(--> Bool) { $!may-have-signature }

    method set-may-have-signature(Bool $state) {
        nqp::bindattr_i(self,RakuAST::Block,'$!may-have-signature',
          $state ?? 1 !! 0
        );
    }

    method replace-body(RakuAST::Blockoid $body) {
        nqp::bindattr(self,RakuAST::Block,'$!body',$body);
        Nil
    }

    method set-implicit-topic(
      Bool  $implicit,
      Bool :$required,
      Bool :$exception,
      Bool :$local
    ) {
        nqp::bindattr_i(self,RakuAST::Block,'$!implicit-topic-mode',
          $implicit
            ?? ($exception ?? 3 !! $required ?? 2 !! 1)
            !! $local ?? -1 !! 0
        );
        Nil
    }

    method implicit-topic(--> Bool) {
        $!implicit-topic-mode == 1
          ?? Bool
          !! $!implicit-topic-mode > 1
    }
    method required-topic() { $!implicit-topic-mode > 1 ?? True !! Bool }
    method exception()      { $!implicit-topic-mode > 2 ?? True !! Bool }

    method set-fresh-variables(Bool :$match, Bool :$exception) {
        nqp::bindattr_i(self,RakuAST::Block,'$!fresh-match',$match);
        nqp::bindattr_i(self,RakuAST::Block,'$!fresh-exception',$exception);
    }

    method set-no-implicit-match() {
        nqp::bindattr_i(self,RakuAST::Block,'$!no-implicit-match',1);
        Nil
    }

    method attach-target-names() { self.IMPL-WRAP-LIST(['block']) }

    method propagate-sink(Bool $is-sunk) {
        my $body-sunk := $is-sunk && !self.needs-result;
        self.set-nil-on-succeed() if $body-sunk;
        self.IMPL-VISIT-HEADER(-> $trait { $trait.apply-sink(False) });
        $!body.apply-sink($body-sunk);
    }

    method bare-block() { self.is-block-statement }
    method as-block { self }

    method visit-children(Code $visitor) {
        self.IMPL-VISIT-HEADER($visitor);
        $visitor($!body);
        $visitor(self.WHY) if nqp::isconcrete(self.WHY);
    }

    method IMPL-SET-FLATTEN-APPROVED() {
        nqp::bindattr_i(self,RakuAST::Block,'$!flatten-approved',1)
    }

    method IMPL-FLATTEN-APPROVED() { $!flatten-approved }

    # The declaration receiving a flattened invocation's argument. A
    # plain block has none: its topic is only eligible for flattening
    # when unused, so the argument is discarded.
    method IMPL-FLATTEN-ARG-DECLARATION() { nqp::null }

    # The parameter owning that declaration.
    method IMPL-FLATTEN-ARG-PARAMETER() { nqp::null }

    # As IMPL-QAST-FLATTENED, but binding the given argument QAST into
    # the block's argument declaration, the way calling the block with
    # one positional would have.
    method IMPL-QAST-FLATTENED-WITH-ARG(
      RakuAST::IMPL::QASTContext $context,
                              Mu $qast
    ) {
        my $param   := self.IMPL-FLATTEN-ARG-PARAMETER;
        my $nominal := nqp::isnull($param)
          ?? Mu
          !! nqp::getattr((my $meta := $param.meta-object),Parameter,'$!type');

        # Hllize argument QAST
        $qast := QAST::Op.new(:op<hllize>,
          QAST::Op.new(:op<decont>, $qast)
        );

        # A parameter of nominal type Mu binds any value, so no check is
        # needed. Bind as the parameter binder would have. Hllize, since
        # an iterator driven from nqp code can hand out unboxed values.
        # Wrap in a fresh read-only Scalar so an Iterable value stays a
        # single item and assignment to the parameter dies.
        if nqp::eqaddr($nominal,Mu) {
            self.IMPL-QAST-FLATTENED-ENTRY(
              $context,
              QAST::Op.new(:op<p6bindattrinvres>,
                QAST::Op.new(:op<create>, QAST::WVal.new(:value(Scalar))),
                QAST::WVal.new(:value(Scalar) ),
                QAST::SVal.new(:value('$!value')),
                $qast
              )
            )
        }

        # An '@', '%' or '&' parameter carries a nominal type that the
        # binder checks, and a concrete Junction argument autothreads
        # over its eigenstates instead of binding. Check inline, running
        # the body once per value off a worklist that a Junction expands
        # into, depth first, the way the autothreader recurses. A value
        # that is neither throws the binder's type error. The worklist
        # loop carries no handlers, so a loop control in the body
        # reaches the loop the body belongs to.
        else {
            my str $val-name   := QAST::Node.unique('flat_arg');
            my str $queue-name := QAST::Node.unique('flat_arg_queue');
            $context.ensure-sc($meta);
            $context.ensure-sc($nominal);
            my str $name := nqp::getattr_s($meta,Parameter,'$!variable_name');

            my $dispatch := QAST::Op.new(:op<if>,
              QAST::Op.new(:op<istype>,
                QAST::Var.new(:name($val-name), :scope<local>),
                QAST::WVal.new(:value($nominal))
              ),
              self.IMPL-QAST-FLATTENED-ENTRY(
                $context,
                QAST::Var.new(:name($val-name), :scope<local>)
              ),
              QAST::Op.new(:op<if>,
                QAST::Op.new(:op<if>,
                  QAST::Op.new(:op<istype>,
                    QAST::Var.new(:name($val-name), :scope<local>),
                    QAST::WVal.new(:value(Junction))
                  ),
                  QAST::Op.new(:op<isconcrete>,
                    QAST::Var.new(:name($val-name), :scope<local>)
                  ),
                  QAST::IVal.new  # XXX 0 produced by failing condition?
                ),
                QAST::Stmts.new(
                  QAST::Op.new(:op<if>,
                    QAST::Op.new(:op<isnull>,
                      QAST::Var.new(:name($queue-name), :scope<local>)
                    ),
                    QAST::Op.new(:op<bind>,
                      QAST::Var.new(:name($queue-name), :scope<local>),
                      QAST::Op.new(:op<list>)
                    )
                  ),
                  QAST::Op.new(:op<splice>,
                    QAST::Var.new(:name($queue-name), :scope<local>),
                    QAST::Op.new(:op<getattr>,
                      QAST::Var.new(:name($val-name), :scope<local>),
                      QAST::WVal.new(:value(Junction)),
                      QAST::SVal.new(:value('$!eigenstates'))
                    ),
                    QAST::IVal.new,
                    QAST::IVal.new
                  )
                ),
                QAST::Op.new(:op<callmethod>, :name<throw_or_die>,
                  QAST::WVal.new(:value(Metamodel::Configuration)),
                  QAST::SVal.new(:value('X::TypeCheck::Binding::Parameter')),
                  QAST::SVal.new(:value(
                    "Nominal type check failed for parameter '$name'"
                  )),
                  QAST::Var.new(:name($val-name), :scope<local>, :named<got>),
                  QAST::WVal.new(:value($nominal), :named<expected>),
                  QAST::SVal.new(:value($name), :named<symbol>),
                  QAST::WVal.new(:value($meta), :named<parameter>)
                )
              )
            );
            # The binder gives a Positional parameter one failover ahead
            # of the nominal type check: a value that does
            # PositionalBindFailover binds as its cached List, which is
            # how a Seq binds to an '@' parameter.
            my $lookups := $param.get-implicit-lookups;
            if nqp::eqaddr(
                 $nominal,
                 nqp::atpos($lookups,0).resolution.compile-time-value
               ) {
                my $failover :=
                  nqp::atpos($lookups,1).resolution.compile-time-value;
                $context.ensure-sc($failover);
                $dispatch := QAST::Stmts.new(
                  QAST::Op.new(:op<if>,
                    QAST::Op.new(:op<istype>,
                      QAST::Var.new(:name($val-name), :scope<local>),
                      QAST::WVal.new(:value($failover))
                    ),
                    QAST::Op.new(:op<bind>,
                      QAST::Var.new(:name($val-name), :scope<local>),
                      QAST::Op.new(:op<decont>,
                        QAST::Op.new(:op<callmethod>, :name<cache>,
                          QAST::Var.new(:name($val-name), :scope<local>)
                        )
                      )
                    )
                  ),
                  $dispatch
                );
            }

            my $advance := QAST::Op.new(:op<if>,
              QAST::Op.new(:op<if>,
                QAST::Op.new(:op<not_i>,
                  QAST::Op.new(:op<isnull>,
                    QAST::Var.new(:name($queue-name), :scope<local>)
                  )
                ),
                QAST::Op.new(:op<elems>,
                  QAST::Var.new(:name($queue-name), :scope<local>)
                ),
                QAST::IVal.new
              ),
              QAST::Stmts.new(
                QAST::Op.new(:op<bind>,
                  QAST::Var.new(:name($val-name), :scope<local>),
                  QAST::Op.new(:op<shift>,
                    QAST::Var.new(:name($queue-name), :scope<local>)
                  )
                ),
                QAST::IVal.new(:value(1))
              ),
              QAST::IVal.new
            );

            QAST::Stmts.new(
              QAST::Op.new(:op<bind>,
                QAST::Var.new(:name($val-name), :scope<local>, :decl<var>),
                $qast
              ),
              QAST::Op.new(:op<bind>,
                QAST::Var.new(:name($queue-name), :scope<local>, :decl<var>),
                QAST::Op.new(:op<null>)
              ),
              QAST::Op.new(:op<repeat_while>,
                $advance,
                $dispatch,
                QAST::IVal.new(:value(1), :named<nohandler>)
              )
            )
        }
    }

    # Helper method to add the flattening epilogue
    method IMPL-FINISH-FLATTENING(
      RakuAST::IMPL::QASTContext $context,
                     QAST::Stmts $stmts
    ) {
        my $nested-blocks := self.IMPL-QAST-NESTED-BLOCK-DECLS($context);
        $stmts.push($nested-blocks) if $nested-blocks;
        $stmts.push($!body.IMPL-TO-QAST($context));
        $stmts.annotate('flattened-body', 1);
        $stmts
    }

    # The statements run on each entry of a flattened invocation: the
    # argument declaration bound to the given value, the other lowered
    # declarations with fresh containers, and the body.
    method IMPL-QAST-FLATTENED-ENTRY(
      RakuAST::IMPL::QASTContext $context,
                              Mu $qast
    ) {
        my $arg-decl := self.IMPL-FLATTEN-ARG-DECLARATION;
        my $stmts    := QAST::Stmts.new;

        for self.IMPL-UNWRAP-LIST(self.ast-lexical-declarations) {
            if (nqp::istype($_,RakuAST::VarDeclaration::Simple)
                || nqp::istype($_, RakuAST::VarDeclaration::Term))
                && (my str $name := $_.IMPL-LOWERED-LOCAL-NAME) {

                if nqp::eqaddr($_,$arg-decl) {
                    $stmts.push(
                      QAST::Var.new(:$name, :scope<local>, :decl<var>)
                    );
                    $stmts.push(
                      QAST::Op.new(:op<bind>,
                        QAST::Var.new(:$name, :scope<local>),
                        $qast
                      )
                    );
                }
                else {
                    $stmts.push($_.IMPL-QAST-DECL-FLATTENED($context));
                }
            }
        }
        self.IMPL-FINISH-FLATTENING($context, $stmts)
    }

    # The body emitted for inlining into the frame of the block's user:
    # declarations of nested code objects, the lowered locals with a
    # fresh container clone on every entry (a per-iteration frame would
    # have provided a fresh container the same way), and the statement
    # list. The by-name sentinel lexicals are deliberately absent, since
    # the enclosing frame's symbols are not this block's to declare.
    method IMPL-QAST-FLATTENED(RakuAST::IMPL::QASTContext $context) {
        my $stmts := QAST::Stmts.new;

        for self.IMPL-UNWRAP-LIST(self.ast-lexical-declarations()) {
            if (nqp::istype($_, RakuAST::VarDeclaration::Simple)
                 || nqp::istype($_, RakuAST::VarDeclaration::Term)
               ) && $_.IMPL-LOWERED-LOCAL-NAME {
                $stmts.push($_.IMPL-QAST-DECL-FLATTENED($context));
            }
        }
        self.IMPL-FINISH-FLATTENING($context, $stmts)
    }

    method PRODUCE-IMPLICIT-DECLARATIONS() {
        my @implicit;

        unless self.IMPL-HAS-PARAMETER('$_') {
            my int $mode := $!implicit-topic-mode;
            my $declaration := $mode == 1
              ?? RakuAST::VarDeclaration::Implicit::BlockTopic.new(
                   :parameter(!self.signature)
                 )
              !! $mode == -1
                ?? RakuAST::VarDeclaration::Implicit::BlockTopic.new(
                     :!parameter, :loop
                   )
                !! $mode == 2
                  ?? RakuAST::VarDeclaration::Implicit::BlockTopic.new(
                      :parameter(!self.signature), :required
                     )
                  !! $mode == 3
                    ?? RakuAST::VarDeclaration::Implicit::BlockTopic.new(
                         :required, :exception
                       )
                    !! nqp::null;

            nqp::push(@implicit,$declaration)
              unless nqp::isnull($declaration);
        }

        if self.IMPL-LANGUAGE-REVISION >= 3 && !$!no-implicit-match {
            nqp::push(
              @implicit,
              RakuAST::VarDeclaration::Implicit::BlockMatch.new(:name('$/'))
            ) unless self.IMPL-HAS-PARAMETER('$/');
        }

        elsif $!fresh-match {
            nqp::push(
              @implicit,
              RakuAST::VarDeclaration::Implicit::Special.new(:name('$/'))
            );
        }

        nqp::push(
          @implicit,
          RakuAST::VarDeclaration::Implicit::Special.new(:name('$!'))
        ) if $!fresh-exception;

        # Declare a parameter's type captures block-local, so they shadow
        # rather than rebind an outer same-named capture. A sub-signature can
        # declare captures too, so descend into it.
        my $signature := self.signature;
        $signature.IMPL-COLLECT-TYPE-CAPTURES(@implicit) if $signature;
        @implicit
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [
          RakuAST::Type::Setting.from-identifier('Code'),
          RakuAST::Type::Setting.from-identifier('&FATALIZE'),
        ]
    }

    method IMPL-FATALIZE() {
        nqp::atpos(self.get-implicit-lookups,1).resolution.compile-time-value
    }

    method IMPL-FATALIZE-RESOLVED() {
        nqp::atpos(self.get-implicit-lookups,1).is-resolved
    }

    method IMPL-IS-IN-METHOD() { $!is-in-method }

    method PERFORM-PARSE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        nqp::bindattr_i(self,RakuAST::Block,'$!is-in-method',1)
          if $resolver.find-attach-target('method');
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        # In case it's the default we created in the ctor.
        $!body.to-begin-time($resolver, $context);

        # Make sure that our placeholder signature has resolutions performed,
        # and that we don't produce a topic parameter.
        if (my $placeholder-signature := self.placeholder-signature) {
            $placeholder-signature.IMPL-BEGIN($resolver, $context);
            nqp::atpos(
              self.get-implicit-declarations,0
            ).set-parameter(False)
              if $!implicit-topic-mode > 0;
        }

        self.IMPL-STUB-PHASERS($resolver, $context);
        self.IMPL-STUB-CODE($resolver, $context);
        Nil
    }

    method PRODUCE-STUBBED-META-OBJECT(:$resolver, :$context) {
        nqp::create(Block);
    }

    method PRODUCE-META-OBJECT(:$resolver, :$context) {
        self.IMPL-PRODUCE-META-OBJECT
    }

    method IMPL-PRODUCE-META-OBJECT() {
        my $block := self.stubbed-meta-object;

        # Create block object and install signature. If it doesn't have one,
        # then we can create it based upon the implicit topic it may or may
        # not have.
        my $signature := self.signature || self.placeholder-signature;

        if $signature {
            my $meta := $signature.meta-object;
            nqp::bindattr($block,Code,'$!signature',$meta);
            nqp::bindattr($meta,Signature,'$!code',$block);
        }
        elsif $!implicit-topic-mode > 0 {
            my constant REQUIRED-TOPIC-PARAM := -> {
                my $param := nqp::create(Parameter);
                nqp::bindattr_s($param,Parameter,'$!variable_name','$_');
                nqp::bindattr(  $param,Parameter,'$!type',Mu);
                nqp::bindattr_i($param,Parameter,'$!flags',
                  nqp::const::SIG_ELEM_IS_RAW
                );
                $param
            }();
            my constant OPTIONAL-TOPIC-PARAM := -> {
                my $param := nqp::create(Parameter);
                nqp::bindattr_s($param,Parameter,'$!variable_name', '$_');
                nqp::bindattr(  $param,Parameter,'$!type', Mu);
                nqp::bindattr_i($param,Parameter,'$!flags',
                  nqp::const::SIG_ELEM_IS_RAW
                    +| nqp::const::SIG_ELEM_IS_OPTIONAL
                    +| nqp::const::SIG_ELEM_DEFAULT_FROM_OUTER
                );
                $param
            }();

            # The Parameter holds no per-block state and can be shared, but
            # each block needs its own Signature: the Binder's trial bind
            # invokes under the signature's $!code, so the backlink must
            # point at this block.
            my int $optional := $!implicit-topic-mode == 1;
            my $sig := nqp::create(Signature);
            nqp::bindattr($sig,Signature,'@!params',
              [$optional ?? OPTIONAL-TOPIC-PARAM !! REQUIRED-TOPIC-PARAM]
            );
            nqp::bindattr_i($sig,Signature,'$!arity',nqp::not_i($optional));
            nqp::bindattr(  $sig,Signature,'$!count',nqp::box_i(1, Int));
            nqp::bindattr(  $sig,Signature,'$!code',$block);

            nqp::bindattr($block,Code,'$!signature',$sig);
        }

        # Code.arity and Code.count read the signature unguarded, so a block
        # with neither gets an empty one.
        else {
            my $sig := nqp::create(Signature);
            nqp::bindattr(  $sig,Signature,'@!params',[]);
            nqp::bindattr_i($sig,Signature,'$!arity',0);
            nqp::bindattr(  $sig,Signature,'$!count',nqp::box_i(0,Int));
            nqp::bindattr(  $sig,Signature,'$!code',$block);

            nqp::bindattr($block,Code,'$!signature',$sig);
        }

        self.add-phasers-to-code-object($block);
        $block
    }

    # A block of one expression is a double closure when a WhateverCode is or
    # decides its value. When the block's value is only tested, a WhateverCode
    # it can return makes it one too.
    method IMPL-CHECK-DOUBLE-CLOSURE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context,
                           Bool :$tested
    ) {
        my $stmts := self.body.statement-list;
        if $stmts.IMPL-IS-SINGLE-EXPRESSION {
            my $expression := nqp::atpos($stmts.code-statements,0).expression;
            if self.IMPL-WHATEVERCODE-IN($expression, $tested ?? 1 !! 0) {

                # This sorry takes the place of the worry about a WhateverCode
                # that a short-circuit operator in the block tests first.
                $expression.visit-dfs(-> $node {
                    $node.IMPL-SUPERSEDE-FIRST-TESTED-WORRY
                      if nqp::istype($node, RakuAST::WhateverApplicable);
                    !nqp::istype($node, RakuAST::Code)
                });

                $resolver.build-exception('X::Syntax::Malformed',
                  :what('double closure; WhateverCode is already a closure without curlies, so either remove the curlies or use valid parameter syntax instead of *')
                )
            }
        }
    }

    # Whether a WhateverCode is or decides the value of the expression, or,
    # with $returned set, is any value the expression can take. A later operand
    # is returned or tested, or for the andthen family called as
    # IMPL-CALLS-OPERAND says.
    method IMPL-WHATEVERCODE-IN(
      RakuAST::Expression $expression,
                      int $returned
    ) {
        my constant LATER-OPERANDS := nqp::hash(
          'and',        'returned',
          'or',         'returned',
          'defined-or', 'returned',
          'xor',        'tested',
          'then',       'called',
        );
        my constant TESTED := nqp::hash('?|', 0, '?&', 0, '?^', 0);
        my constant BOOLIFIERS := nqp::hash(
          '?', 0, '!', 0, '?^', 0, 'so', 0, 'not', 0, 'Bool', 0
        );

        my $expr := self.IMPL-UNWRAP-PARENS($expression);
        return True if $expr.IMPL-PRIMED;

        # A boolifying prefix or method tests the value it is applied to.
        return self.IMPL-WHATEVERCODE-IN($expr.operand, 1)
          if nqp::istype($expr, RakuAST::ApplyPrefix)
          && nqp::istype((my $prefix := $expr.prefix),RakuAST::Prefix)
          && nqp::existskey(BOOLIFIERS,$prefix.operator)
            || nqp::istype($expr,RakuAST::ApplyPostfix)
            && nqp::istype((my $postfix := $expr.postfix),RakuAST::Call::Method)
            && (my $name := $postfix.name).is-identifier
            && nqp::existskey(BOOLIFIERS,$name.canonicalize)
            && !$postfix.args.has-args;

        # Ternary tests any of the 3 parts
        return self.IMPL-WHATEVERCODE-IN($expr.condition, 1)
          || $returned && (self.IMPL-WHATEVERCODE-IN($expr.then, 1)
                            || self.IMPL-WHATEVERCODE-IN($expr.else, 1)
                          ) if nqp::istype($expr,RakuAST::Ternary);

        my @operands := nqp::istype($expr,RakuAST::ApplyInfix)
          ?? [$expr.left, $expr.right]
          !! nqp::istype($expr,RakuAST::ApplyListInfix)
            ?? self.IMPL-UNWRAP-LIST($expr.operands)
            !! (return False);

        my $infix := $expr.infix.IMPL-UNBRACKETED;
        while nqp::istype($infix,RakuAST::MetaInfix::Reverse)
          || nqp::istype($infix,RakuAST::MetaInfix::Sequence) {
            if nqp::istype($infix,RakuAST::MetaInfix::Reverse) {
                my @reversed;
                nqp::unshift(@reversed,$_) for @operands;
                @operands := @reversed;
            }
            $infix := $infix.infix.IMPL-UNBRACKETED;
        }

        # XXX should be possible to do smarter
        if nqp::istype($infix,RakuAST::Infix) {
            my str $later := nqp::existskey(TESTED, $infix.operator)
              ?? 'tested'
              !! LATER-OPERANDS{$infix.IMPL-SHORT-CIRCUIT-KIND} // '';

            if $later {
                my int $last := nqp::elems(@operands) - 1;
                my int $i;

                for @operands {
                    my int $decides := $later eq 'tested'
                      || $i < $last
                      && !($i
                            && $later eq 'called'
                            && $infix.IMPL-CALLS-OPERAND($_)
                          );
                    my int $can-return := $returned
                      && ($later eq 'returned' || $later eq 'called'
                           && !$infix.IMPL-CALLS-OPERAND($_)
                         );
                    return True
                      if ($decides || $can-return)
                      && self.IMPL-WHATEVERCODE-IN($_, 1);
                    ++$i;
                }
            }
        }
        False
    }

    method IMPL-QAST-FORM-BLOCK(
      RakuAST::IMPL::QASTContext  $context,
                             str :$blocktype,
             RakuAST::Expression :$expression
    ) {
        self.IMPL-MAYBE-FATALIZE-QAST(
          self.IMPL-QAST-FORM-BLOCK-FOR-BODY(
            $context,
            self.IMPL-APPEND-SIGNATURE-RETURN(
              $context, $!body.IMPL-TO-QAST($context)
            ),
            :$blocktype,
            :$expression
          )
        )
    }

    method IMPL-QAST-FORM-BLOCK-FOR-BODY(
      RakuAST::IMPL::QASTContext  $context,
                              Mu  $body-qast,
                             str :$blocktype,
             RakuAST::Expression :$expression
    ) {
        my int $mode := $!implicit-topic-mode;

        # Form block with declarations.
        my $block := QAST::Block.new(
          self.IMPL-QAST-DECLS($context), :$blocktype
        );
        self.IMPL-ADD-LOWERED-DEBUG-MAPPINGS($block);

        # Compile body and, if needed, a signature, and set up arity and any
        # exception rethrow logic.
        my $signature := self.signature || self.placeholder-signature;
        if $signature {
            $block.push(
              self.IMPL-SET-NODE(
                $signature.IMPL-QAST-BINDINGS(
                  $context, :needs-full-binder(self.custom-args)
                )
              )
            );
            $block.custom_args(1) if self.custom-args;
            $block.arity($signature.arity);
            $block.annotate('count', $signature.count);
        }

        elsif $mode == 1 {
            $block.arity(0);
            $block.annotate('count', 1);
        }

        elsif $mode >= 2 {
            $block.arity(1);
            $block.annotate('count', 1);
        }

        $block.push(
          self.IMPL-WRAP-SCOPE-HANDLER-QAST(
            $context, $body-qast, :is-handler($mode == 3)
          )
        );

        self.add-phasers-handling-code($context, $block);
        $block
    }

    method IMPL-QAST-DECL-CODE(RakuAST::IMPL::QASTContext $context) {
        # Form the block itself and link it with the meta-object.
        self.IMPL-QAST-BLOCK($context, :blocktype<declaration_static>);
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context, :$immediate) {

        # The QAST compiler gives an immediate block correct closure
        # semantics itself, so unlike the branch below, no closure clone
        # of the code object is emitted. The meta-object is still linked:
        # constructs like &?BLOCK reach it through getcodeobj at run time.
        if $immediate {
            my $block :=
              self.IMPL-QAST-FORM-BLOCK($context, :blocktype<immediate>);
            self.IMPL-LINK-META-OBJECT($context, $block);
            $block
        }

        # Not immediate, but a frame-independent bare block statement
        # that runs inline, with no closure clone and no call.
        elsif self.bare-block && self.IMPL-FLATTEN-APPROVED {
            self.IMPL-QAST-FLATTENED($context)
        }

        # Not immediate, so already produced as a declaration above; just
        # closure clone it. Only invoke if it's a bare block.
        # Ensure the block is linked when our outer block gets cloned before
        # our IMPL-QAST-DECL-CODE is called.
        else {
            self.IMPL-QAST-BLOCK($context, :blocktype('declaration_static'));

            my $qast := self.IMPL-CLOSURE-QAST($context);
            self.bare-block
              ?? QAST::Op.new(:op<call>, $qast)
              !! $qast
        }
    }

    method IMPL-CAN-INTERPRET() { True }

    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx) {
        self.meta-object
    }
}

# A pointy block (-> $foo { ... }).
class RakuAST::PointyBlock
  is RakuAST::Block
{
    has RakuAST::Signature $.signature;

    method new(RakuAST::Signature :$signature,
                RakuAST::Blockoid :$body,
         RakuAST::Doc::Declarator :$WHY
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj, RakuAST::PointyBlock, '$!signature',
          $signature // RakuAST::Signature.new);
        nqp::bindattr($obj, RakuAST::Block, '$!body',
          $body // RakuAST::Blockoid.new);
        $obj.set-WHY($WHY);
        $obj
    }

    method replace-signature(RakuAST::Signature $new-signature) {
        nqp::bindattr(self,RakuAST::PointyBlock,'$!signature',$new-signature);
        Nil
    }

    method may-have-signature() { True }
    method bare-block() { False }

    method propagate-sink(Bool $is-sunk) {
        my $body-sunk := $is-sunk && !self.needs-result;
        self.set-nil-on-succeed() if $body-sunk;
        self.body.apply-sink($body-sunk);
        $!signature.apply-sink(True);
    }

    method visit-children(Code $visitor) {
        $visitor($!signature);
        my $placeholder-signature := self.placeholder-signature;
        $visitor($placeholder-signature)
          if nqp::isconcrete($placeholder-signature);
        $visitor(self.body);
        $visitor(self.WHY) if nqp::isconcrete(self.WHY);
    }

    # The single plain positional parameter, when the signature is
    # simple enough that binding a flattened invocation's argument to
    # the parameter's local matches what the call would have done: no
    # explicit type, no default, no where, no adverbs, no traits.
    method IMPL-FLATTEN-ARG-PARAMETER() {
        my @params := self.IMPL-UNWRAP-LIST($!signature.parameters);
        return nqp::null unless nqp::elems(@params) == 1;

        my $param := nqp::atpos(@params,0);
        return nqp::null
          if nqp::isconcrete($param.type)
          || nqp::isconcrete($param.default)
          || nqp::isconcrete($param.where)
          || nqp::isconcrete($param.array-shape)
          || nqp::isconcrete($param.sub-signature)
          || $param.optional
          || $param.invocant
          || $param.default-rw
          || $param.default-raw
          || nqp::not_i(nqp::eqaddr($param.slurpy,RakuAST::Parameter::Slurpy))
          || nqp::elems($param.IMPL-UNWRAP-LIST($param.names))
          || nqp::elems($param.IMPL-UNWRAP-LIST($param.traits));

        my $target := $param.target;
        nqp::istype($target, RakuAST::ParameterTarget::Var)
          && nqp::isconcrete(my $declaration := $target.declaration)
          && nqp::not_i(nqp::elems(
               $declaration.IMPL-UNWRAP-LIST($declaration.traits)
             ))
          ?? $param
          !! nqp::null
    }

    method IMPL-FLATTEN-ARG-DECLARATION() {
        my $param := self.IMPL-FLATTEN-ARG-PARAMETER;
        nqp::isnull($param) ?? nqp::null() !! $param.target.declaration
    }

    method IMPL-HAS-PARAMETER(Str $name) {
        $!signature.IMPL-HAS-PARAMETER($name)
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [
          RakuAST::Type::Setting.from-identifier('Callable'),
          RakuAST::Type::Setting.from-identifier('&FATALIZE'),
        ]
    }

    method IMPL-FATALIZE() {
        nqp::atpos(self.get-implicit-lookups,1).resolution.compile-time-value;
    }

    method PRODUCE-META-OBJECT(:$resolver, :$context) {
        my $block     := self.IMPL-PRODUCE-META-OBJECT();
        my $signature :=
          (self.signature || self.placeholder-signature).meta-object;

        if $signature.has_returns {
            my $Callable :=
              nqp::atpos(self.get-implicit-lookups,0).compile-time-value;

            # Parameterizations intern by argument identity, so a constant
            # return value would create a distinct Callable parameterization
            # and mixin type per literal. Use its type instead.
            my $returns := $signature.returns;
            $returns := nqp::what($returns) if nqp::isconcrete($returns);

            {
                CATCH { nqp::die($_) unless $*COMPILING_CORE_SETTING }
                $block.HOW.mixin(
                  $block,
                  $Callable.HOW.parameterize($Callable, $returns)
                );
            }
        }
        $block
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        # In case it's the default we created in the ctor.
        self.body.to-begin-time($resolver, $context);

        if (my $signature := $!signature) {
            $signature.set-parameters-initialized;
            $signature.PERFORM-PARSE($resolver, $context);
            self.add-generated-lexical-declaration($_)
              for $signature.IMPL-ENSURE-IMPLICITS($resolver, $context);
            $signature.to-begin-time($resolver, $context);
        }

        my $placeholder-signature := self.placeholder-signature;
        $placeholder-signature.to-begin-time($resolver, $context)
          if $placeholder-signature;

        self.IMPL-STUB-PHASERS($resolver, $context);
        self.IMPL-STUB-CODE($resolver, $context);
        Nil
    }

    method IMPL-WRAP-RETURN-HANDLER(
      RakuAST::IMPL::QASTContext $context,
                      QAST::Node $body
    ) {
        my $result    := $body;
        my $block     := self.compile-time-value;
        my $signature := nqp::getattr($block,Code,'$!signature');
        $context.ensure-sc($block);

        # Add return type check if needed.
        my $returns := nqp::ifnull($signature.returns,Mu);
        unless nqp::isconcrete($returns)
          || nqp::eqaddr($returns,Mu)
          || nqp::eqaddr($returns,Nil) {
            $context.ensure-sc($returns);
            $result := QAST::Op.new(:op<p6typecheckrv>,
              $result,
              QAST::WVal.new(:value($block)),
              QAST::WVal.new(:value(Nil))
            );
        }

        $result
    }

    method IMPL-QAST-FORM-BLOCK(
      RakuAST::IMPL::QASTContext  $context,
                             str :$blocktype,
             RakuAST::Expression :$expression
    ) {
        self.IMPL-MAYBE-FATALIZE-QAST(
          self.IMPL-QAST-FORM-BLOCK-FOR-BODY(
            $context,
            self.IMPL-WRAP-RETURN-HANDLER(
              $context,
              self.IMPL-APPEND-SIGNATURE-RETURN(
                $context, self.body.IMPL-TO-QAST($context)
              )
            ),
            :$blocktype,
            :$expression
          )
        )
    }
}

# Done by all kinds of Routine.
class RakuAST::Routine
  is RakuAST::Term
  does RakuAST::Declaration
  does RakuAST::LexicalScope
  does RakuAST::Code
  does RakuAST::PlaceholderParameterOwner
  does RakuAST::ScopePhaser
  does RakuAST::StubbyMeta
  does RakuAST::ImplicitDeclarations
  does RakuAST::ImplicitLookups
  does RakuAST::TraitTarget
  does RakuAST::Doc::DeclaratorTarget
  does RakuAST::BeginTime
  does RakuAST::Declaration::Mergeable
  does RakuAST::AttachTarget
{
    has RakuAST::Name      $.name;
    has RakuAST::Signature $.signature;
    has str                $!multiness;
    has RakuAST::Package   $!package;
    has RakuAST::Code      $!outer;
    has Bool               $.need-routine-variable;
    has Bool               $!replace-stub;
    has Bool               $!may-use-return;

    # The lexical a multi candidate's scope binds its closure to on entry.
    has str $!candidate-lexical;
    has int $!declared-by-evaluating-code;
    has int $!candidate-value-used;

    # Set when the `soft` pragma is in effect where the routine is declared.
    # The pragma promises the routine stays wrappable at run time, so no
    # inline info may be recorded for it. Captured at begin time because the
    # pragma is a scope property, and code generation, where the info is
    # recorded, no longer has the scope stack.
    has int $!in-soft-scope;

    method multiness() {
        my $multiness := $!multiness;
        nqp::isnull_s($multiness) ?? '' !! $multiness
    }

    method replace-name(RakuAST::Name $new-name) {
        nqp::bindattr(self, RakuAST::Routine, '$!name', $new-name);
        Nil
    }

    method replace-signature(RakuAST::Signature $new-signature) {
        nqp::bindattr(self, RakuAST::Routine, '$!signature', $new-signature);
        Nil
    }

    method set-replace-stub(Bool $replace-stub) {
        nqp::bindattr(self, RakuAST::Routine, '$!replace-stub', $replace-stub ?? True !! False);
    }

    method set-may-use-return(Bool $may-use-return) {
        nqp::bindattr(self, RakuAST::Routine, '$!may-use-return', $may-use-return ?? True !! False);
    }

    method declaration-kind() { 'routine' }
    method needs-sink-call() { False }
    method is-stub() { False }

    method attach-target-names() {
        self.IMPL-WRAP-LIST(['routine', 'block', 'also'])
    }

    method set-need-routine-variable() {
        nqp::bindattr(self, RakuAST::Routine, '$!need-routine-variable', True);
    }

    method set-value(Mu $value) {
        self.IMPL-SET-STUBBED-META-OBJECT($value);
        self.IMPL-SET-META-OBJECT($value);
    }

    method build-bind-exception(RakuAST::Resolver $resolver) {
        $resolver.build-exception('X::Bind::Rebind',
          :target(self.lexical-name)
        )
    }

    method lexical-name() {
        (my $name := self.name) ?? '&' ~ $name.canonicalize !! ''
    }

    method declaration-name() { self.name.canonicalize }

    method is-lexical(--> Bool) {
        my constant SCOPES := nqp::hash(
          'my', 0, 'state', 0, 'our', 0, 'unit', 0
        );
        nqp::existskey(SCOPES,self.scope)
    }

    method is-simple-lexical-declaration(--> Bool) {
        self.is-lexical
          && self.multiness ne 'multi'
          && self.multiness ne 'proto'
    }

    method generate-lookup() {
        if self.is-lexical {
            my $lookup := RakuAST::Var::Lexical.new(self.lexical-name);
            $lookup.set-resolution(self);
            $lookup
        }
        else {
            nqp::die(
              'Cannot generate lookup of a routine for scope ' ~ self.scope
            );
        }
    }

    method visit-children(Code $visitor) {
        $visitor($!name)      if nqp::isconcrete($!name);
        # must be before signature
        $visitor(self.WHY)    if nqp::isconcrete(self.WHY);
        $visitor($!signature) if nqp::isconcrete($!signature);
        self.visit-traits($visitor);
        self.IMPL-VISIT-HEADER($visitor);
        $visitor(self.body);
    }

    method IMPL-REBUILD-ELIGIBLE() { 1 }
    method IMPL-CAN-INTERPRET() { True }

    # A routine is not an operator unless it's a Sub with a special name
    method OPERATOR-CATEGORY() { '' }

    method IMPL-INTERPRET(RakuAST::IMPL::InterpContext $ctx) {
        self.meta-object
    }

    method PERFORM-PARSE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        my $package := $resolver.find-attach-target('package');
        nqp::bindattr(self,RakuAST::Routine,'$!package',
          $package // $resolver.global-package
        );
        my $block := $resolver.find-attach-target('block', :skip-first);
        nqp::bindattr(self,RakuAST::Routine,'$!outer',$block);
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [
          RakuAST::Type::Setting.from-identifier('Callable'),
          RakuAST::Type::Setting.from-identifier('&FATALIZE'),
        ]
    }

    method IMPL-FATALIZE() {
        nqp::atpos(self.get-implicit-lookups,1).resolution.compile-time-value
    }

    method PRODUCE-STUBBED-META-OBJECT(:$resolver, :$context) {
        nqp::create(self.IMPL-META-OBJECT-TYPE)
    }

    method PRODUCE-META-OBJECT(:$resolver, :$context) {
        my $routine   := self.stubbed-meta-object;
        my $signature :=
          (self.placeholder-signature || self.signature).meta-object;

        nqp::bindattr($routine,Code,'$!signature',$signature);
        nqp::bindattr($signature,Signature,'$!code',$routine);

        if $signature.has_returns {
            my $Callable :=
              nqp::atpos(self.get-implicit-lookups,0).compile-time-value;

            # Parameterizations intern by argument identity, so a constant
            # return value would create a distinct Callable parameterization
            # and mixin type per literal. Use its type instead.
            my $returns := $signature.returns;
            $returns := nqp::what($returns) if nqp::isconcrete($returns);
            {
                CATCH { nqp::die($_) unless $*COMPILING_CORE_SETTING }
                $routine.HOW.mixin(
                  $routine,
                  $Callable.HOW.parameterize($Callable, $returns)
                );
            }
        }

        nqp::bindattr($routine,Routine,'$!package',$!package.compile-time-value)
          if $!package;

        $routine.set_onlystar
          if nqp::istype(self.body,RakuAST::OnlyStar)
          && nqp::not_i(nqp::istype(self,RakuAST::RegexDeclaration));

        # Make sure that any operator-type and OperatorProperties are set
        # on the meta-object if it is an Operator.
        if (my str $category := self.OPERATOR-CATEGORY) {
            my str $sym := OperatorProperties.sym-for-name($!name.canonicalize);
            if (my $properties := OperatorProperties."$category"($sym)) {
                nqp::bindattr_s($routine,Operator,'$!category',$category);
                nqp::bindattr($routine,Operator,'$!properties',$properties);
            }
        }

        self.add-phasers-to-code-object($routine);

        $routine
    }

    method PERFORM-BEGIN(RakuAST::Resolver $resolver, RakuAST::IMPL::QASTContext $context) {
        nqp::bindattr_i(self, RakuAST::Routine, '$!in-soft-scope', 1)
            if self.IMPL-IN-SOFT-SCOPE($resolver);
        self.body.to-begin-time($resolver, $context); # In case it's the default created in the ctor.

        # Make sure that our placeholder signature has resolutions performed.
        my $placeholder-signature := self.placeholder-signature;
        if $placeholder-signature {
            $placeholder-signature.PERFORM-PARSE($resolver, $context);
            self.add-generated-lexical-declaration($_) for $placeholder-signature.IMPL-ENSURE-IMPLICITS($resolver, $context);
            $placeholder-signature.to-begin-time($resolver, $context);
        }

        unless $placeholder-signature || $!signature {
            nqp::bindattr(self, RakuAST::Routine, '$!signature', RakuAST::Signature.new);
        }

        # Make sure that our signature has resolutions performed.
        if $!signature {
            $!signature.set-parameters-initialized;
            $!signature.set-default-type(
                RakuAST::Type::Setting.from-identifier(
                  'Any'
                ).to-begin-time($resolver, $context)
            ) unless nqp::istype(self, RakuAST::RoleBody);
            $!signature.PERFORM-PARSE($resolver, $context);
            self.add-generated-lexical-declaration($_) for $!signature.IMPL-ENSURE-IMPLICITS($resolver, $context);
            $!signature.to-begin-time($resolver, $context);
        }

        my $routine := self.meta-object;
        if $!package && self.lexical-name && self.scope eq 'our' && self.multiness ne 'multi' {

            my $stash := $!package.stubbed-meta-object.WHO;

            if nqp::existskey($stash, self.lexical-name) {
                self.add-sorry:
                    $resolver.build-exception: 'X::Redeclaration', :symbol(self.lexical-name);
            }

            $stash{self.lexical-name} := $routine;
        }

        if self.multiness eq 'multi' && self.name {
            my $name := '&' ~ self.name.canonicalize;
            my $proto := $resolver.resolve-lexical($name, :current-scope-only);
            if $proto && nqp::can($proto.compile-time-value, 'is_dispatcher') && $proto.compile-time-value.is_dispatcher {
                $proto := $proto.compile-time-value;
            }
            else {
                unless self.scope eq '' || self.scope eq 'my' {
                    $resolver.build-exception('X::Declaration::Scope::Multi', scope => self.scope, declaration => 'multi').throw;
                }

                my $scope := $resolver.current-scope;

                if (   ($proto := $resolver.resolve-lexical-constant($name))
                    || ($proto := $resolver.resolve-lexical-constant-in-outer($name))
                   ) && nqp::can($proto.compile-time-value, 'is_dispatcher') && $proto.compile-time-value.is_dispatcher
                {
                    $proto := $proto.compile-time-value.derive_dispatcher;
                    $scope.add-generated-lexical-declaration(
                        RakuAST::VarDeclaration::Implicit::Constant.new(:$name, :value($proto))
                    );
                }
                else {
                    my $proto-ast := RakuAST::Sub.new(
                        :scope<my>,
                        :name(self.name),
                        :signature(RakuAST::Signature.new(
                            :parameters([
                                RakuAST::Parameter.new(
                                    :slurpy(RakuAST::Parameter::Slurpy::Capture),
                                )
                            ]),
                        )),
                        :body(RakuAST::OnlyStar.new),
                        :multiness<proto>,
                    );

                    $proto-ast.ensure-begin-performed($resolver, $context);
                    $proto := $proto-ast.meta-object;

                    $resolver.declare-lexical($proto-ast) if nqp::istype($resolver, RakuAST::Resolver::Compile);
                    $scope.add-generated-lexical-declaration(
                        RakuAST::VarDeclaration::Implicit::Block.new(:block($proto-ast))
                    );
                }
            }
            $proto.add_dispatchee($routine);
        }
        elsif self.multiness eq 'proto' {
            nqp::bindattr($routine, Routine, '@!dispatchees', []);
            $resolver.current-scope.add-generated-lexical-declaration(self);
        }

        self.IMPL-STUB-PHASERS($resolver, $context);

        my $stub := self.IMPL-STUB-CODE($resolver, $context);
        nqp::setcodename($stub, $!name.canonicalize) if $!name;

        self.meta-object.set_yada if self.is-stub;

        self.IMPL-DOCUMENT-AT-BEGIN;

        # Apply any traits, with the routine's own scope visible: a trait
        # argument can declare into it, as in `is memoized(my %h)`.
        $resolver.push-scope(self);
        self.apply-traits($resolver, $context, self);
        $resolver.pop-scope();
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.add-trait-sorries;

        self.IMPL-CHECK-DECLARATIONS($resolver, $context);

        my str $multiness := $!multiness;
        self.add-sorry(
          $resolver.build-exception('X::Anon::Multi',
            :$multiness, :routine-type(self.declaration-kind)
          )
        ) if $multiness && !$!name;

        if $multiness eq 'proto' {
            my $meta-object := self.meta-object;
            $meta-object.sort_dispatchees
              if nqp::can($meta-object,'sort_dispatchees');
        }
    }

    method PRODUCE-IMPLICIT-DECLARATIONS() {
        my int $slash :=
          my int $exclamation-mark :=
            my int $underscore :=
              my int $cursor := 1;

        my @declarations;
        my $signature := $!signature;
        if $signature {
            my $implicit-invocant := $signature.implicit-invocant;
            if $implicit-invocant {
                nqp::push(@declarations,$_)
                  for self.IMPL-UNWRAP-LIST($implicit-invocant.type-captures);
            }

            for self.IMPL-UNWRAP-LIST($signature.parameters) {
                if $_.target {
                    my str $name := $_.target.lexical-name;
                    $slash := 0            if $name eq '$/';
                    $exclamation-mark := 0 if $name eq '$!';
                    $underscore := 0       if $name eq '$_';
                }
            }
            $signature.IMPL-COLLECT-TYPE-CAPTURES(@declarations);

            # A special variable bound inside a sub-signature, such as the
            # $_ in `(:value($_))`, is not a top-level parameter, so catch
            # it too.
            $slash := 0
              if $slash && $signature.IMPL-HAS-PARAMETER('$/');
            $exclamation-mark := 0
              if $exclamation-mark && $signature.IMPL-HAS-PARAMETER('$!');
            $underscore := 0
              if $underscore && $signature.IMPL-HAS-PARAMETER('$_');
        }

        # An onlystar body only ever runs the dispatcher, so it has no use
        # for the special variables. A regex declaration's {*} instead calls
        # the proto regex machinery, which does need them.
        $slash := $exclamation-mark := $underscore := $cursor := 0
          if nqp::istype(self.body,RakuAST::OnlyStar)
          && nqp::not_i(nqp::istype(self,RakuAST::RegexDeclaration));

        nqp::push(
          @declarations,
          RakuAST::VarDeclaration::Implicit::Special.new(:name('$/'))
        ) if $slash;
        nqp::push(
          @declarations,
          RakuAST::VarDeclaration::Implicit::Special.new(:name('$!'))
        ) if $exclamation-mark;
        nqp::push(
          @declarations,
          RakuAST::VarDeclaration::Implicit::Special.new(:name('$_'))
        ) if $underscore;
        nqp::push(
          @declarations,
          RakuAST::VarDeclaration::Implicit::Routine.new
        ) if $!need-routine-variable;
        nqp::push(
          @declarations,
          RakuAST::VarDeclaration::Implicit::Cursor.new
        ) if $cursor;

        @declarations
    }

    method IMPL-HAS-PARAMETER(Str $name) {
        $!signature && $!signature.IMPL-HAS-PARAMETER($name)
    }

    # The implicit self declaration of this routine, or null for a
    # routine without one.
    method IMPL-SELF-DECLARATION() {
        if nqp::istype(self,RakuAST::ImplicitDeclarations) {
            for self.IMPL-UNWRAP-LIST(self.get-implicit-declarations) {
                return $_
                  if nqp::istype($_,RakuAST::VarDeclaration::Implicit::Self);
            }
        }
        nqp::null
    }

    method IMPL-QAST-FORM-BLOCK(
      RakuAST::IMPL::QASTContext  $context,
                             str :$blocktype,
             RakuAST::Expression :$expression
    ) {
        # RegexThunk needs the body compiled first
        my $body := self.IMPL-COMPILE-BODY($context);

        my $block := self.IMPL-SET-NODE(
          QAST::Block.new(
            self.IMPL-QAST-DECLS($context),
            # XXX not sure why, but self.lexical-name make tests fail
            :name(self.name ?? self.name.canonicalize !! ''),
            :blocktype<declaration_static>
          ),
          :key
        );
        self.IMPL-ADD-LOWERED-DEBUG-MAPPINGS($block);

        my $signature := self.placeholder-signature || $!signature;

        $block.push(
          self.IMPL-SET-NODE(
            $signature.IMPL-QAST-BINDINGS(
              $context,
              :needs-full-binder(self.custom-args),
              :multi(self.multiness eq 'multi'),
              :invocant-decl(self.IMPL-SELF-DECLARATION)
            )
          )
        );
        $block.custom_args(1) if self.custom-args;
        $block.arity($signature.arity);
        $block.annotate('count', $signature.count);
        $block.push($body);

        self.add-phasers-handling-code($context, $block);
        my $formed := self.IMPL-MAYBE-FATALIZE-QAST($block);
        self.IMPL-MAYBE-SET-INLINE-INFO($formed);
        $formed
    }

    # A named sub whose body reduces to a tree of inlinable ops over its
    # parameters records that tree on its code object, with each parameter
    # use replaced by a positional placeholder. A caller that decides the
    # dispatch at compile time splices the tree in place of the call, with
    # the argument code standing in for the placeholders. Substituting
    # argument code for a parameter is only identity-preserving when the
    # binding is: every parameter must be native, required, positional, and
    # by-value, with no constraints beyond its type. The routine itself must
    # be a plain one: a custom invocation protocol, phasers, or the `soft`
    # pragma's wrappability promise all keep the call.
    method IMPL-MAYBE-SET-INLINE-INFO(Mu $block) {
        return Nil unless nqp::istype(self,RakuAST::Sub)
            && self.name
            && nqp::not_i($!in-soft-scope);

        my $code := self.meta-object;
        return Nil
          if nqp::not_i(nqp::isconcrete($code))
          || nqp::can($code,'CALL-ME')
          || (nqp::can($code,'soft') && $code.soft)
          || nqp::isconcrete(nqp::getattr($code,Block,'$!phasers'))
          || nqp::isne_i($block.elems,3);

        my $signature := nqp::getattr($code,Code,'$!signature');
        my @params    := nqp::getattr($signature,Signature,'@!params');
        my int $n     := nqp::elems(@params);
        return Nil unless $n;

        my %placeholders;
        my int $i := -1;
        while nqp::islt_i(++$i,$n) {
            my $param := nqp::atpos(@params, $i);

            # Only a full-width signed int, full-width num, or str parameter
            # binds any argument the trial bind accepts unchanged. An
            # unsigned or narrower native wraps or truncates on binding,
            # which argument code standing in for the parameter would skip.
            my $param-type := nqp::getattr($param,Parameter,'$!type');
            return Nil
              unless nqp::objprimspec($param-type)
              # Note: native str also returns 64 for primbits
              && nqp::iseq_i(nqp::objprimbits($param-type),64);

            return Nil
              if nqp::getattr_i($param,Parameter,'$!flags')
                   +& (nqp::const::SIG_ELEM_IS_OPTIONAL
                        +| nqp::const::SIG_ELEM_IS_COPY
                        +| nqp::const::SIG_ELEM_BIND_PRIVATE_ATTR
                        +| nqp::const::SIG_ELEM_BIND_PUBLIC_ATTR
                      );

            return Nil
              if nqp::isconcrete(
                   nqp::getattr($param,Parameter,'@!named_names')
                 )
              || nqp::isconcrete(
                   nqp::getattr($param,Parameter,'@!type_captures')
                 )
              || nqp::isconcrete(
                   nqp::getattr($param,Parameter,'@!post_constraints')
                 )
              || nqp::isconcrete(
                   nqp::getattr($param,Parameter,'$!sub_signature')
                 )
              || nqp::isconcrete(
                   nqp::getattr($param,Parameter,'$!default_value')
                 )
              || nqp::isconcrete(
                   nqp::getattr($param, Parameter, '$!signature_constraint')
                 );

            my str $name := nqp::getattr_s($param,Parameter,'$!variable_name');
            nqp::bindkey(
              %placeholders,$name,QAST::InlinePlaceholder.new(:position($i))
            ) if $name;
        }

        # The block's declarations may hold only the implicits a routine
        # always gets and the parameters themselves. Anything else, and in
        # particular any nested block, means the body depends on its frame.
        for nqp::atpos($block.list,0).list {
            if nqp::istype($_,QAST::Var) && $_.scope eq 'lexical' {
                my constant OKS := nqp::hash(
                  '$_', 0, '$/', 0, '$!', 0, '$¢', 0, '$*DISPATCHER', 0
                );
                my str $name := $_.name;
                return Nil
                  unless nqp::existskey(OKS,$name)
                      || nqp::existskey(%placeholders,$name);
            }
            elsif nqp::istype($_,QAST::Block) {
                return Nil;
            }
            elsif (nqp::istype($_,QAST::Stmt) || nqp::istype($_,QAST::Stmts))
              && $_.elems
              && nqp::istype(nqp::atpos($_.list,0),QAST::Block) {
                return Nil;
            }
        }

        # A body that spliced other routines' inline info is itself a
        # candidate, so trees can compound through chains of small helpers.
        # The node budget bounds that growth: a routine whose body walk
        # exceeds it keeps the call, and the amount of code any single
        # call site can splice stays small.
        my $info;
        my int $walked;
        my @budget := [64];
        try {
            $info := self.IMPL-INLINE-INFO-NODE($block.list[2], %placeholders, @budget);
            $walked := 1;
        }
        if $walked && nqp::istype($info, QAST::Node) {
            self.note("INLINE-INFO ", self.name.canonicalize)
                if nqp::existskey(nqp::getenvhash(), 'RAKUDO_INLINE_DEBUG');
            nqp::bindattr($code, Routine, '$!inline_info', $info);
        }
        Nil
    }

    method IMPL-INLINE-INFO-CLEAR(Mu $node) {
        $node.node(nqp::null());
        $node.clear_annotations();
        $node
    }

    # Rebuild a body node as inline info, dying when the body is not
    # expressible independent of its frame: only literal values, object
    # references other than pseudo-stashes, inlinable ops, statement and
    # want wrappers, and parameter reads, which become placeholders, can
    # appear. Source locations and annotations are stripped from the
    # copies, as they describe the routine, not the call site the tree
    # will be spliced into.
    method IMPL-INLINE-INFO-NODE(Mu $node, %placeholders, @budget) {
        my int $budget := nqp::atpos(@budget,0) - 1;
        nqp::bindpos(@budget,0,$budget);
        nqp::die('Body too large to inline') if $budget < 0;

        if nqp::istype($node,QAST::IVal)
          || nqp::istype($node,QAST::SVal)
          || nqp::istype($node, QAST::NVal) {
            $node.node
              ?? self.IMPL-INLINE-INFO-CLEAR($node.shallow_clone)
              !! $node
        }

        elsif nqp::istype($node,QAST::WVal) {
            nqp::die('Routines using pseudo-stashes are not inlinable')
                if $node.value.HOW.name($node.value) eq 'PseudoStash';
            $node.node
              ?? self.IMPL-INLINE-INFO-CLEAR($node.shallow_clone)
              !! $node
        }
        elsif nqp::istype($node,QAST::Op) {
            nqp::die('Non-inlinable op encountered')
                unless nqp::getcomp('QAST').operations.is_inlinable(
                         'Raku', $node.op
                       );

            my $replacement := $node.shallow_clone;
            my @replacements := $replacement.list;

            my @infos := $node.list;
            my int $n := nqp::elems(@infos);
            my int $i := -1;
            nqp::while(
              nqp::islt_i(++$i,$n),
              nqp::bindpos(@replacements,$i,
                self.IMPL-INLINE-INFO-NODE(
                  nqp::atpos(@infos,$i), %placeholders, @budget
                )
              )
            );
            self.IMPL-INLINE-INFO-CLEAR($replacement)
        }

        elsif nqp::istype($node,QAST::Var)
          && ($node.scope eq 'lexical' || $node.scope eq '') {
            nqp::die('Cannot inline with non-argument variables')
              unless my $replacement := nqp::atkey(%placeholders,$node.name);

            if $node.named || $node.flat {
                $replacement := $replacement.shallow_clone;
                $replacement.named($node.named) if $node.named;
                $replacement.flat($node.flat)   if $node.flat;
            }
            $replacement
        }

        elsif nqp::istype($node,QAST::Stmt) || nqp::istype($node,QAST::Stmts) {
            my $replacement  := $node.shallow_clone;
            my @replacements := $replacement.list;

            my @infos := $node.list;
            my int $n := nqp::elems(@infos);
            my int $i := -1;
            nqp::while(
              nqp::islt_i(++$i,$n),
              nqp::bindpos(@replacements,$i,
                self.IMPL-INLINE-INFO-NODE(
                  nqp::atpos(@infos,$i), %placeholders, @budget
                )
              )
            );
            self.IMPL-INLINE-INFO-CLEAR($replacement)
        }
        elsif nqp::istype($node, QAST::Want) {
            my $replacement := $node.shallow_clone;
            my @replacements := $replacement.list;

            my @infos := $node.list;
            my int $n := nqp::elems(@infos);
            my int $i := -2;
            nqp::while(
              nqp::islt_i(($i := $i + 2),$n),
              nqp::bindpos(@replacements,$i,
                self.IMPL-INLINE-INFO-NODE(
                  nqp::atpos(@infos,$i), %placeholders, @budget
                )
              )
            );
            self.IMPL-INLINE-INFO-CLEAR($replacement)
        }
        else {
            nqp::die('Unhandled node type; will not inline')
        }
    }

    method IMPL-COMPILE-BODY(RakuAST::IMPL::QASTContext $context) {
        nqp::die('RakuAST::Routine subclass must implement IMPL-COMPILE-BODY')
    }

    # Set by the optimize pass, allowing the return decontainerization to be
    # skipped when the body's result is provably container-free.
    has int $!elide-return-decont;

    method IMPL-SET-ELIDE-RETURN-DECONT() {
        nqp::bindattr_i(self, RakuAST::Routine, '$!elide-return-decont', 1)
    }

    # The op to decontainerize the fall-through return value with: the given
    # full one, a plain native decont for a native assignment result, or none
    # when the result is provably container-free: a boolification, a native
    # or bigint operation, a native variable read (downgraded here from a
    # reference to a plain read, which boxes a fresh value), the invocant, or
    # an uncontainerized constant. Descends statement wrappers to the node
    # whose value is the body's. An explicit return does not pass through
    # this op either way, so only the fall-through value is at stake.
    method IMPL-RETURN-DECONT-OP(Mu $body, str $full) {
        my $node := $body;
        while nqp::istype($node,QAST::Stmts) || nqp::istype($node,QAST::Stmt) {
            my int $n := $node.elems;
            return $full unless $n;

            my $rc := $node.resultchild;
            $node := nqp::atpos($node,nqp::defined($rc) ?? $rc !! $n - 1);
        }

        $node := nqp::atpos($node,0)
          if nqp::istype($node,QAST::Want)
          && $node.elems;

        if nqp::istype($node,QAST::Op) {
            my constant ACCEPTED := nqp::hash(
              'assign_i', 'decont_i',
              'assign_n', 'decont_n',
              'assign_s', 'decont_s',
              'assign_u', 'decont_u',
              'hllbool',  ''
            );
            my constant NATIVES := nqp::hash(
              '_i', '', '_n', '', '_s', '', '_u', ''
            );

            my str $op := $node.op;
            my $decont := nqp::ifnull(
              nqp::atkey(ACCEPTED,$op),
              nqp::ifnull(
                nqp::atkey(NATIVES,nqp::substr($op,-2)),
                nqp::if(
                  nqp::eqat($op,'I',-1),
                  '',
                  nqp::null
                )
              )
            );
            return $decont unless nqp::isnull($decont);
        }

        elsif nqp::istype($node,QAST::Var) {
            my str $scope := $node.scope;
            if $scope eq 'lexicalref' {
                $node.scope('lexical');
                return '';
            }
            elsif $scope eq 'attributeref' {
                $node.scope('attribute');
                return '';
            }
            elsif $scope eq 'lexical' && $node.name eq 'self' {
                return '';
            }
            elsif $scope eq 'local' {
                my $self-decl := self.IMPL-SELF-DECLARATION;
                return ''
                  if nqp::isconcrete($self-decl)
                  && $node.name eq $self-decl.IMPL-LOWERED-LOCAL-NAME;
            }
        }

        elsif nqp::istype($node,QAST::WVal) {
            return '' unless nqp::iscont($node.value);
        }

        elsif nqp::istype($node,QAST::IVal)
          || nqp::istype($node,QAST::NVal)
          || nqp::istype($node,QAST::SVal) {
            return '';
        }
        $full
    }

    method IMPL-WRAP-RETURN-HANDLER(
      RakuAST::IMPL::QASTContext $context,
                      QAST::Node $body
    ) {
        my $result    := $body;
        my $routine   := self.compile-time-value;
        my $signature := nqp::getattr($routine,Code,'$!signature');
        $context.ensure-sc($routine);

        # Add return exception and decont handler if needed.
        my str $decont-rv-op := $context.lang-version lt 'd'
          && $context.is-moar
          ?? 'p6decontrv_6c'
          !! 'p6decontrv';

        # A native return coerces the value the routine ends with, unless
        # that value is already native, or is a Nil or a Failure, which
        # every return type lets through.
        my int $native-return := nqp::objprimspec($signature.returns);
        my $readonly := !$routine.rw;

        if $native-return && $readonly {
            my str $deref := self.IMPL-RETURN-NATIVE-DEREF($body);
            if $deref {
                $result := QAST::Op.new(:op($deref), $result);
            }
            elsif !self.IMPL-RETURN-IS-NATIVE($body, $native-return) {
                $result := self.IMPL-NATIVE-RETURN-QAST(
                  $context, $routine, $native-return, $body
                );
            }
        }

        elsif $readonly {
            my str $decont-op := $!elide-return-decont
              ?? self.IMPL-RETURN-DECONT-OP($body, $decont-rv-op)
              !! $decont-rv-op;
            if $decont-op eq $decont-rv-op {
                $result := QAST::Op.new(:op($decont-rv-op),
                  QAST::WVal.new(:value($routine)), $result
                );
            }
            elsif $decont-op {
                $result := QAST::Op.new(:op($decont-op), $result);
            }
        }

        if $!may-use-return {
            my $payload := QAST::Op.new(:op<lastexpayload>);
            $payload := self.IMPL-NATIVE-RETURN-QAST(
              $context, $routine, $native-return, $payload
            ) if $native-return && $readonly;

            $result := QAST::Op.new(:op<handlepayload>,
              $result,
              'RETURN', $payload
            );
        }

        # Add return type check if needed.
        my $returns := nqp::ifnull($signature.returns,Mu);
        unless nqp::eqaddr($returns,Mu)
          || nqp::eqaddr($returns,Nil)
          || nqp::isconcrete($returns) {
            $context.ensure-sc($returns);
            $result := QAST::Op.new(:op<p6typecheckrv>,
              $result,
              QAST::WVal.new(:value($routine)),
              QAST::WVal.new(:value(Nil))
            );
        }

        $result
    }

    # The value a body ends with, past the statement wrappers around it
    # and past the return check an inlined routine brought along.
    method IMPL-RETURN-VALUE-NODE(Mu $body) {
        my $node := $body;
        while 1 {
            if nqp::istype($node,QAST::Stmts) || nqp::istype($node,QAST::Stmt) {
                my int $n := $node.elems;
                return nqp::null unless $n;
                my $rc := $node.resultchild;
                $node := nqp::atpos($node,nqp::defined($rc) ?? $rc !! $n - 1);
            }
            elsif nqp::istype($node,QAST::Op) && $node.op eq 'p6typecheckrv' {
                $node := nqp::atpos($node,0);
            }
            else {
                return $node;
            }
        }
    }

    # The op that reads the native value out of a body ending in a native
    # assignment, which yields the container it stored into, or the empty
    # string for any other body.
    method IMPL-RETURN-NATIVE-DEREF(Mu $body) {
        my constant DECONT := nqp::hash(
          'assign_i', 'decont_i',
          'assign_n', 'decont_n',
          'assign_s', 'decont_s',
          'assign_u', 'decont_u'
        );

        my $node := self.IMPL-RETURN-VALUE-NODE($body);
        nqp::if(
          nqp::istype($node,QAST::Op),
          nqp::ifnull(nqp::atkey(DECONT,$node.op),''),
          ''
        )
    }

    # Whether the value a body ends with is already in the native form of
    # the return, so a native return has nothing to coerce.
    method IMPL-RETURN-IS-NATIVE(Mu $body, int $primspec) {
        my constant WANTS := nqp::list_s(
          '', 'Ii', 'Nn', 'Ss', 'Ii', 'Ii', 'Ii', 'Ii', 'Ii', 'Ii', 'Ii'
        );

        my $node := self.IMPL-RETURN-VALUE-NODE($body);
        if nqp::isnull($node) {
            0
        }

        elsif nqp::istype($node,QAST::Want) {
            my str $want := nqp::atpos_s(WANTS,$primspec);
            my int $i := 1;
            my int $n := nqp::elems($node.list);

            nqp::while(
              nqp::islt_i($i,$n)
                && nqp::isne_s(nqp::atpos($node,$i),$want),
              ($i := $i + 2)
            );
            nqp::islt_i($i,$n)
        }

        elsif nqp::istype($node,QAST::Op) {
            my str $op := nqp::substr($node.op,-2);
            nqp::iseq_i($primspec,2)
              ?? nqp::iseq_s($op,'_n')
              !! nqp::iseq_i($primspec,3)
                ?? nqp::iseq_s($op,'_s')
                !! nqp::iseq_s($op,'_i') || nqp::iseq_s($op,'_u')
        }

        elsif nqp::istype($node, QAST::Var) {
            my int $have := nqp::objprimspec($node.returns);
            if $primspec == 2 || $primspec == 3
              ?? $have == $primspec
              !! $have == 1 || $have == 10 {
                # A reference to the variable would hand out the variable
                # itself, so the return reads its value.
                my str $scope := $node.scope;
                $node.scope('lexical')   if $scope eq 'lexicalref';
                $node.scope('attribute') if $scope eq 'attributeref';
                1
            }
            else {
                0
            }
        }
        else {
            nqp::iseq_i($primspec,2)
              ?? nqp::istype($node,QAST::NVal)
              !! nqp::iseq_i($primspec,3)
                ?? nqp::istype($node,QAST::SVal)
                !! nqp::istype($node,QAST::IVal)
        }
    }

    # The value coerced to the routine's native return. Anything but a concrete
    # instance of its box type goes through raku-rv-native. An unsigned value
    # is boxed as the signed kind, as a native return reaching a caller is.
    method IMPL-NATIVE-RETURN-QAST(
      RakuAST::IMPL::QASTContext $context,
                              Mu $routine,
                             int $primspec,
                              Mu $value
    ) {
        my constant UNBOXES := nqp::list_s(
          '', 'unbox_i', 'unbox_n', 'unbox_s', 'unbox_i', 'unbox_i',
          'unbox_i', 'unbox_i', 'unbox_i', 'unbox_i', 'unbox_u'
        );
        my constant TYPES := nqp::list(
          Mu, Int, Num, Str, Int, Int, Int, Int, Int, Int, Int
        );

        my str $name := QAST::Node.unique('native_rv');
        my $coerced  := QAST::Op.new(:op(nqp::atpos_s(UNBOXES,$primspec)),
          QAST::Var.new(:$name, :scope<local>)
        );
        $coerced := QAST::Op.new(:op<box_i>,
          $coerced,
          QAST::WVal.new(:value(Int))
        ) if $primspec == 10;

        my $returns := nqp::getattr($routine,Code,'$!signature').returns;
        $context.ensure-sc($returns);
        QAST::Stmts.new(
          QAST::Op.new(:op<bind>,
            QAST::Var.new(:$name, :scope<local>, :decl<var>),
            QAST::Op.new(:op<decont>, $value)
          ),
          QAST::Op.new(:op<if>,
            QAST::Op.new( :op<if>,
              QAST::Op.new(:op<isconcrete>,
                QAST::Var.new(:$name, :scope<local>)
              ),
              QAST::Op.new(:op<istype>,
                QAST::Var.new(:$name, :scope<local>),
                QAST::WVal.new(:value(nqp::atpos(TYPES,$primspec)))
              )
            ),
            $coerced,
            QAST::Op.new(:op<dispatch>,
              QAST::SVal.new(:value<raku-rv-native>),
              QAST::Var.new(:$name, :scope<local>),
              QAST::WVal.new(:value($returns))
            )
          )
        )
    }

    method IMPL-QAST-DECL-CODE(RakuAST::IMPL::QASTContext $context) {
        # Form the QAST block itself and link it with the meta-object.
        my $block := self.IMPL-QAST-BLOCK($context);

        # Set a name, if there is one.
        $block.name($!name.canonicalize) if $!name;

        my str $name      := self.lexical-name;
        my str $scope     := self.scope;
        my str $multiness := self.multiness;

        if $name
          && ($scope eq 'our' || $scope eq 'unit')
          && $multiness ne 'multi' {
            my $stmts := self.IMPL-SET-NODE(QAST::Stmts.new, :key);
            $stmts.push($block);
            $stmts.push(
              QAST::Op.new(:op<bindkey>,
                QAST::Op.new(:op<who>,
                  QAST::WVal.new(:value($!package.meta-object))
                ),
                QAST::SVal.new(:value($name)),
                QAST::Var.new(:$name, :scope<lexical>)
              )
            );
            $stmts
        }

        # A multi candidate's placement in the enclosing block is where its do
        # gets bound to the running compilation and where each entry takes its
        # closure, keeping a clone in a lexical of its own for a value it gives.
        elsif $multiness eq 'multi' {
            my $stmts := QAST::Stmts.new($block);
            my $value := self.meta-object;
            if $!outer {
                $context.ensure-sc($value);
                $stmts.push(
                  QAST::Var.new(:name(self.IMPL-CANDIDATE-LEXICAL),
                    :scope<lexical>, :decl<static>, :$value
                  )
                ) if self.IMPL-CANDIDATE-VALUE-USED;
                $stmts.push(self.IMPL-QAST-ENTRY-CLOSURE($context));
            }
            elsif self.IMPL-DYNAMICALLY-COMPILED
              && !$context.is-precompilation-mode {
                $stmts.push(self.IMPL-DYNAMIC-DO-REBIND-QAST($context));
            }
            $stmts
        }

        else {
            $block
        }
    }

    # A routine in a default or where of a signature literal, whose block the
    # binder does not enter, so the code evaluating the routine declares it and
    # takes its closure.
    method IMPL-SET-DECLARED-BY-EVALUATING-CODE() {
        nqp::bindattr_i(self,RakuAST::Routine,
          '$!declared-by-evaluating-code',1
        );
        Nil
    }

    # The closure the scope declaring the routine takes on each entry. A default
    # or where holding the routine takes it too, over the frame being bound,
    # which is the current frame or one of its callers.
    method IMPL-QAST-ENTRY-CLOSURE(
      RakuAST::IMPL::QASTContext  $context,
                            Bool :$callers) {
        if self.multiness eq 'multi' {
            my $value := self.meta-object;
            $context.ensure-sc($value);
            my $stmts := QAST::Stmts.new;
            $stmts.push(self.IMPL-DYNAMIC-DO-REBIND-QAST($context))
              if self.IMPL-DYNAMICALLY-COMPILED
              && !$context.is-precompilation-mode;

            $stmts.push(
              QAST::Op.new(
                :op($callers ?? 'p6capturelexwhere' !! 'p6capturelex'),
                QAST::WVal.new(:$value)
              )
            );

            $stmts.push(
              QAST::Op.new(:op<bind>,
                QAST::Var.new(:name(self.IMPL-CANDIDATE-LEXICAL),
                  :scope<lexical>
                ),
                QAST::Op.new(:op<callmethod>, :name<clone>,
                  QAST::WVal.new(:$value)
                )
              )
            ) if self.IMPL-CANDIDATE-VALUE-USED;

            $stmts
        }
        else {
            QAST::Op.new(:op<bind>,
              QAST::Var.new(:name(self.lexical-name), :scope<lexical>),
              self.IMPL-CLOSURE-QAST($context, :$callers)
            )
        }
    }

    # Whether a scope takes the closure of the routine on each entry.
    method IMPL-TAKES-ENTRY-CLOSURE() {
        nqp::isconcrete($!outer)
          && self.IMPL-DECLARED-BY-ITS-SCOPE
          && !self.is-stub
    }

    # A routine in a role's signature, parsed ahead of the role body, which the
    # body takes the closure of on each entry.
    method IMPL-SET-OUTER(RakuAST::Code $outer) {
        nqp::bindattr(self,RakuAST::Routine,'$!outer',$outer)
          unless nqp::isconcrete($!outer);
        Nil
    }

    method IMPL-QAST-DECL(RakuAST::IMPL::QASTContext $context) {
        # If we're a named lexical thing, install us in the block.
        my str $name := self.lexical-name;
        if $name && self.multiness ne 'multi' {
            my $value := self.meta-object;

            if $!replace-stub {
                QAST::Op.new(:op<bind>,
                  QAST::Var.new(:$name, :scope<lexical>),
                  self.IMPL-CLOSURE-QAST($context)
                )
            }
            # Ensure each block invocation gets own closure clone of routine
            elsif $!outer {
                QAST::Stmts.new(
                  QAST::Var.new(:$name,
                    :scope<lexical>, :decl<static>, :$value
                  ),
                  self.IMPL-QAST-ENTRY-CLOSURE($context)
                )
            }
            # The comp unit's frame runs once per load, so the
            # serialized routine works as the lexical's value as is.
            else {
                $context.ensure-sc($value);
                my $decl := QAST::Var.new(:$name,
                  :scope<lexical>, :decl<static>, :$value
                );

                self.IMPL-DYNAMICALLY-COMPILED
                  && !$context.is-precompilation-mode
                  ?? QAST::Stmts.new(
                       $decl, self.IMPL-DYNAMIC-DO-REBIND-QAST($context)
                     )
                  !! $decl
            }
        }
        else {
                QAST::Op.new(:op<null>)
            }
    }

    # A routine its scope declares gives a clone of what its lexical holds, the
    # closure of the call it runs in. A multi candidate giving a value has a
    # lexical of its own outside the comp unit. A stub gives its own closure.
    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        if self.IMPL-DECLARED-BY-ITS-SCOPE && !self.is-stub {
            if self.multiness ne 'multi' {
                QAST::Op.new(:op<callmethod>, :name<clone>,
                  QAST::Var.new(:name(self.lexical-name), :scope<lexical>)
                )
            }
            else {
                my $value := self.meta-object;
                $context.ensure-sc($value);
                my $candidate := QAST::WVal.new(:$value);

                self.IMPL-CANDIDATE-VALUE-USED
                  ?? QAST::Op.new(:op<callmethod>, :name<clone>,
                       $!outer
                         ?? QAST::Var.new(:name(self.IMPL-CANDIDATE-LEXICAL),
                              :scope<lexical>
                            )
                         !! $candidate
                     )
                  !! $candidate
            }
        }
        else {
            self.IMPL-CLOSURE-QAST($context)
        }
    }

    # Whether a multi candidate's declaration gives a value, settled on first
    # asking, so its scope and the code evaluating it agree however apart
    # their blocks are formed.
    method IMPL-CANDIDATE-VALUE-USED() {
        nqp::bindattr_i(self,RakuAST::Routine,'$!candidate-value-used',
          self.sunk ?? 1 !! 2
        ) unless $!candidate-value-used;
        $!candidate-value-used == 2
    }

    # A compilation at BEGIN time that its scope is outside of declares the
    # candidate's lexical holding the candidate itself.
    method IMPL-CANDIDATE-BEGIN-TIME-DECL(RakuAST::IMPL::QASTContext $context) {
        if $!outer && self.IMPL-CANDIDATE-VALUE-USED {
            my $value := self.meta-object;
            $context.ensure-sc($value);
            QAST::Var.new(:name(self.IMPL-CANDIDATE-LEXICAL),
              :scope<lexical>, :decl<static>, :$value
            )
        }
        else {
            Mu
        }
    }

    method IMPL-CANDIDATE-LEXICAL() {
        (my str $name := $!candidate-lexical)
          ?? $name
          !! nqp::bindattr_s(self,RakuAST::Routine,'$!candidate-lexical',
              QAST::Node.unique('!multi_candidate_')
             )
    }

    # A proto has a lexical too, and a multi candidate joins one. A routine
    # moved out of the block it sits in to keep its lexical alive, as -n does,
    # still closes over that block, unless a FIRST or POST phaser moved it.
    method IMPL-DECLARED-BY-ITS-SCOPE() {
        self.is-lexical
          && self.lexical-name
          && !$!declared-by-evaluating-code
          && (!self.is-hoisted-to-outer || self.IMPL-HOISTED-BY-PHASER)
    }

    method IMPL-LOOKUP-QAST(RakuAST::IMPL::QASTContext $context, Mu :$rvalue) {
        QAST::Var.new(:name(self.lexical-name), :scope<lexical>)
    }
}

# A subroutine.
class RakuAST::Sub
  is RakuAST::Routine
  does RakuAST::SinkBoundary
{
    has RakuAST::Blockoid $.body;

    method new(          str :$scope,
                         str :$multiness,
               RakuAST::Name :$name,
          RakuAST::Signature :$signature,
                        List :$traits,
           RakuAST::Blockoid :$body,
    RakuAST::Doc::Declarator :$WHY
    ) {
        my $obj := nqp::create(self);
        $obj.replace-scope($scope);
        nqp::bindattr_s($obj, RakuAST::Routine, '$!multiness', $multiness //'');
        nqp::bindattr($obj, RakuAST::Routine, '$!name', $name // RakuAST::Name);
        nqp::bindattr($obj, RakuAST::Routine, '$!signature', $signature);
        $obj.set-traits($traits);
        nqp::bindattr($obj, RakuAST::Sub, '$!body',
          $body // RakuAST::Blockoid.new);
        $obj.set-WHY($WHY);
        $obj
    }

    method declarator() { 'sub' }

    method replace-body(RakuAST::Blockoid $new-body) {
        nqp::bindattr(self, RakuAST::Sub, '$!body', $new-body);
        # The implicit declarations were produced and cached when this
        # routine's scope was entered during parsing, before the body was
        # known. An onlystar body prunes the special variables from them,
        # so drop the cache to have them produced anew.
        self.IMPL-CLEAR-IMPLICIT-DECLARATIONS
          if nqp::istype($new-body, RakuAST::OnlyStar);
        Nil
    }

    method default-scope() {
        self.name ?? 'my' !! 'anon'
    }

    method allowed-scopes() {
        self.IMPL-WRAP-LIST(<my anon our unit>)
    }

    method get-boundary-sink-propagator() {
        $!body.statement-list
    }

    method is-boundary-sunk() {
        self.needs-result
          ?? False
          !! (my $signature := self.signature)
            ?? $signature.provides-return-value
            !! False
    }

    method is-stub(--> Bool) {
        my @code := self.body.statement-list.code-statements;
        nqp::iseq_i(nqp::elems(@code),1)
          && nqp::istype(
               (my $first := nqp::atpos(@code,0)),
               RakuAST::Statement::Expression
             )
          && nqp::istype($first.expression,RakuAST::Stub)
    }

    # Return operator type if Routine is really a Sub that looks like
    # an operator by name, or the empty string if it's not an operator
    method OPERATOR-CATEGORY() {
        nqp::isconcrete(my $name := self.name)
          ?? OperatorProperties.category-for-name($name.canonicalize)
          !! ''
    }

    method IMPL-META-OBJECT-TYPE() {
        self.OPERATOR-CATEGORY ?? Operator !! Sub
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        nqp::findmethod(RakuAST::Routine,'PERFORM-CHECK')(
          self, $resolver, $context
        );

        self.check-scope($resolver, 'sub');

        # Anonymous multis will already have been reported and would lead
        # to compiler error in the next check.
        self.multiness ne 'multi' || !self.name
          ?? Nil
          !! self.IMPL-CHECK-FOR-DUPLICATE-MULTI-SIGNATURES($resolver)
    }

    method IMPL-COMPILE-BODY(RakuAST::IMPL::QASTContext $context) {
        # A stub body sets the yada bit so .yada and .raku report it as a stub.
        self.meta-object.set_yada if self.is-stub;
        self.IMPL-CALCULATE-SINK unless self.sink-calculated;
        self.IMPL-WRAP-RETURN-HANDLER(
          $context,
          self.IMPL-WRAP-SCOPE-HANDLER-QAST(
            $context,
            self.IMPL-APPEND-SIGNATURE-RETURN(
              $context, $!body.IMPL-TO-QAST($context)
            )
          )
        )
    }

    method IMPL-CHECK-FOR-DUPLICATE-MULTI-SIGNATURES(RakuAST::Resolver $resolver) {
        my $proto := self.meta-object.dispatcher;
        my $signature := (self.placeholder-signature || self.signature).compile-time-value;
        my $meta := self.meta-object;

        # If we ourselves can default, there is no need to check further
        return Nil if nqp::can($meta, 'default');
        return Nil if $*COMPILING_CORE_SETTING == 1; # No chance in early bootstrap

        # Checking two candidates for equivalence smartmatches their signatures,
        # which runs each parameter type's ACCEPTS. A where-clause constraint or
        # a type whose ACCEPTS is defined outside the setting would run user code
        # at compile time, so a signature carrying either is left out of the check.
        return Nil unless self.IMPL-SIGNATURE-STATICALLY-COMPARABLE($signature);

        # Crawl the candidates and ensure that none of them double up. For a
        # revision gated proto, equivalent signatures gated at different
        # revisions are how a routine evolves per language version, so only
        # candidates competing at the same effective revision are compared.
        # A candidate without its own gate defaults to the proto's revision,
        # as it does at dispatch time.
        my $proto-revision := nqp::can($proto, 'REQUIRED-REVISION') && $proto.REQUIRED-REVISION;
        my $self-revision := $proto-revision
            ?? (nqp::can($meta, 'REQUIRED-REVISION') ?? $meta.REQUIRED-REVISION !! $proto-revision)
            !! Nil;
        my @seen-accepts;
        for $proto.dispatchees {
            last if $_.can("default");
            next if $_ =:= $meta;

            if $proto-revision {
                my $other-revision := nqp::can($_, 'REQUIRED-REVISION')
                    ?? $_.REQUIRED-REVISION
                    !! $proto-revision;
                next unless $other-revision == $self-revision;
            }

            my $other-signature := $_.signature;
            next unless $signature.arity == $other-signature.arity;
            next unless self.IMPL-SIGNATURE-STATICALLY-COMPARABLE($other-signature);

            @seen-accepts.push($_)
                if try $other-signature.ACCEPTS($signature)
                    && try $signature.ACCEPTS($other-signature);

            if @seen-accepts > 0 {
                my %args;
                if my $origin := self.origin {
                    my $origin-match := self.origin.as-match;
                    %args<filename>   := $origin-match.file;
                    %args<line> := $origin-match.line
                }
                self.add-worry: $resolver.build-exception:
                        'X::Redeclaration::Multi',
                        :symbol(self.name.canonicalize),
                        :ambiguous(@seen-accepts),
                        |%args;
            }
        }
    }

    method IMPL-SIGNATURE-STATICALLY-COMPARABLE($signature) {
        for self.IMPL-UNWRAP-LIST($signature.params) {
            return False if $_.constraint_list;

            unless nqp::isnull(my $type := $_.type) {

                # A coercion type erases to its target under the smartmatch,
                # so distinct coercions would compare as equivalent.
                return False if $type.HOW.archetypes.coercive;

                # A metamodel role has no method lookup at all, so neither
                # the ACCEPTS probe nor the smartmatch can run on it.
                return False unless nqp::can($type.HOW,'find_method');

                my $accepts := nqp::tryfindmethod($type,'ACCEPTS');
                return False
                  if nqp::defined($accepts)
                  && nqp::istype($accepts,Code)
                  && !$accepts.file.starts-with('SETTING::');
            }

            # Apply the same checks through a sub-signature destructure.
            return False
              if nqp::isconcrete(my $sub-signature := $_.sub_signature)
              && !self.IMPL-SIGNATURE-STATICALLY-COMPARABLE($sub-signature);
        }
        True
    }
}

class RakuAST::RoleBody
  is RakuAST::Sub
{
    has RakuAST::LexicalFixup $.fixup;

    # The lexical fixup nodes IMPL-FINISH-ROLE-BODY appended to the
    # formed block. The throwaway block's outer annotation names the
    # block object the graft keeps.
    has Mu $!fixup-nodes;

    method new(          str :$scope,
                         str :$multiness,
               RakuAST::Name :$name,
          RakuAST::Signature :$signature,
                        List :$traits,
           RakuAST::Blockoid :$body,
    RakuAST::Doc::Declarator :$WHY
    ) {
        my $obj := nqp::create(self);
        $obj.replace-scope($scope);
        nqp::bindattr_s($obj,RakuAST::Routine,'$!multiness',$multiness // '');
        nqp::bindattr($obj,RakuAST::Routine,'$!name',$name // RakuAST::Name);
        $signature := RakuAST::Signature.new
          unless nqp::isconcrete($signature);
        $signature.set-is-on-role-body(True);
        nqp::bindattr($obj,RakuAST::Routine,'$!signature',$signature);

        $obj.set-traits($traits);
        nqp::bindattr($obj,RakuAST::Sub,'$!body',
          $body // RakuAST::Blockoid.new);
        nqp::bindattr($obj,RakuAST::RoleBody,'$!fixup',RakuAST::LexicalFixup);
        nqp::bindattr($obj,RakuAST::RoleBody,'$!fixup-nodes', []);
        $obj.set-WHY($WHY);
        $obj
    }

    # The body of a role is a routine, an also statement in it targets
    # the role
    method attach-target-names() { self.IMPL-WRAP-LIST(<routine block>) }

    method set-fixup(RakuAST::LexicalFixup $fixup) {
        nqp::bindattr(self,RakuAST::RoleBody,'$!fixup',$fixup);
    }

    method replace-signature(RakuAST::Signature $signature) {
        $signature.set-is-on-role-body(True);
        nqp::bindattr(self,RakuAST::Routine,'$!signature',$signature);
        Nil
    }

    # The role's lexical fixup declares the body.
    method IMPL-DECLARED-BY-ITS-SCOPE() { False }

    # A re-formation reproduces the body's statements only, so the fixup
    # nodes go back, and the accessor QAST the package splices in is
    # spliced again once its marker, which the graft kept, is cleared.
    method IMPL-ON-BLOCK-REBUILT(Mu $block) {
        if $!fixup-nodes {
            my $first := nqp::atpos($block,1);
            $first.push($_) for $!fixup-nodes;
        }
        $block.annotate('accessor-qast-added',0);
        Nil
    }

    method PERFORM-PARSE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        nqp::findmethod(RakuAST::Routine,'PERFORM-PARSE')(
          self, $resolver, $context
        );
        nqp::findmethod(RakuAST::Routine,'PERFORM-BEGIN')(
          self, $resolver, $context
        );
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        # Everything already done at parse time
        Nil
    }

    method IMPL-FINISH-ROLE-BODY(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        unless self.is-stub {
            self.IMPL-RESOLVE-FORWARD-LEXICALS($resolver);
            my $*IMPL-COMPILE-DYNAMICALLY := 1;
            my $*IMPL-DYNAMIC-COMPILATION := nqp::list;

            # The body compiles here ahead of the unit, so it takes the
            # optimize walk and the lowering a BEGIN-time routine takes
            # in its compiler thunk.
            unless self.IMPL-HAS-QAST-BLOCK || !self.IMPL-UNIT-OPTIMIZES {
                self.IMPL-OPTIMIZE-AHEAD-OF-UNIT($resolver, $context);
                RakuAST::IMPL::VarLowering.analyze-routine(self, $resolver);
            }
            my $qast := self.IMPL-QAST-BLOCK($context, :blocktype<immediate>);
            nqp::bindattr(self,RakuAST::RoleBody,'$!fixup-nodes',
              self.IMPL-BEGIN-TIME-LEXICAL-FIXUP($context, $qast, $!fixup)
            );
        }
    }

    # The body is code-generated here, ahead of the compilation unit's check
    # pass, so a forward reference inside it (for example a parameter or
    # attribute default naming a `sub` declared later in the body) is still
    # unresolved from its parse-time lookup. Resolve those now, pushing each
    # lexical scope as we descend so a lookup is re-resolved against its own
    # scope chain. This reaches declarations hoisted into a method, a nested
    # block, or a package nested in the body, not only body-level ones. Only
    # lookups that are still unresolved are touched, so an outer or CORE match
    # is never replaced and a role-local declaration still shadows an outer one.
    method IMPL-RESOLVE-FORWARD-LEXICALS(RakuAST::Resolver $resolver) {
        self.IMPL-RESOLVE-FORWARD-LEXICALS-IN($resolver, self);
    }

    method IMPL-RESOLVE-FORWARD-LEXICALS-IN(
      RakuAST::Resolver $resolver,
                        $node
    ) {
        my int $is-scope := nqp::istype($node,RakuAST::LexicalScope);
        $resolver.push-scope($node) if $is-scope;

        my $visit := -> $child {
            if nqp::istype($child,RakuAST::Var::Lexical)
              && $child.needs-resolution && !$child.is-resolved {
                my $resolved := $resolver.resolve-lexical($child.name);
                $child.set-resolution($resolved) if $resolved;
            }
            self.IMPL-RESOLVE-FORWARD-LEXICALS-IN($resolver, $child);
        };
        $is-scope
          ?? $node.IMPL-VISIT-CHILDREN-RESOLVING($visit)
          !! $node.visit-children($visit);
        $resolver.pop-scope if $is-scope;
    }
}

# The commonalities of method-like things, whichever language their body is in
# (be it the main Raku language or the regex language).
class RakuAST::Methodish
  is RakuAST::Routine
{
    # A %_ in the body is the implicit slurpy parameter rather than a
    # placeholder that builds a signature. The 'method' target says so.
    method attach-target-names() {
        self.IMPL-WRAP-LIST(<method routine block also>)
    }

    method default-scope() { self.name ?? 'has' !! 'anon' }

    method allowed-scopes() {
        self.IMPL-WRAP-LIST(<has my anon our>)
    }

    # A method the metamodel generates while composing is added by the
    # metamodel, so it must not also attach to its package.
    method IMPL-ATTACHES-TO-PACKAGE() { True }

    method PERFORM-PARSE(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        my str $scope := self.scope;
        my $package   := $resolver.find-attach-target('package');

        if $scope eq 'has' || $scope eq 'our' {
            nqp::bindattr(self,RakuAST::Routine,'$!package',$package)
              if $package;
        }
        # An anonymous or lexical method literal still records its enclosing
        # package, matching a sub and the legacy frontend. It is not attached
        # as a method of that package (see PERFORM-BEGIN).
        else {
            nqp::bindattr(self,RakuAST::Routine,'$!package',
                $package // $resolver.global-package
            );
        }

        # A lexical method or regex takes a closure on each entry to the block
        # around it, as a sub does.
        nqp::bindattr(self,RakuAST::Routine,'$!outer',
          $resolver.find-attach-target('block', :skip-first)
        ) if $scope eq 'my' || $scope eq 'our';
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        # In case it's the default created in the ctor.
        self.body.to-begin-time($resolver, $context);

        my str $scope := self.scope;
        my $package   := nqp::getattr(self,RakuAST::Routine,'$!package');

        # `has`/`our` are the scopes that make this a method of the package;
        # `my`/`anon` merely record the enclosing package for `.package`.
        my $is-package-method := $scope eq 'has' || $scope eq 'our';

        my $package-is-role := $package
          && $is-package-method
          && $package.declarator eq 'role';

        if (my $placeholder-signature := self.placeholder-signature) {
            $placeholder-signature.set-is-on-method(True);
            $placeholder-signature.set-is-on-named-method(True)
              if self.name;
            $placeholder-signature.set-is-on-meta-method(True)
              if nqp::can(self,'meta') && self.meta;
            $placeholder-signature.set-is-on-role-method(True)
              if $package-is-role;
            $placeholder-signature.set-invocant-type-check(
              self.IMPL-INVOCANT-TYPE-CHECK
            );
            $placeholder-signature.to-parse-time($resolver, $context);
            self.add-generated-lexical-declaration($_)
              for $placeholder-signature.IMPL-ENSURE-IMPLICITS(
                    $resolver, $context
                  );
            $placeholder-signature.to-begin-time($resolver, $context);
        }

        nqp::bindattr(self,RakuAST::Routine,'$!signature',
          RakuAST::Signature.new
        ) unless $placeholder-signature || self.signature;

        # Make sure that our signature has resolutions performed.
        if (my $signature := self.signature) {
            $signature.set-parameters-initialized;
            $signature.set-default-type(
              RakuAST::Type::Setting.from-identifier(
                'Any'
              ).to-begin-time($resolver, $context)
            );
            $signature.set-is-on-method(True);
            $signature.set-is-on-named-method(True)
              if self.name;
            $signature.set-is-on-meta-method(True)
              if nqp::can(self,'meta') && self.meta;
            $signature.set-is-on-role-method(True)
              if $package-is-role;
            $signature.set-invocant-type-check(self.IMPL-INVOCANT-TYPE-CHECK);
            $signature.to-parse-time($resolver, $context);
            self.add-generated-lexical-declaration($_)
              for $signature.IMPL-ENSURE-IMPLICITS($resolver, $context);
            $signature.to-begin-time($resolver, $context);
        }

        my str $name      := self.name ?? self.name.canonicalize !! '';
        my str $multiness := self.multiness;

        if $multiness eq 'proto' {
            nqp::bindattr(self.meta-object,Routine,'@!dispatchees',[]);
            $resolver.outer-scope.add-generated-lexical-declaration(self)
              if $scope ne 'has';
        }

        # Install `our` multi/proto methods into the package's OUR stash
        # with duplicate detection.  Routine.PERFORM-BEGIN's stash install
        # excludes multi, and Methodish doesn't chain through it; non-multi
        # `our method` is handled by LexicalScope.PERFORM-CHECK.  Skip
        # roles and non-method-capable packages: their existing role-scope
        # / useless-declaration errors already report the issue.
        if $name
          && $scope eq 'our'
          && ($multiness eq 'multi' || $multiness eq 'proto') {
            my $install-pkg := $package;

            # Mainline (no enclosing package) falls back to GLOBAL.  Skip
            # during CORE.setting compile: GLOBAL's `.WHO` isn't wired up
            # that early in bootstrap.
            $install-pkg := $resolver.global-package
              unless $install-pkg || $*COMPILING_CORE_SETTING;

            # GLOBAL is wrapped in a non-Package Implicit::Constant; only
            # real RakuAST::Package nodes carry `can-have-methods`.
            if $install-pkg
              && !$package-is-role
              && (nqp::not_i(nqp::istype($install-pkg,RakuAST::Package))
                   || $install-pkg.can-have-methods
                 ) {
                my $stash := nqp::who($install-pkg.stubbed-meta-object);
                nqp::existskey($stash,$name)
                  ?? self.add-sorry(
                       $resolver.build-exception('X::Redeclaration',
                         :symbol(self.declaration-name),
                         :what(self.declaration-kind)
                       )
                     )
                  !! nqp::bindkey($stash,$name,self.meta-object);
            }
        }

        self.IMPL-STUB-PHASERS($resolver, $context);

        my $stub := self.IMPL-STUB-CODE($resolver, $context);
        nqp::setcodename($stub,$name) if $name;

        self.meta-object.set_yada if self.is-stub;

        self.IMPL-DOCUMENT-AT-BEGIN;

        # Apply any traits.
        self.apply-traits($resolver, $context, self);

        if $package && nqp::can($package,'can-have-methods') {
            if $package.can-have-methods {
                if $scope eq 'has' && self.IMPL-ATTACHES-TO-PACKAGE {
                    CATCH {
                        self.add-sorry($resolver.convert-exception($_));
                        $resolver.note-deferred-begin-sorry;
                    }
                    $package.ATTACH-METHOD(self);
                }
            }
            elsif $scope eq 'has' {
                self.add-worry(
                  $resolver.build-exception('X::Useless::Declaration',
                    :$name, :where("a " ~ $package.parsed-declarator)
                  )
                );
            }
        }
        elsif $scope eq 'has' {
            self.add-worry(
              $resolver.build-exception('X::Useless::Declaration',
                :$name, :where<the mainline>
              )
            );
        }
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        nqp::findmethod(RakuAST::Routine,'PERFORM-CHECK')(
          self, $resolver, $context
        );

        self.check-scope($resolver, self.declarator);
    }

    method IMPL-INVOCANT-TYPE-CHECK() { True }
}

# A method.
class RakuAST::Method
  is RakuAST::Methodish
  does RakuAST::SinkBoundary
{
    has RakuAST::Blockoid $.body;
    has Bool              $.meta;
    has Bool              $.private;
    has Mu                $!self-declaration;

    method new(          str :$scope,
                         str :$multiness,
                        Bool :$private,
                        Bool :$meta,
               RakuAST::Name :$name,
          RakuAST::Signature :$signature,
                        List :$traits,
           RakuAST::Blockoid :$body,
    RakuAST::Doc::Declarator :$WHY
    ) {
        my $obj := nqp::create(self);
        $obj.replace-scope($scope);
        nqp::bindattr_s($obj, RakuAST::Routine, '$!multiness', $multiness //'');
        nqp::bindattr($obj, RakuAST::Method, '$!private',
          $private ?? True !! False);
        nqp::bindattr($obj, RakuAST::Method, '$!meta', $meta ?? True !! False);
        nqp::bindattr($obj, RakuAST::Routine, '$!name', $name // RakuAST::Name);
        nqp::bindattr($obj, RakuAST::Routine, '$!signature', $signature);

        # Doesn't look like we can find out whether we actually need &?ROUTINE
        # in time, so better be safe than sorry.
        nqp::bindattr($obj, RakuAST::Routine, '$!need-routine-variable', True);
        $obj.set-traits($traits);
        nqp::bindattr($obj, RakuAST::Method, '$!body',
          $body // RakuAST::Blockoid.new);
        $obj.set-WHY($WHY);
        $obj
    }

    method declarator() { 'method' }
    method declaration-kind() { 'method' }
    method get-boundary-sink-propagator() { $!body.statement-list }

    method replace-body(RakuAST::Blockoid $new-body) {
        nqp::bindattr(self, RakuAST::Method, '$!body', $new-body);
        # See RakuAST::Sub::replace-body for why the cache is dropped.
        self.IMPL-CLEAR-IMPLICIT-DECLARATIONS
          if nqp::istype($new-body, RakuAST::OnlyStar);
        Nil
    }

    method set-meta(Bool $meta) {
        nqp::bindattr(self, RakuAST::Method, '$!meta', $meta ?? True !! False);
    }

    method set-private(Bool $private) {
        nqp::bindattr(self, RakuAST::Method, '$!private', $private ?? True !! False);
    }

    method is-boundary-sunk() {
        self.needs-result
          ?? False
          !! (my $signature := self.signature)
            ?? $signature.provides-return-value
            !! False
    }

    method is-stub(--> Bool) {
        my @code := self.body.statement-list.code-statements;
        nqp::iseq_i(nqp::elems(@code),1)
          && nqp::istype(
               (my $first := nqp::atpos(@code,0)),
               RakuAST::Statement::Expression
             )
          && nqp::istype($first.expression,RakuAST::Stub)
    }

    method IMPL-META-OBJECT-TYPE() { Method }

    # The one self declaration of this method. The grammar declares it
    # into scope ahead of the signature parse and the implicit list
    # carries it, so a resolution of self anywhere in the method
    # reaches the instance its frame declares.
    method IMPL-SELF-DECLARATION() {
        $!self-declaration
          // nqp::bindattr(self,RakuAST::Method,'$!self-declaration',
               RakuAST::VarDeclaration::Implicit::Self.new
             )
    }

    method PRODUCE-IMPLICIT-DECLARATIONS() {
        my $list := nqp::findmethod(
          RakuAST::Routine,'PRODUCE-IMPLICIT-DECLARATIONS'
        )(self);
        self.IMPL-UNWRAP-LIST($list).push(self.IMPL-SELF-DECLARATION);
        $list
    }

    method IMPL-COMPILE-BODY(RakuAST::IMPL::QASTContext $context) {

        # If our first expression is a stub object (!!!, ..., ???),
        # set the yada bit on the Method itself
        self.meta-object.set_yada
          if (my $first := nqp::atpos($!body.statement-list.code-statements,0))
          && nqp::istype($first,RakuAST::Statement::Expression)
          && nqp::istype($first.expression,RakuAST::Stub);

        self.IMPL-CALCULATE-SINK unless self.sink-calculated;
        self.IMPL-WRAP-RETURN-HANDLER(
          $context,
          self.IMPL-WRAP-SCOPE-HANDLER-QAST(
            $context,
            self.IMPL-APPEND-SIGNATURE-RETURN(
              $context, $!body.IMPL-TO-QAST($context)
            )
          )
        )
    }
}

# Just exists so we know this method is an attribute initializer,
# for better error messages.
class RakuAST::Method::Initializer
  is RakuAST::Method
{
}

# A submethod.
class RakuAST::Submethod
  is RakuAST::Method
{
    method IMPL-META-OBJECT-TYPE() { Submethod }

    method declarator() { 'submethod' }
}

class RakuAST::Method::AttributeAccessor
  is RakuAST::Method
{
    has str  $!attr-name;
    has Mu   $!type;
    has Mu   $!package-type;
    has Bool $!rw;

    method new(
      RakuAST::Name :$name!,
                str :$attr-name,
                 Mu :$type,
                 Mu :$package-type,
               Bool :$rw
    ) {
        my $obj := nqp::create(self);
        $obj.replace-scope('has');
        nqp::bindattr_s($obj,RakuAST::Routine,'$!multiness','');
        nqp::bindattr($obj,RakuAST::Routine,'$!need-routine-variable',False);
        nqp::bindattr($obj,RakuAST::Routine,'$!signature',
          RakuAST::Signature.new
        );

        nqp::die('Accessor needs a name') unless $name;
        nqp::bindattr($obj,RakuAST::Routine,'$!name',$name);
        nqp::bindattr($obj,RakuAST::Method,'$!private',False);
        nqp::bindattr($obj,RakuAST::Method,'$!meta',False);
        nqp::bindattr($obj,RakuAST::Method,'$!body',RakuAST::Blockoid.new);

        nqp::bindattr_s($obj,RakuAST::Method::AttributeAccessor,'$!attr-name',
          $attr-name
        );
        nqp::bindattr($obj,RakuAST::Method::AttributeAccessor,'$!type',
          $type
        );
        nqp::bindattr($obj,RakuAST::Method::AttributeAccessor,'$!package-type',
          $package-type
        );
        nqp::bindattr($obj,RakuAST::Method::AttributeAccessor,'$!rw',
          $rw // False
        );
        $obj
    }

    method declarator() { 'submethod' }

    method IMPL-ATTACHES-TO-PACKAGE() { False }

    # The body is fully synthetic: nothing in it can reach the special
    # variables, so only self is declared.
    method PRODUCE-IMPLICIT-DECLARATIONS() { [ self.IMPL-SELF-DECLARATION ] }

    method PRODUCE-META-OBJECT(:$resolver, :$context) {
        my $meta := nqp::findmethod(
          RakuAST::Routine,'PRODUCE-META-OBJECT'
        )(self);
        $meta.set_rw if $!rw;
        $meta
    }

    # The block takes the shape the legacy frontend installs: the
    # invocant as a raw local parameter and a discarded named slurpy,
    # with no binder run. A Raku level caller passes hllized values
    # already, and an nqp level caller gets exactly what the legacy
    # frontend has always exposed. A type object invocant reaches the
    # body, where the attribute access dies. The lexical %_ stays
    # declared without per call setup, as the legacy frontend leaves
    # it.
    method IMPL-QAST-FORM-BLOCK(
      RakuAST::IMPL::QASTContext  $context,
                             str :$blocktype,
             RakuAST::Expression :$expression
    ) {
        my $block := QAST::Block.new(
          :name(self.name.canonicalize), :blocktype<declaration_static>,
          QAST::Stmts.new(
            QAST::Var.new(:name('self'), :scope<local>, :decl<param>),
            QAST::Var.new(:name(' '), :scope<local>, :decl<param>,
              :slurpy, :named
            ),
            QAST::Var.new(:name('%_'), :scope<lexical>, :decl<static>)
          ),
          self.IMPL-COMPILE-BODY($context)
        );
        $block.arity(1);
        $block.annotate('count', 1);
        $block
    }

    method IMPL-COMPILE-BODY(RakuAST::IMPL::QASTContext $context) {
        my int $native := nqp::objprimspec($!type);
        $context.ensure-sc($!package-type);

        # Set up the actual statements, starting with "self"
        # nqp::attribute(self, $package_type, $attr_name)
        my $accessor := QAST::Var.new(
          :name($!attr-name),
          :scope($native && $!rw ?? 'attributeref' !! 'attribute'),
          :returns($!type),
          QAST::Op.new(:op<decont>,
            QAST::Var.new(:name('self'), :scope<local>)
          ),
          QAST::WVal.new(:value($!package-type))
        );

        # Opaque and read-only accessors need a decont
        $native || $!rw
          ?? $accessor
          !! QAST::Op.new(:op<decont>, $accessor)
    }
}

# The generated POPULATE method: a flattened compile of the class's
# BUILDALLPLAN, which Mu.POPULATE otherwise interprets per object
# construction. Created by RakuAST::CompilerServices when the
# metamodel composes a class, mirroring what the legacy frontend's
# generate_buildplan_executor installs. The setting values the plan
# needs arrive resolved through the constructor, since this file
# cannot name them and composition may run before they exist.
class RakuAST::Submethod::BuildPlanExecutor
  is RakuAST::Submethod
{
    has Mu $!package-type;
    has Mu $!build-plan;
    has Mu $!True;
    has Mu $!Failure;
    has Mu $!X-Attribute-Required;
    has Mu $!return-routine;

    method new(
      Mu :$package-type,
      Mu :$build-plan,
      Mu :$True,
      Mu :$Failure,
      Mu :$X-Attribute-Required,
      Mu :$return-routine) {
        my $obj := nqp::create(self);
        $obj.replace-scope('has');
        nqp::bindattr_s($obj,RakuAST::Routine,'$!multiness','');
        nqp::bindattr($obj,RakuAST::Routine,'$!name',
          RakuAST::Name.from-identifier('POPULATE')
        );
        nqp::bindattr($obj,RakuAST::Routine,'$!need-routine-variable',False);
        nqp::bindattr($obj,RakuAST::Routine,'$!signature',
          RakuAST::Signature.new
        );

        nqp::bindattr($obj,RakuAST::Method,'$!private',False);
        nqp::bindattr($obj,RakuAST::Method,'$!meta',False);
        nqp::bindattr($obj,RakuAST::Method,'$!body',RakuAST::Blockoid.new);

        nqp::bindattr($obj,RakuAST::Submethod::BuildPlanExecutor,
          '$!package-type',$package-type
        );
        nqp::bindattr($obj,RakuAST::Submethod::BuildPlanExecutor,
          '$!build-plan',$build-plan
        );
        nqp::bindattr($obj,RakuAST::Submethod::BuildPlanExecutor,
          '$!True',$True
        );
        nqp::bindattr($obj,RakuAST::Submethod::BuildPlanExecutor,
          '$!Failure',$Failure
        );
        nqp::bindattr($obj,RakuAST::Submethod::BuildPlanExecutor,
          '$!X-Attribute-Required',$X-Attribute-Required
        );
        nqp::bindattr($obj,RakuAST::Submethod::BuildPlanExecutor,
          '$!return-routine',$return-routine
        );
        $obj
    }

    method IMPL-ATTACHES-TO-PACKAGE() { False }

    # The body is fully synthetic: nothing in it can reach the special
    # variables, so only self is declared.
    method PRODUCE-IMPLICIT-DECLARATIONS() {
        [ RakuAST::VarDeclaration::Implicit::Self.new() ]
    }

    # The block binds the invocant and the initialization hash as raw
    # locals with no binder run, the shape the legacy frontend
    # installs. The definite invocant type on the signature informs
    # introspection, not a run time check. The lexical %_ stays
    # declared without per call setup.
    method IMPL-QAST-FORM-BLOCK(
      RakuAST::IMPL::QASTContext  $context,
                             str :$blocktype,
             RakuAST::Expression :$expression
    ) {
        # The statements carry the composing class's file and line. A
        # setting class's frame then reads as setting code, which keeps
        # a callframe walk that skips setting frames moving past it,
        # and a user class's frame reports the user's own file. The
        # origin comes from the package via the compiler services.
        my $block := QAST::Block.new(
          :name<POPULATE>, :blocktype<declaration_static>,
          self.IMPL-SET-NODE(
            QAST::Stmts.new(
              QAST::Var.new(:name('self'), :scope<local>, :decl<param>),
              QAST::Var.new(:name<%init>,  :scope<local>, :decl<param>),
              QAST::Var.new(:name<init>,   :scope<local>, :decl<var>),
              QAST::Var.new(:name<return>, :scope<local>, :decl<var>),
              QAST::Var.new(:name('%_'), :scope<lexical>, :decl<static>)
            )
          ),
          self.IMPL-COMPILE-BODY($context)
        );

        self.IMPL-SET-NODE($block);
        $block.arity(2);
        $block.annotate('count', 2);
        $block
    }

    method IMPL-COMPILE-BODY(RakuAST::IMPL::QASTContext $context) {
        my constant GETATTRS := nqp::list_s(
          '','getattr_i','getattr_n','getattr_s','','','','','','','getattr_u'
        );
        my constant BINDATTRS := nqp::list_s(
          '','bindattr_i','bindattr_n','bindattr_s',
          '','','','','','','bindattr_u'
        );
        my constant ISEQS := nqp::list_s(
          '','iseq_i','iseq_n','iseq_s','','','','','','','iseq_i'
        );
        my int $needs-wrapping;

        # Mapping of primspec to attribute op postfix
        my $build-plan := $!build-plan;
        my $self  := QAST::Var.new(:name('self'), :scope<local>);
        my $stmts := self.IMPL-SET-NODE(QAST::Stmts.new);

        # Plan is not empty, so need to produce processing
        if (my int $count := nqp::elems($build-plan)) {
            # my $init := nqp::getattr(%init,Map,'$!storage')
            my $init := QAST::Var.new(:name<init>,   :scope<local>);
            $context.ensure-sc(Map);
            $stmts.push(
              QAST::Op.new(:op<bind>,
                $init,
                QAST::Op.new(:op<getattr>,
                  QAST::Var.new(:name<%init>, :scope<local>),
                  QAST::WVal.new(:value(Map)),
                  QAST::SVal.new(:value('$!storage'))
                )
              )
            );

            my int $i := -1;
            while nqp::islt_i(++$i,$count) {
                if nqp::islist(my $task := nqp::atpos($build-plan,$i)) {
                    my $meta := nqp::atpos($task,1);
                    $context.ensure-sc($meta);

                    my int $code := nqp::atpos($task,0);
                    my $class    := QAST::WVal.new(:value($meta));
                    my str $name := nqp::atpos($task,2);
                    my $attr     := QAST::SVal.new(:value($name));

                    # 0,1100,1200,1300 = initialize opaque from %init
                    if $code == 0
                      || $code == 1100
                      || $code == 1200
                      || $code == 1300 {
                        my $getattr := QAST::Op.new(:op<getattr>,
                          $self, $class, $attr
                        );

                        # nqp::unless(
                        #   nqp::isnull(my \tmp = nqp::atkey($init,'a')),
                        my str $tmp := QAST::Node.unique('buildall_tmp_');
                        my $if := QAST::Op.new(:op<unless>,
                          QAST::Op.new(:op<isnull>,
                            QAST::Op.new(:op<bind>,
                              QAST::Var.new(:name($tmp),
                                :scope<local>, :decl<var>
                              ),
                              QAST::Op.new( :op<atkey>,
                                $init,
                                QAST::SVal.new(:value(nqp::atpos($task,3)))
                              )
                            )
                          )
                        );

                        my str $sigil := nqp::substr($name,0,1);

                        # nqp::getattr(self,Foo,'$!a').STORE(tmp, :INITIALIZE)
                        if $sigil eq '@' || $sigil eq '%' {
                            $context.ensure-sc($!True);
                            $if.push(
                              QAST::Op.new(:op<callmethod>, :name<STORE>,
                                $getattr,
                                QAST::Var.new(:name($tmp), :scope<local>),
                                QAST::WVal.new(:value($!True),
                                  :named('INITIALIZE')
                                )
                              )
                            );
                        }

                        # nqp::bindattr(self,Foo,'$!a',tmp)
                        elsif $code == 1300 {
                            my $arg := QAST::Var.new(:name($tmp),
                              :scope<local>
                            );
                            if nqp::elems($task) == 5 {
                                my $value := nqp::atpos($task,4);
                                $context.ensure-sc($value);
                                $arg := QAST::Op.new(:op<p6bindassert>,
                                  $arg,
                                  QAST::WVal.new(:$value)
                                );
                            }
                            $if.push(
                              QAST::Op.new(:op<bindattr>,
                                $self, $class, $attr, $arg
                              )
                            );
                        }

                        # nqp::getattr(self,Foo,'$!a') = tmp
                        else {
                            $if.push(
                              QAST::Op.new(
                                :op($sigil eq '$' || $sigil eq '&'
                                      ?? 'p6assign'
                                      !! 'p6store'
                                   ),
                                 $getattr,
                                 QAST::Var.new(:name($tmp), :scope<local>)
                              )
                            );
                        }

                        # 1100,1200: bindattr(self,Foo,'$!a',nqp::list or hash)
                        # when the key is absent
                        if $code == 1100 || $code == 1200 {
                            $if.push(
                              QAST::Op.new(:op<bindattr>,
                                $self, $class, $attr,
                                QAST::Op.new(
                                  :op($code == 1100 ?? 'list' !! 'hash')
                                )
                              )
                            );
                        }

                        $stmts.push($if);
                    }

                    # 1,2,3,10 = initialize native from %init
                    elsif $code < 100 {
                        my str $name := QAST::Node.unique('buildall_tmp_');
                        $stmts.push(
                          QAST::Op.new(:op<unless>,
                            QAST::Op.new(:op<isnull>,
                              QAST::Op.new( :op<bind>,
                                QAST::Var.new(:$name,
                                  :scope<local>, :decl<var>
                                ),
                                QAST::Op.new(:op<atkey>,
                                  $init,
                                  QAST::SVal.new(:value(nqp::atpos($task,3)))
                                )
                              )
                            ),
                            QAST::Op.new(
                              :op(nqp::atpos_s(BINDATTRS,$code)),
                              $self, $class, $attr,
                              QAST::Op.new(:op<decont>,
                                QAST::Var.new(:$name, :scope<local>)
                              )
                            )
                          )
                        );
                    }

                    # 400,1400 = set opaque with default if not set yet
                    elsif $code == 400 || $code == 1400 {
                        my $getattr := QAST::Op.new(:op<getattr>,
                          $self, $class, $attr
                        );
                        my $unless := QAST::Op.new(:op<unless>,
                          QAST::Op.new(:op<p6attrinited>, $getattr)
                        );

                        my $value := nqp::atpos($task,3);
                        $context.ensure-sc($value);
                        my $initializer := nqp::istype($value,Block)
                          ?? QAST::Op.new(:op<call>, QAST::WVal.new(:$value),
                               $self, $getattr
                             )
                          !! QAST::WVal.new(:$value);

                        my str $sigil := nqp::substr($name,0,1);
                        if $sigil eq '@' || $sigil eq '%' {
                            $context.ensure-sc($!True);
                            $unless.push(
                              QAST::Op.new(:op<callmethod>, :name<STORE>,
                                $getattr, $initializer,
                                QAST::WVal.new(:value($!True),
                                  :named('INITIALIZE')
                                )
                              )
                            );
                        }
                        elsif $code == 1400 {
                            if nqp::elems($task) == 5 {
                                my $value := nqp::atpos($task,4);
                                $context.ensure-sc($value);
                                $initializer := QAST::Op.new(:op<p6bindassert>,
                                  $initializer,
                                  QAST::WVal.new(:$value)
                                );
                            }
                            $unless.push(
                              QAST::Op.new(:op<bindattr>,
                                $self, $class, $attr, $initializer
                              )
                            );
                        }
                        else {
                            $unless.push(
                              QAST::Op.new(
                                :op($sigil eq '$' || $sigil eq '&'
                                      ?? 'p6assign'
                                      !! 'p6store'
                                ),
                                $getattr, $initializer
                              )
                            );
                        }

                        $stmts.push($unless);
                    }

                    # 401,402,410 = set native numeric with default if not set
                    elsif $code == 401 || $code == 402 || $code == 410 {
                        my $getattr := QAST::Op.new(
                          :op(nqp::atpos_s(GETATTRS,$code - 400)),
                          $self, $class, $attr
                        );
                        my $value := nqp::atpos($task,3);
                        $context.ensure-sc($value);
                        my $XVal  := $code == 402 ?? QAST::NVal !! QAST::IVal;
                        $stmts.push(
                          QAST::Op.new(:op<if>,
                            QAST::Op.new(:op(nqp::atpos_s(ISEQS,$code - 400)),
                              $getattr,
                              $XVal.new,
                            ),
                            QAST::Op.new(
                              :op(nqp::atpos_s(BINDATTRS,$code - 400)),
                              $self, $class, $attr,
                              nqp::istype($value,Block)
                                ?? QAST::Op.new(:op<call>,
                                     QAST::WVal.new(:$value), $self, $getattr
                                   )
                                !! $XVal.new(:$value)
                            )
                          )
                        );
                    }

                    # 403 = set native string with default if not set
                    elsif $code == 403 {
                        my $getattr := QAST::Op.new(:op<getattr_s>,
                          $self, $class, $attr
                        );
                        my $value := nqp::atpos($task,3);
                        $context.ensure-sc($value);
                        $stmts.push(
                          QAST::Op.new(:op<if>,
                            QAST::Op.new(:op<isnull_s>, $getattr),
                            QAST::Op.new(:op<bindattr_s>,
                              $self, $class, $attr,
                              nqp::istype($value,Block)
                                ?? QAST::Op.new(:op<call>,
                                    QAST::WVal.new(:$value), $self, $getattr
                                   )
                                !! QAST::SVal.new(:$value)
                              )
                            )
                        );
                    }

                    # 800 = die if opaque not yet initialized
                    # 1501,1502,1510 = die if int, num, uint is zero
                    # 1503 = die if str is null_s
                    elsif $code == 800 || $code > 1500 && $code < 1600 {
                        my $check := $code == 1501
                          || $code == 1502
                          || $code == 1510
                          ?? QAST::Op.new(
                               :op(nqp::atpos_s(GETATTRS,$code - 1500)),
                               $self, $class, $attr
                             )
                          !! $code == 1503
                            ?? QAST::Op.new(:op<not_i>,
                                 QAST::Op.new(:op<isnull_s>,
                                   QAST::Op.new(:op<getattr_s>,
                                     $self, $class, $attr
                                   )
                                 )
                               )
                            !! QAST::Op.new(:op<p6attrinited>,
                                 QAST::Op.new(:op<getattr>,
                                   $self, $class, $attr
                                 )
                               );

                        $context.ensure-sc($!X-Attribute-Required);
                        my $value := nqp::atpos($task,3);
                        $context.ensure-sc($value);
                        $stmts.push(
                          QAST::Op.new(:op<unless>,
                            $check,
                            QAST::Op.new(:op<callmethod>, :name<throw>,
                              QAST::Op.new(:op<callmethod>, :name<new>,
                                QAST::WVal.new(:value($!X-Attribute-Required)),
                                QAST::SVal.new(:value(nqp::atpos($task,2)),
                                  :named<name>
                                ),
                                QAST::WVal.new(:$value, :named<why>)
                              )
                            )
                          )
                        );
                    }

                    # 900 = run attribute container initializer
                    elsif $code == 900 {
                        my $value := nqp::atpos($task,3);
                        $context.ensure-sc($value);
                        $stmts.push(
                          QAST::Op.new( :op<bindattr>,
                            $self, $class, $attr,
                            QAST::Op.new(:op<call>, QAST::WVal.new(:$value))
                          )
                        );
                    }

                    # 1000 = vivify a mixin attribute for the side effect
                    elsif $code == 1000 {
                        $stmts.push(
                          QAST::Op.new(:op<getattr>, $self, $class, $attr)
                        );
                    }

                    else {
                        nqp::die('Invalid '
                          ~ $!package-type.HOW.name($!package-type)
                          ~ '.POPULATE plan: ' ~ $code
                        );
                    }
                }

                # BUILD or TWEAK submethod: call it with the original nameds
                # and return any Failure it produces
                else {
                    $needs-wrapping := 1;
                    $context.ensure-sc($task);
                    $context.ensure-sc($!Failure);
                    $context.ensure-sc($!return-routine);
                    my $return := QAST::Var.new(:name<return>, :scope<local>);
                    $stmts.push(
                      QAST::Op.new(:op<if>,
                        QAST::Op.new(:op<istype>,
                          QAST::Op.new(:op<bind>,
                            $return,
                            QAST::Op.new(:op<if>,
                              QAST::Op.new(:op<elems>, $init),
                              QAST::Op.new(:op<call>,
                                QAST::WVal.new(:value($task)),
                                $self,
                                QAST::Var.new(:name<init>, :scope<local>,
                                  :flat(1), :named(1)
                                )
                              ),
                              QAST::Op.new(:op<call>,
                                QAST::WVal.new(:value($task)), $self
                              )
                            )
                          ),
                          QAST::WVal.new(:value($!Failure))
                        ),
                        QAST::Op.new(:op<call>,
                          QAST::WVal.new(:value($!return-routine)),
                          $return
                        )
                      )
                    );
                }
            }
        }

        # Set the return value (the invcant)
        $stmts.push($self);

        # The return call for a Failure producing BUILD or TWEAK is a
        # control exception, which needs its catching counterpart in
        # this frame.
        $needs-wrapping
          ?? QAST::Op.new(:op<handlepayload>,
               $stmts,
               'RETURN', QAST::Op.new(:op<lastexpayload>)
             )
          !! $stmts
    }
}

class RakuAST::Method::ClassAccessor
      is RakuAST::Method
{
    method IMPL-WRAP-RETURN-HANDLER(
      RakuAST::IMPL::QASTContext $context,
                      QAST::Node $qast
    ) {
        $qast
    }
}

# Base class for regex declaration, such as `token foo { bar }`. This
# implies its own lexical scope.
class RakuAST::RegexDeclaration
  is RakuAST::Methodish
{
    has RakuAST::RegexBody $.body;
    has                str $.source;

    method new(          str :$scope,
                         str :$multiness,
               RakuAST::Name :$name,
          RakuAST::Signature :$signature,
                        List :$traits,
          RakuAST::RegexBody :$body,
                         str :$source,
    RakuAST::Doc::Declarator :$WHY
    ) {
        my $obj := nqp::create(self);
        $obj.replace-scope($scope);
        nqp::bindattr_s($obj,RakuAST::Routine,'$!multiness',$multiness // '');
        nqp::bindattr($obj,RakuAST::Routine,'$!name',$name // RakuAST::Name);
        nqp::bindattr($obj,RakuAST::Routine,'$!signature',
          $signature // RakuAST::Signature.new
        );
        $obj.set-traits($traits);
        nqp::bindattr($obj,RakuAST::RegexDeclaration,'$!body',
          $body // RakuAST::Regex::Assertion::Fail.new
        );
        $obj.set-source($source);
        $obj.set-WHY($WHY);
        $obj
    }

    method declarator() { 'regex' }

    method replace-body(RakuAST::RegexBody $body) {
        nqp::bindattr(self,RakuAST::RegexDeclaration,'$!body',$body);
        Nil
    }

    method set-source($source) {
        nqp::bindattr_s(self,RakuAST::RegexDeclaration,'$!source',
          $source // ''
        );
        Nil
    }

    method PRODUCE-META-OBJECT(:$resolver, :$context) {
        my $meta := nqp::findmethod(
          RakuAST::Routine,'PRODUCE-META-OBJECT'
        )(self);
        nqp::bindattr_s($meta,$meta.WHAT,'$!source',
          self.declarator ~ ' ' ~ $!source
        );
        $meta
    }

    method IMPL-META-OBJECT-TYPE() { Regex }

    method IMPL-INVOCANT-TYPE-CHECK() {
        self.scope ne 'my' && self.scope ne 'our'
    }

    method PRODUCE-IMPLICIT-DECLARATIONS() {
        my @declarations :=
          RakuAST::VarDeclaration::Implicit::Special.new(:name('$/')),
          RakuAST::VarDeclaration::Implicit::Special.new(:name('$!')),
          RakuAST::VarDeclaration::Implicit::Special.new(:name('$_')),
          RakuAST::VarDeclaration::Implicit::Self.new,
          RakuAST::VarDeclaration::Implicit::Cursor.new
        ;
        nqp::push(@declarations,RakuAST::VarDeclaration::Implicit::Routine.new)
          if nqp::getattr(self,RakuAST::Routine,'$!need-routine-variable');
        @declarations
    }

    method IMPL-COMPILE-BODY(RakuAST::IMPL::QASTContext $context) {
        my %mods;
        %mods<s> := 1 if self.declarator eq 'rule';
        %mods<r> := 1 if self.declarator ne 'regex';

        my $name := self.name;
        $name := $name ?? $name.canonicalize !! "";

        self.IMPL-SET-NODE(
          QAST::Stmts.new(
            # Regex compiler wants a local named "self"
            QAST::Op.new(:op('bind'),
              QAST::Var.new(:name('self'), :scope<local>, :decl<var>),
              QAST::Var.new(:name('self'), :scope<lexical>)
            ),
            $!body.IMPL-REGEX-TOP-LEVEL-QAST(
              $context, self.meta-object, %mods, :$name
            )
          ),
          :key
        )
    }
}

class RakuAST::TokenDeclaration
  is RakuAST::RegexDeclaration
{
    method declarator() { 'token' }
}

class RakuAST::RuleDeclaration
  is RakuAST::RegexDeclaration
{
    method declarator() { 'rule' }
}

# Done by things that "thunk" a regex - that is to say, they want to compile as
# a separate regex code object but without introducing a new lexical scope. This
# includes quoted regexes like /.../, capturing groups, and calls of the form
# `<?before foo>`, where `foo` is the thunked regex.
role RakuAST::RegexThunk
  does RakuAST::Code
  does RakuAST::Meta
  does RakuAST::BeginTime
{
    has int $!decls-placed-inline;

    method needs-sink-call() { False }

    method IMPL-PLACE-DECLS-INLINE() {
        nqp::bindattr_i(self,RakuAST::RegexThunk,'$!decls-placed-inline',1);
        Nil
    }
    method IMPL-DECLS-PLACED-INLINE() { $!decls-placed-inline }

    # Gather the regex-thunk declarations of this regex's subtree so the
    # regex carries them in its own frame. A dynamically compiled regex
    # serializes as a value, and a declaration left to an enclosing frame
    # is only ever bound in the compile-time frame instance, which does
    # not survive precompilation.
    method IMPL-NESTED-REGEX-THUNK-DECLS(RakuAST::IMPL::QASTContext $context) {
        my $stmts := QAST::Stmts.new;
        my @todo := [self];
        while @todo {
            my $visit := @todo.shift;
            $visit.visit-children: -> $node {
                if nqp::istype($node,RakuAST::RegexThunk) {
                    $node.IMPL-PLACE-DECLS-INLINE();
                    $stmts.push($node.IMPL-QAST-DECL-CODE($context));
                }
                elsif nqp::istype($node, RakuAST::Code) {
                    # A plain code block keeps its usual placement.
                }
                else {
                    nqp::push(@todo, $node);
                }
            }
        }
        $stmts
    }

    # The packages the regex evaluates in its frame, which its block declares
    # ahead of the regex. A regex thunk nested in it declares its own.
    method IMPL-QAST-PACKAGE-DECLS(RakuAST::IMPL::QASTContext $context) {
        my $stmts := QAST::Stmts.new;
        my @todo;
        self.visit-children(-> $node {
            nqp::push(@todo,$node) if nqp::istype($node,RakuAST::Regex);
        });

        while @todo {
            @todo.shift.visit-children: -> $node {
                if nqp::istype($node,RakuAST::Package) {
                    $stmts.push(
                      $node.IMPL-QAST-DECLS-WHERE-EVALUATED($context)
                    ) unless $node.outer-most-thunk;
                }
                elsif !nqp::istype($node,RakuAST::LexicalScope)
                  && !nqp::istype($node,RakuAST::RegexThunk)
                  && !(nqp::istype($node,RakuAST::MayCreateBlock)
                  && $node.creates-block) {
                    nqp::push(@todo, $node);
                }
            }
        }
        $stmts
    }

    method PRODUCE-META-OBJECT(:$resolver, :$context) {

        # Create default signature, receiving invocant only.
        my $signature := nqp::create(Signature);
        my $parameter := nqp::create(Parameter);
        nqp::bindattr($parameter,Parameter,'$!type', Mu);
        nqp::bindattr($signature,Signature,'@!params',nqp::list($parameter));
        nqp::bindattr_i($signature,Signature,'$!arity',1);
        nqp::bindattr($signature,Signature,'$!count',nqp::box_i(1,Int));
        nqp::bindattr_i($signature,Signature,'$!readonly',1);

        # Create Regex object.
        my $regex := nqp::create(Regex);
        nqp::bindattr($regex,Code,'$!signature',$signature);
        nqp::bindattr_s($regex,Regex,'$!source',
          self.origin ?? self.origin.Str !! self.DEPARSE
        );
        nqp::bindattr($signature,Signature,'$!code',$regex);
        $regex
    }

    method IMPL-QAST-FORM-BLOCK(
      RakuAST::IMPL::QASTContext  $context,
                             str :$blocktype,
             RakuAST::Expression :$expression
    ) {
        my $slash :=
          RakuAST::VarDeclaration::Implicit::Special.new(:name('$/'));
        # must be before nested blocks
        my $thunk := self.IMPL-THUNKED-REGEX-QAST($context);

        my $nested-decls := $*IMPL-COMPILE-DYNAMICALLY || $*EMIT-BEGIN-SHAPE
            ?? self.IMPL-NESTED-REGEX-THUNK-DECLS($context)
            !! QAST::Stmts.new;
        $nested-decls.push(self.IMPL-QAST-PACKAGE-DECLS($context));

        QAST::Block.new(:blocktype<declaration_static>,
          QAST::Var.new(:name('self'), :scope<local>,:decl<var>),
          QAST::Var.new(:name('$¢'), :scope<lexical>, :decl<var>),
          QAST::Op.new(:op<bind>,
            QAST::Var.new(:name('$?REGEX'), :scope<lexical>, :decl<var>),
            QAST::Op.new(:op<getcodeobj>, QAST::Op.new(:op<curcode>))
          ),
          $slash.IMPL-QAST-DECL($context),
          QAST::Var.new(:name<__lowered_param>, :scope<local>, :decl<param>),
          QAST::Op.new(:op<bind>,
            QAST::Var.new(:name('self'), :scope<local>),
            QAST::Op.new(:op<decont>,
              QAST::Var.new(:name<__lowered_param>, :scope<local>)
            )
          ),
          $nested-decls,
          $thunk
        )
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        self.IMPL-STUB-CODE($resolver, $context);
        Nil
    }
}

# A language construct that does some kind of pattern matching. These all have
# adverbs in common.
class RakuAST::QuotedMatchConstruct
  is RakuAST::Term
{
    has List $.adverbs;

    method replace-adverbs(List $adverbs) {
        my @checked-adverbs;
        if $adverbs {
            for self.IMPL-UNWRAP-LIST($adverbs) {
                unless nqp::istype($_, RakuAST::QuotePair) {
                    nqp::die('A regex adverb may only be a RakuAST::QuotePair');
                }
                nqp::push(@checked-adverbs, $_);
            }
        }
        nqp::bindattr(self, RakuAST::QuotedMatchConstruct, '$!adverbs',
            @checked-adverbs);
        Nil
    }

    method IMPL-NORMALIZE-ADVERB(str $adverb) {
        my constant NORMS := nqp::hash(
          'ignorecase',   'i',
          'ignoremark',   'm',
          'ratchet',      'r',
          'sigspace',     's',
          'continue',     'c',
          'pos',          'p',
          'th',           'nth',
          'st',           'nth',
          'nd',           'nth',
          'rd',           'nth',
          'global',       'g',
          'overlap',      'ov',
          'exhaustive',   'ex',
          'samecase',     'ii',
          'samespace',    'ss',
          'samemark',     'mm',
          'squash',       's',
          'complement',   'c',
          'delete',       'd'
        );
        NORMS{$adverb} // $adverb
    }

    method IMPL-IS-COMPILATION-ADVERB(str $norm-adverb) {
        my constant COMPS := nqp::hash('i', 0, 'm', 0, 'r', 0, 's', 0);
        nqp::existskey(COMPS, $norm-adverb)
    }

    method IMPL-IS-POSITION-ADVERB(str $norm-adverb) {
        my constant POS := nqp::hash('c', 0, 'p', 0);
        nqp::existskey(POS, $norm-adverb)
    }

    method IMPL-IS-MULTIPLE-ADVERB(str $norm-adverb) {
        my constant POS := nqp::hash('x', 0, 'g', 0, 'ov', 0, 'ex', 0);
        nqp::existskey(POS, $norm-adverb)
    }

    method IMPL-SUBST-TO-MATCH-ADVERB(str $adverb) {
        my constant S2M := nqp::hash('ii', 'i', 'ss', 's', 'mm', 'm');
        S2M{$adverb} // $adverb
    }

    method IMPL-ADVERBS-TO-COMPILATION-MODS() {
        # Obtain adverbs that affect compilation and install them into
        # the %mods hash.
        my %mods;
        for self.IMPL-UNWRAP-LIST(self.adverbs) {
            my str $norm := self.IMPL-SUBST-TO-MATCH-ADVERB(
              self.IMPL-NORMALIZE-ADVERB($_.key)
            );
            nqp::bindkey(
              %mods,$norm,$_.simple-compile-time-quote-value ?? 1 !! 0
            ) if self.IMPL-IS-COMPILATION-ADVERB($norm);
        }
        %mods
    }

    method IMPL-VISIT-ADVERBS(Code $visitor) {
        for self.IMPL-UNWRAP-LIST($!adverbs) {
            $visitor($_);
        }
    }

    method IMPL-IS-CONSTANT() { False }
}

# A quoted regex, such as `/abc/` or `rx/def/` or `m/ghi/`. Does not imply a
# new lexical scope.
class RakuAST::QuotedRegex
  is RakuAST::QuotedMatchConstruct
  does RakuAST::RegexThunk
  does RakuAST::ImplicitLookups
{
    has RakuAST::Regex $.body;
    has Bool           $.match-immediately;

    method new(
      RakuAST::Regex :$body,
                Bool :$match-immediately,
                List :$adverbs
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::QuotedRegex,'$!body',
          $body // RakuAST::Regex::Assertion::Fail.new
        );
        nqp::bindattr($obj,RakuAST::QuotedRegex,'$!match-immediately',
          $match-immediately ?? True !! False
        );
        $obj.replace-adverbs($adverbs // List);
        $obj
    }

    method replace-body(RakuAST::Regex $new-body) {
        nqp::bindattr(self, RakuAST::QuotedRegex, '$!body', $new-body);
        Nil
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [
          RakuAST::Var::Lexical.new('$_'),
          RakuAST::Var::Lexical.new('$/'),
          RakuAST::Type::Setting.from-identifier-parts(
            'Rakudo', 'Internals', 'RegexBoolification6cMarker'
          )
        ]
    }

    method IMPL-IS-IMMEDIATE-MATCH-ADVERB(str $norm-adverb) {
        $norm-adverb eq 'nth'
          || self.IMPL-IS-POSITION-ADVERB($norm-adverb)
          || self.IMPL-IS-MULTIPLE-ADVERB($norm-adverb)
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        # Check adverbs
        for self.IMPL-UNWRAP-LIST(self.adverbs) {
            my str $key := $_.key;
            my str $norm := self.IMPL-NORMALIZE-ADVERB($key);
            if self.IMPL-IS-COMPILATION-ADVERB($norm) {
                # Compile-time adverbs must have a simple compile time value.
                self.add-sorry(
                  $resolver.build-exception('X::Value::Dynamic',
                    :what("Adverb $key")
                  )
                ) unless nqp::isconcrete($_.simple-compile-time-quote-value);
            }
            elsif !($!match-immediately
                      && self.IMPL-IS-IMMEDIATE-MATCH-ADVERB($norm)
                   ) {
                # Not applicable to the construct, so report.
                self.add-sorry(
                  $resolver.build-exception('X::Syntax::Regex::Adverb',
                    :adverb($key),
                    :construct($!match-immediately ?? 'm' !! 'rx')
                  )
                );
            }
        }
    }

    method IMPL-THUNKED-REGEX-QAST(RakuAST::IMPL::QASTContext $context) {
        $!body.IMPL-REGEX-TOP-LEVEL-QAST(
          $context,
          self.meta-object,
          self.IMPL-ADVERBS-TO-COMPILATION-MODS
        )
    }

    method IMPL-QAST-DECL-CODE(RakuAST::IMPL::QASTContext $context) {
        # Form the block itself and link it with the meta-object.
        self.IMPL-QAST-BLOCK($context, :blocktype<declaration_static>);
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        my $closure := self.IMPL-CLOSURE-QAST($context, :regex);
        if $!match-immediately {
            my $lookups := self.get-implicit-lookups;
            my $topic   := nqp::atpos($lookups,0).IMPL-TO-QAST($context);
            my $slash   := nqp::atpos($lookups,1).IMPL-TO-QAST($context);

            my $qast := QAST::Op.new(:op<callmethod>, :name<match>,
              $topic, $closure
            );
            my int $is-multiple-match;
            for self.IMPL-UNWRAP-LIST(self.adverbs) {
                my str $norm := self.IMPL-NORMALIZE-ADVERB($_.key);

                if nqp::istype($_,RakuAST::ColonPair::True)
                  && self.IMPL-IS-POSITION-ADVERB($norm) {
                    # These need to be passed the end of the last match.
                    $qast.push: QAST::Op.new(:op<if>, :named($norm),
                      $slash,
                      QAST::Op.new(:op<callmethod>, :name<to>, $slash),
                      QAST::IVal.new
                    );
                }
                else {
                    # Pass the value of the pair.
                    my $arg := $_.value.IMPL-TO-QAST($context);
                    $arg.named($_.key);
                    $qast.push($arg);
                    $is-multiple-match := 1
                      if self.IMPL-IS-MULTIPLE-ADVERB($norm);
                }
            }
            if $is-multiple-match {
                # Don't update $/ in the list case
                $qast
            }
            else {
                QAST::Op.new(:op<decont>,
                  QAST::Op.new(:op<p6store>, $slash, $qast)
                )
            }
        }
        else {
            self.sunk
              ?? QAST::Op.new(:op<callmethod>, :name<Bool>, $closure)
              !! $closure
        }
    }

    method IMPL-TWEAK-REGEX-CLONE(
      RakuAST::IMPL::QASTContext $context,
                              Mu $clone
    ) {
        my $lookups := self.get-implicit-lookups;
        if $context.lang-version lt 'd' {
            my $topic := nqp::atpos($lookups,2).IMPL-TO-QAST($context);
            $topic.named('topic');
            $clone.push($topic);
        }
        else {
            my $topic := nqp::atpos($lookups,0).IMPL-TO-QAST($context);
            $topic.named('topic');
            $clone.push($topic);

            my $slash := nqp::atpos($lookups,1).IMPL-TO-QAST($context);
            $slash.named('slash');
            $clone.push($slash);
        }
        Nil
    }

    method visit-children(Code $visitor) {
        self.IMPL-VISIT-ADVERBS($visitor);
        $visitor($!body);
    }
}

# A substitution, such as `s/abc/def/`, `S/not_in/place/`, or `s/abc/ = 'def'`.
class RakuAST::Substitution
  is RakuAST::QuotedMatchConstruct
  does RakuAST::RegexThunk
  does RakuAST::ImplicitLookups
{
    has RakuAST::Regex      $.pattern;
    has RakuAST::Expression $.replacement;
    has RakuAST::Infixish   $.infix;
    has Bool                $.immutable;
    has Bool                $.samespace;

    method new(
           RakuAST::Regex :$pattern!,
      RakuAST::Expression :$replacement!,
        RakuAST::Infixish :$infix,
                     Bool :$immutable,
                     Bool :$samespace,
                     List :$adverbs
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Substitution,'$!immutable',
          $immutable ?? True !! False
        );
        nqp::bindattr($obj,RakuAST::Substitution,'$!samespace',
          $samespace ?? True !! False
        );
        $obj.replace-adverbs($adverbs // List);
        nqp::bindattr($obj,RakuAST::Substitution,'$!pattern',$pattern);
        nqp::bindattr($obj,RakuAST::Substitution,'$!infix',$infix);
        nqp::bindattr($obj,RakuAST::Substitution,'$!replacement',$replacement);
        $obj
    }

    method visit-children(Code $visitor) {
        self.IMPL-VISIT-ADVERBS($visitor);
        $visitor($!pattern);
        $visitor($!infix) if nqp::isconcrete($!infix);
        $visitor($!replacement);
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [
          RakuAST::Var::Lexical.new('$_'),
          RakuAST::Var::Lexical.new('$/'),
          RakuAST::Type::Setting.from-identifier('Positional'),
        ]
    }

    method IMPL-IS-SUBST-MATCH-ADVERB(str $norm-adverb) {
        my constant SUBST_OK := nqp::hash(
          'x', 0, 'g', 0, 'nth', 0, 'ii', 0, 'ss', 0, 'mm', 0
        );
        self.IMPL-IS-POSITION-ADVERB($norm-adverb)
          || nqp::existskey(SUBST_OK, $norm-adverb)
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        # Check adverbs
        for self.IMPL-UNWRAP-LIST(self.adverbs) {
            my str $key := $_.key;
            my str $norm := self.IMPL-NORMALIZE-ADVERB($key);
            if self.IMPL-IS-COMPILATION-ADVERB(
                 self.IMPL-SUBST-TO-MATCH-ADVERB($norm)
               ) {
                # Compile-time adverbs must have a simple compile time value.
                self.add-sorry(
                  $resolver.build-exception('X::Value::Dynamic',
                    :what("Adverb $key")
                  )
                ) unless nqp::isconcrete($_.simple-compile-time-quote-value);
            }
            elsif !self.IMPL-IS-SUBST-MATCH-ADVERB($norm) {
                # Not applicable to the construct, so report.
                self.add-sorry(
                  $resolver.build-exception('X::Syntax::Regex::Adverb',
                    :adverb($key),
                    :construct($!immutable ?? 'S' !! 's')
                  )
                );
            }
        }

        # Thunk the replacement part.
        $!replacement.wrap-with-thunk(
          RakuAST::SubstitutionReplacementThunk.new(:infix($!infix))
        );
        $!replacement.visit-thunks(-> $thunk {
            $thunk.ensure-begin-performed($resolver, $context)
        });

        # XXX executing for side-effects??
        self.IMPL-QAST-BLOCK($context, :blocktype<declaration_static>);
    }

    method IMPL-ADVERBS-TO-COMPILATION-MODS() {
        my %mods := nqp::findmethod(
          RakuAST::QuotedMatchConstruct,'IMPL-ADVERBS-TO-COMPILATION-MODS'
        )(self);
        nqp::bindkey(%mods,'s',1) if $!samespace;
        %mods
    }

    method IMPL-THUNKED-REGEX-QAST(RakuAST::IMPL::QASTContext $context) {
        $!pattern.IMPL-REGEX-TOP-LEVEL-QAST(
          $context,
          self.meta-object,
          self.IMPL-ADVERBS-TO-COMPILATION-MODS
        )
    }

    method IMPL-QAST-DECL-CODE(RakuAST::IMPL::QASTContext $context) {
        # Form the block itself and link it with the meta-object.
        self.IMPL-QAST-BLOCK($context, :blocktype<declaration_static>)
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        # Coerce the topic into a Str before we start (we need to do that for
        # applying the match results anyway, so may as well avoid a double
        # coercion in the call to .match also).
        my $lookups    := self.get-implicit-lookups;
        my $topic      := nqp::atpos($lookups,0);
        my $slash      := nqp::atpos($lookups,1);
        my $Positional := nqp::atpos($lookups,2).compile-time-value;

        my str $topic-str-var := QAST::Node.unique('subst_topic_str');
        my $result            := self.IMPL-SET-NODE(
          QAST::Stmts.new(
            QAST::Op.new(:op<bind>,
              QAST::Var.new(:name($topic-str-var), :scope<local>, :decl<var>),
              QAST::Op.new(:op<callmethod>, :name<Str>,
                $topic.IMPL-TO-QAST($context)
              )
            )
          ),
          :key
        );

        # Compile the call to match the regex against the stringified topic,
        # binding it into a result variable. While emitting adverbs, take
        # note of those needed for the replacement also.
        my $regex-closure := self.IMPL-CLOSURE-QAST($context);
        my $match-qast    := QAST::Op.new(:op<callmethod>, :name<match>,
          QAST::Var.new(:name($topic-str-var), :scope<local>),
          $regex-closure
        );

        my $match-lookup  := $slash.IMPL-TO-QAST($context);
        my int $samespace := $!samespace;
        my int $sigspace  := $samespace;
        my int $samecase;
        my int $samemark;

        if $samespace {
            my $arg := QAST::IVal.new(:value(1));
            $arg.named('samespace');
            $match-qast.push($arg);
        }

        for self.IMPL-UNWRAP-LIST(self.adverbs) {
            my str $norm := self.IMPL-NORMALIZE-ADVERB($_.key);
            if nqp::istype($_,RakuAST::ColonPair::True)
              && self.IMPL-IS-POSITION-ADVERB($norm) {
                # These need to be passed the end of the last match.
                $match-qast.push(
                  QAST::Op.new(:op<if>,
                    :named($norm),
                    $match-lookup,
                    QAST::Op.new(:op<callmethod>, :name<to>, $match-lookup),
                    QAST::IVal.new
                  )
                ) unless $norm eq 'ss' && $samespace;
            }
            else {
                # Pass the value of the pair.
                my $arg := $_.value.IMPL-TO-QAST($context);
                $arg.named($_.key);
                $match-qast.push($arg);

                # Take note of interesting ones for the replacement.
                if $norm eq 'ii' {
                    $samecase := 1;
                }
                elsif $norm eq 'mm' {
                    $samemark := 1;
                }
                elsif $norm eq 'ss' {
                    $samespace := 1;
                    $sigspace := 1;
                }
                elsif $norm eq 's' {
                    $sigspace := 1;
                }
            }
        }
        my $match-result-var := QAST::Node.unique('subst_match');
        my $list-result      := QAST::Node.unique('subst_list_result');
        $result.push(
          QAST::Op.new(:op<bind>,
            QAST::Var.new(:name($match-result-var), :scope<local>, :decl<var>),
            $match-qast
          )
        );

        # Assign the result to $/.
        $result.push(
          QAST::Op.new(:op<p6store>,
            $match-lookup,
            QAST::Var.new(:name($match-result-var), :scope<local>)
          )
        );

        # Obtain the replacement part and build the call to apply it to
        # the matches.
        my $replacement-closure := $!replacement.IMPL-TO-QAST($context);
        my $apply-matches-meth  := Str.HOW.find_private_method(
          Str, 'APPLY-MATCHES'
        );
        my $apply-call := QAST::Op.new(:op<call>,
          QAST::WVal.new(:value($apply-matches-meth) ),
          QAST::Var.new(:name($topic-str-var), :scope<local>),
          QAST::Var.new(:name($match-result-var), :scope<local>),
          $replacement-closure,
          $match-lookup,                      # $/
          QAST::WVal.new(:value(True)),       # Flag to update $/
          QAST::IVal.new(:value($sigspace)),
          QAST::IVal.new(:value($samespace)),
          QAST::IVal.new(:value($samecase)),
          QAST::IVal.new(:value($samemark))
        );

        # We only want to apply matches if we really did match. The pre-RakuAST
        # compiler frontend explicitly checked if it got a Match object or a
        # non-empty List. However, those are both truthy, and all the non-match
        # cases would be falsey, so we can just emit a truth test.
        $result.push(
          QAST::Op.new(:op<if>,
            QAST::Var.new(:name($match-result-var), :scope<local>),
            # If we matched...
            $!immutable
              # For the S/// form, we evaluate to the result of the call to
              # APPLY-MATCHES
              ?? $apply-call

              # For the s/// form, we assign the result of APPLY-MATCHES
              # into the topic, and evaluate to the match result.
              !! QAST::Stmts.new(
                   QAST::Op.new(:op<assign>,
                     nqp::atpos($lookups,0).IMPL-TO-QAST($context),
                     $apply-call
                   ),
                   # If we have a list of matches, then put them into $/,
                   # otherwise, $/ already has Match object we want it to have.
                   # Not entirely sure, why we need to do this. Guess $/ gets
                   # clobbered by the APPLY-MATCHES call.
                   QAST::Op.new(:op<p6store>,
                     $match-lookup,
                     QAST::Var.new(:name($match-result-var), :scope<local>),
                   ),
                   QAST::Var.new(:name($match-result-var), :scope<local>)
                 ),
            # If we didn't match...
            $!immutable
              # For the S/// form, evaluate to topic Str
              ?? QAST::Var.new(:name($topic-str-var), :scope<local>)
              # For the s/// form, evaluate to the match variable
              !! $match-lookup
          )
        );

        $result.push(
          # If we have a list of matches, then put them into $/,
          # otherwise, $/ already has the Match object we want it to have
          QAST::Op.new(:op<if>,
            QAST::Op.new(:op<istype>,
              QAST::Var.new(:name($match-result-var), :scope<local>),
              QAST::WVal.new(:value($Positional) )
            ),
            QAST::Op.new(:op<p6store>,
              QAST::Var.new(:name('$/'), :scope<lexical>),
              QAST::Stmts.new(
                QAST::Op.new(:op<bind>,
                  QAST::Var.new(:name($list-result),
                    :scope<local>, :decl<var>
                  ),
                  QAST::Op.new(:op<create>, QAST::WVal.new(:value(List)))
                ),
                QAST::Op.new(:op<bindattr>,
                  QAST::Var.new(:name($list-result), :scope<local>),
                  QAST::WVal.new(:value(List)),
                  QAST::SVal.new(:value('$!reified')),
                  QAST::Op.new(:op<getattr>,
                    QAST::Var.new(:name($match-result-var), :scope<local>),
                    QAST::WVal.new(:value(List)),
                    QAST::SVal.new(:value('$!reified'))
                  )
                ),
                QAST::Var.new(:name($list-result), :scope<local>)
              )
            ),
          )
        );

        $!immutable
          ?? $result.resultchild($result.elems - 2)
          !! $result.push: QAST::Var.new(:name('$/'), :scope<lexical>);

        $result
    }
}

class RakuAST::Transliteration
  is RakuAST::QuotedMatchConstruct
  does RakuAST::ImplicitLookups
  does RakuAST::BeginTime
{
    has Bool                $.destructive;
    has RakuAST::Expression $.left;
    has RakuAST::Expression $.right;

    method new(
                     Bool :$destructive!,
      RakuAST::Expression :$left!,
      RakuAST::Expression :$right!,
                     List :$adverbs
    ) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::Transliteration,'$!destructive',
          $destructive ?? True !! False
        );
        nqp::bindattr($obj,RakuAST::Transliteration,'$!left',$left);
        nqp::bindattr($obj,RakuAST::Transliteration,'$!right',$right);
        $obj.replace-adverbs($adverbs // List);
        $obj
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [
          RakuAST::Type::Setting.from-identifier('Pair'),
          RakuAST::Type::Setting.from-identifier('StrDistance'),
        ]
    }

    method IMPL-EXPR-QAST(RakuAST::IMPL::QASTContext $context) {
        my $Pair := nqp::atpos(
          self.get-implicit-lookups,0
        ).resolution.compile-time-value;

        my $trans := QAST::Op.new(:op<callmethod>, :name<trans>,
          QAST::Var.new(:name<$_>, :scope<lexical>),
          QAST::Op.new(:op<callmethod>, :name<new>,
            QAST::WVal.new(:value($Pair)),
            $!left.IMPL-TO-QAST($context),  # key
            $!right.IMPL-TO-QAST($context), # value
            :returns($Pair)
          )
        );

        for self.IMPL-UNWRAP-LIST(self.adverbs) {
            my $arg := $_.value.IMPL-TO-QAST($context);
            $arg.named($_.key);
            $trans.push($arg);
        }

        if $!destructive {
            my $StrDistance := nqp::atpos(
              self.get-implicit-lookups,1
            ).resolution.compile-time-value;
            my str $name := QAST::Node.unique('original_value_to_trans');

            QAST::Stmt.new(
              # save original $_ into our temp var
              QAST::Op.new(:op<bind>,
                QAST::Var.new(:$name, :scope<lexical>, :decl<var>),
                QAST::Op.new(:op<decont>,
                  QAST::Var.new(:name<$_>, :scope<lexical>)
                )
              ),
              # call .trans() and assign result to $_
              QAST::Op.new(:op<p6store>,
                QAST::Var.new(:name<$_>, :scope<lexical>),
                $trans
              ),
              # our return value: the StrDistance object
              QAST::Op.new(:op<callmethod>, :name<new>,
                QAST::Var.new(:name<StrDistance>, :scope<lexical>),
                QAST::Var.new(:$name, :scope<lexical>, :named<before>),
                QAST::Var.new(
                  :name<$_>, :scope<lexical>, :named<after>
                ).annotate_self('regex_match_code', 1),
                :returns($StrDistance)
              ),
            )
        }
        else {
            $trans
        }
    }

    method PERFORM-BEGIN(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        Nil
    }

    method PERFORM-CHECK(
               RakuAST::Resolver $resolver,
      RakuAST::IMPL::QASTContext $context
    ) {
        # A tr/// assigns its result to $_, while a TR/// only gives back a
        # changed copy, so only a sunk TR/// is useless.
        self.add-sunk-worry(
          $resolver, self.origin ?? self.origin.Str !! self.DEPARSE
        ) if self.sunk && !$!destructive;
    }
}

# Thunk handle for substitution replacement.
class RakuAST::SubstitutionReplacementThunk
  is RakuAST::ExpressionThunk
{
    has RakuAST::Infixish $.infix;

    method new(RakuAST::Infixish :$infix) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::SubstitutionReplacementThunk,'$!infix',
          $infix
        );
        $obj
    }

    method visit-children(Code $visitor) {
        $visitor($!infix) if nqp::isconcrete($!infix);
    }

    method IMPL-THUNK-TWEAK-EXPRESSION(
      RakuAST::IMPL::QASTContext $context,
                              Mu $qast
    ) {
        # We only need to really do the assignment if it's not a plain `=`;
        # if it's just that, we can avoid that work.
        (my $infix := $!infix)
          && !(nqp::istype($infix,RakuAST::Infix) && $infix.operator eq '=')
          ?? $infix.IMPL-INFIX-QAST(
               $context,
               QAST::Op.new(:op<p6assign>,
                 QAST::Op.new(:op<p6scalarfromdesc>, QAST::Op.new(:op<null>)),
                 QAST::Var.new(:name('$/'), :scope<lexical>)
               ),
               $qast
             )
          !! $qast
    }
}

# Thunk for a primed Whatever expression.
class RakuAST::PrimeThunk
  is RakuAST::ExpressionThunk
  does RakuAST::ImplicitLookups
{
    has Mu  $!parameters;
    has Str $!original-expression;

    method new(Str $original-expression, @args) {
        my $obj := nqp::create(self);
        my @params;
        nqp::bindattr($obj,RakuAST::PrimeThunk,'$!parameters',@params);

        for @args {
            # $name will usually be undefined, but sometimes we re-use
            # references to existing * targets
            my $target := RakuAST::ParameterTarget::Whatever.new($_.name);
            $_.set-resolution($target);
            nqp::push(@params,RakuAST::Parameter.new(:$target));
        }
        nqp::bindattr($obj,RakuAST::PrimeThunk,'$!original-expression',
          nqp::hllizefor($original-expression,'Raku')
        );
        $obj
    }

    method thunk-kind() { 'WhateverCode' }

    method thunk-details() {
        '⋐' ~ nqp::x('🔆', self.IMPL-NUM-PARAMS)  ~ '⋑'
    }

    method IMPL-REBUILD-ELIGIBLE() { 1 }

    method IMPL-THUNK-OBJECT-TYPE() {
        self.get-implicit-lookups[0].compile-time-value
    }

    method PRODUCE-IMPLICIT-LOOKUPS() {
        [ RakuAST::Type::Setting.from-identifier('WhateverCode') ]
    }

    method IMPL-NUM-PARAMS() { nqp::elems($!parameters) }

    method IMPL-PARAMETERS() { $!parameters }

    method IMPL-THUNK-SIGNATURE() {
        RakuAST::Signature.new(parameters => self.IMPL-WRAP-LIST($!parameters))
    }

    # A WhateverCode is a value in its own right, so its closure is not
    # marked as a thunk that an assign meta-op calls for the value.
    method IMPL-THUNK-VALUE-QAST(RakuAST::IMPL::QASTContext $context) {
        self.IMPL-CLOSURE-QAST($context)
    }

    method IMPL-THUNK-META-OBJECT-PRODUCED(Mu $code) {
        nqp::bindattr(
          $code,
          nqp::atpos(self.get-implicit-lookups,0).compile-time-value,
          '$!original-expression',
          $!original-expression
        )
    }
}

class RakuAST::HyperPrimeThunk
  is RakuAST::PrimeThunk
{
    method IMPL-THUNK-VALUE-QAST(RakuAST::IMPL::QASTContext $context) {
        my $qast := self.IMPL-CLOSURE-QAST($context);
        $qast.annotate('thunked', 1);
        QAST::Op.new(:op<call>, :name<&HYPERWHATEVER>, $qast)
    }
}

class RakuAST::BlockThunk
  is RakuAST::ExpressionThunk
  does RakuAST::ImplicitDeclarations
{
    has RakuAST::Expression $!expression;

    method new(RakuAST::Expression :$expression) {
        my $obj := nqp::create(self);
        nqp::bindattr($obj,RakuAST::BlockThunk,'$!expression',$expression)
          if $expression;
        $obj
    }

    method thunk-kind() { 'Block thunk' }

    method thunk-details() { '' }

    method PRODUCE-IMPLICIT-DECLARATIONS() {
        [
            RakuAST::VarDeclaration::Implicit::BlockTopic.new(
              :parameter(self.signature ?? False !! True)
            )
        ]
    }

    method IMPL-THUNK-OBJECT-TYPE() { Block }

    method IMPL-QAST-DECL-CODE(RakuAST::IMPL::QASTContext $context) {
        # Form the block itself and link it with the meta-object.
        self.IMPL-QAST-BLOCK($context, :blocktype<declaration_static>,
          :expression($!expression)
        )
    }

    method IMPL-EXPRESSION() { $!expression }

    method PRODUCE-META-OBJECT(:$resolver, :$context) {
        my $code := nqp::create(self.IMPL-THUNK-OBJECT-TYPE);

        my $param := nqp::create(Parameter);
        nqp::bindattr_s($param,Parameter,'$!variable_name','$_');
        # Raw, optional + default from outer
        nqp::bindattr_i($param,Parameter,'$!flags',1024 + 2048 + 16384);

        my $sig := nqp::create(Signature);
        nqp::bindattr($code,Code,'$!signature',$sig);
        nqp::bindattr($sig,Signature,'@!params',[$param]);
        nqp::bindattr($sig,Signature,'$!count',nqp::box_i(1,Int));
        nqp::bindattr($sig,Signature,'$!code',$code);

        self.IMPL-THUNK-META-OBJECT-PRODUCED($code);
        $code
    }
}

# The thunk a where constraint that is smartmatched rather than called
# compiles to. The value checked is its topic.
class RakuAST::WhereThunk
  is RakuAST::BlockThunk
{
    method thunk-kind() { 'Where thunk' }

    method IMPL-REBUILD-ELIGIBLE() { 1 }

    # Its stub compiles it around the expression it has had from the start, so
    # nothing forms it before a use at BEGIN time, when the expression is whole.
    method IMPL-QAST-BLOCK-AHEAD-OF-UNIT(
               RakuAST::Resolver  $resolver,
      RakuAST::IMPL::QASTContext  $context,
                             str :$blocktype,
             RakuAST::Expression :$expression
    ) {
        nqp::findmethod(
          RakuAST::BlockThunk,'IMPL-QAST-BLOCK-AHEAD-OF-UNIT'
        )(self, $resolver, $context,
            :$blocktype, :expression($expression // self.IMPL-EXPRESSION)
         )
    }

    # The constraint is the closure itself, not a value to call it for.
    method IMPL-THUNK-VALUE-QAST(RakuAST::IMPL::QASTContext $context) {
        self.IMPL-CLOSURE-QAST($context)
    }

    method IMPL-THUNK-TWEAK-EXPRESSION(
      RakuAST::IMPL::QASTContext $context,
                              Mu $qast
    ) {
        QAST::Op.new(:op<callmethod>, :name<Bool>,
          QAST::Op.new(:op<callmethod>, :name<ACCEPTS>,
            $qast,
            QAST::Var.new(:name<$_>, :scope<lexical>)
          )
        )
    }
}

class RakuAST::IMPL::FixupList {
    has Mu  $!list;
    has Mu  $!resolved;
    has Mu  $!resolver;
    has int $!moar;

    method new(Str $sc-handle) {
        my $obj := nqp::create(RakuAST::IMPL::FixupList);
        nqp::bindattr($obj,RakuAST::IMPL::FixupList,'$!list', nqp::list);
        nqp::bindattr($obj,RakuAST::IMPL::FixupList,'$!resolved',Mu);
        nqp::bindattr($obj,RakuAST::IMPL::FixupList,'$!resolver',$sc-handle);
        nqp::bindattr_i($obj,RakuAST::IMPL::FixupList,'$!moar',
          nqp::getcomp('Raku').backend.name eq 'moar'
        );
        $obj
    }

    method add_unresolved($code) {
        nqp::scwbdisable;
        nqp::push($!list, $code);
        nqp::scwbenable;

        if nqp::isconcrete($!resolved) {
            my $CU := $*CU;
            if nqp::can($CU,'context')
              && nqp::can($CU.context,"sc-handle")
              && $CU.context.sc-handle ne $!resolver {
                $CU.context.ensure-sc($code);
                $CU.context.add-deserialize-task(-> {
                    QAST::Op.new(:op<callmethod>, :name<update>,
                      QAST::WVal.new(:value(self)),
                      QAST::WVal.new(:value($code))
                    );
                });
            }
            else {
                nqp::p6captureouters2(
                  [nqp::getattr($code,Code,'$!do')],
                  $!resolved
                );
            }
        }
    }
    method resolve($resolved) {
        nqp::scwbdisable;
        nqp::bindattr(self,RakuAST::IMPL::FixupList,'$!resolved',$resolved);
        nqp::scwbenable;

        my $code-list := $!list;
        my $do-list   := nqp::list;
        my int $i := -1;
        my int $n := nqp::elems($!list);
        nqp::while(
          nqp::islt_i(++$i,$n),
          nqp::bindpos($do-list,$i,
            nqp::getattr(nqp::atpos($code-list,$i),Code,'$!do')
          )
        );
        nqp::p6captureouters2($do-list, $resolved);
    }
    method update($code) {
        my $resolved := $!resolved;

        nqp::p6captureouters2(
          [nqp::getattr($code,Code,'$!do')],
          $!moar ?? nqp::getstaticcode($resolved) !! $resolved
        ) if nqp::not_i(nqp::isnull($resolved))
          && nqp::not_i(nqp::istype($resolved,Mu));
    }
}
