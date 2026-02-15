
# Table of Contents

1.  [Add or-patterns to the ott grammar](#orgbc95123)
2.  [Add or-patterns to the syntax figure of the paper](#org9ab6e2f)
3.  [Add or-patterns to the `Term` datatype (our AST)](#org0dbec35)
4.  [Update the the `fv` function to support or-patterns](#orgcc2017e)
5.  [Add a new inference rule to our pattern judgement: |-pat](#org48fcf44)
6.  [Add a new equation to the implementation of |-pat, the `tcPat` function](#orgae74fdb)
7.  [References](#orge32ba1f)

TODO: What are OrPatterns and how are they used?

Let's do an experiment. HTC currently has support for the OrPatterns extension, let's remove it and see how easy it is to add it back. Although OrPatterns are not really a type-system feature, but a syntactic one, they are small enough to be included in a single blog post.

Here is the list of things we need to do:

-   [1](#orgbc95123)
-   [2](#org9ab6e2f)
-   [5](#org48fcf44)
-   [3](#org0dbec35)
-   [4](#orgcc2017e)
-   [6](#orgae74fdb)

If you are following along, you need to checkout the commit b754b5e67925f910a4508fff712231de7de5cd73. You can find the repository for the formalization and HTC [here](https://gitlab.haskell.org/Ei30metry/haskell).

I also encourage you to stick around for the ott changes, because I believe it's an amazing tool for anyone that has anything to do with inference rules in general.

Okay, let's get started!


<a id="orgbc95123"></a>

# Add or-patterns to the ott grammar

The grammar is defined in the `grammar.ott` file, and all we need to do is to add a new production to `te`, the syntax of terms.

    te {{ tex \mathsf{term} }},
    e {{ tex \mathsf{expr} }},
    p {{ tex \mathsf{pat} }},
    binder {{ tex \mathsf{binder} }},
    teconstraint {{ tex \mathsf{constraint} }},
    ty {{ tex \mathsf{typ} }} :: 'Term_' ::=
      | \ mchs                    ::   :: Lam
      | h args                    ::   :: App
      | case te of { mchs }       ::   :: Case
        {{ tex \keyword{case}\ [[te]] \: \keyword{of}\ \, \{ [[mchs]] \} }}
      | let vds in te             ::   :: Let
        {{ tex \keyword{let}\ [[vds]] \, \keyword{in} \, [[te]] }}
      | te1 -> te2                ::   :: Arrow
      | if te1 then te2 else te3  ::   :: If
        {{ tex \keyword{if}\ [[te1]] \keyword{then}\ [[te2]] \keyword{else}\ [[te3]]}}
      | aforall binder . te       ::   :: Specified
      | aforall binder -> te      ::   :: Required
    + | p1 ; ... ; pn             ::   :: OrPatterns
      | teconstraint => te        ::   :: Constarint
      | ( te )                    ::   :: Parens

Or patterns are written inside parenthesis, and separated by semi-colons. Though we already have the Parens production, so we just need to add a production for patterns separated by semi-colons.


<a id="org9ab6e2f"></a>

# Add or-patterns to the syntax figure of the paper

When you compile ott into tex files, it prodcues a macro called `\ottgrammar`, which will put all of the grammer into the tex file in which it is called from. We don't use this macro in our paper, because we need a special layout that is hard to implement using ott's macro. The syntax figure for the syntax of terms is labeled as `fig:term-syntax-syntax-I`. Here is the diff of our newly added or-patterns production:

    \ntdef{\ntterm}{Term} \\
          \production{\lambda\ntmchs}{Super Lambda} \\
          \production{\nthead \: \ntargs}{Application} \\
          \production{\kcase \: \ntterm \: \kof \: \{ \ntmchs \}}{Case Expression} \\
          \production{\klet \: \ntvaldecls \: \kin \: \ntterm}{Let Declaration} \\
          \production{\kif \: \ntterm_{1} \: \kthen \: \ntterm_{2} \: \kelse \: \ntterm_{3}}{If expression} \\
          \production{\ntterm_{1} \to \ntterm_{2}}{Arrow} \\
          \production{\tforall \: \ntbinder . \ntterm}{Specified Type} \\
          \production{\tforall \: \ntbinder \to \ntterm}{Required Type} \\
    +     \production{\ntterm_{1} \: ; \ntterm_{2} ; ... ; \ntterm_{n}}{Or-pattern} \\
          \production{\ntconstraint \Rightarrow \ntterm}{Constrained Type} \\
          \production{\tatpat}{As-Pattern} \\
    
          \ntdef{\ntarg}{Argument} \\
          \production{\ntterm}{Visible Argument} \\
          \production{\at\ntterm}{Invisible Argument} \\


<a id="org0dbec35"></a>

# Add or-patterns to the `Term` datatype (our AST)

The `Term` datatype closely resembles the `te` grammar in our ott file. So this to is also a one-liner.

    data Term
      = TSuperLambda [Match]
      | TApp Head [Arg]
      | TCase Expr [Match]
      | TLet ValDecls Expr
      | TArrow Term Term
      | TFatArrow Head [Arg] Typ
      | TForall QuantifierFlag Binder Typ
      | TAs TVar Pat
    + | TOr [Term]
      | TIf Term Term Term
      | TLit Lit
      deriving (Show, Eq)


<a id="orgcc2017e"></a>

# Update the the `fv` function to support or-patterns

Updating the `fv` function is a bit irrelevant to our topic, but is something that we need to do nonetheless.

    fv :: Term -> FVList TVar
    fv = nub . go [] []
      where
        go bs fs (TSuperLambda mchs) = go_mchs bs fs mchs
        go bs fs (TApp h aps)
          = case h of
              HVar v -> if not (v `elem` bs)
                       then go_aps bs (v : fs) aps
                       else go_aps bs fs aps
              HConLike _ -> go_aps bs fs aps
              HTerm te -> go bs fs te <> go_aps bs fs aps
              HAnn te1 te2 -> go bs fs te1 <> go bs fs te2 <> go_aps bs fs aps
              HWildCard    -> fs
    
        go bs fs (TCase e mchs) = go bs fs e <> go_mchs bs fs mchs
        go bs fs (TLet (MkValDecls _ vds) te)
          = let x = go_valbinds bs fs vds
            in x <> go (bs <> x) fs te
        go bs fs (TArrow te1 te2) = go bs fs te1 <> go bs fs te2
        go bs fs (TFatArrow h args te)
          = go bs fs (TApp h args) <> go bs fs te
        go bs fs (TForall _ binder te)
          = case binder of
              UnAnn v -> go (v : bs) fs te
              Ann v _ -> go (v : bs) fs te
        go bs fs (TAs _ te) = go  bs fs te
        go bs fs (TIf cond te ee) = go bs (go bs (go bs fs cond) te) ee
    +   go bs fs (TOr ps)         = foldl' (\acc p -> go acc fs p) bs ps
        go _ fs (TLit _)          = fs
    
    
        go_aps bs fs (VisArg a : as) = go bs fs a <> go_aps bs fs as
        go_aps bs fs (_ : as)        = go_aps bs fs as
        go_aps _  fs []              = fs
    
        go_valbinds _ fs [] = fs
        go_valbinds bs fs (vd : vds)
          = (case vd of
               FunBind v mchs -> go_mchs (v : bs) fs mchs
               PatBind p te -> go (bs <> go bs fs p) fs te)
          <> go_valbinds bs fs vds
    
        go_mchs _ fs [] = fs
        go_mchs bs fs (MkMatch aps e : mchs)
          = go (go_aps bs fs aps) fs e <> go_mchs bs fs mchs


<a id="org48fcf44"></a>

# Add a new inference rule to our pattern judgement: |-pat

Now that we are done with the boring stuff, let's get to the meat of the matter.
Something very important about the typing of or-patterns is that they can't bind variables. With that in mind, let's try to sketch out our `Pat-OrPat` typing rule.

-   We have a list of patterns
-   None of them can bind variables, so the whole pattern can't bind any variables either.
-   All of the patterns need to have the same type

TODO: Give a ViewPattern example.
Because of the `ViewPatterns` extensions, patterns scope over each other from left to right. We handle this using the `|-patsinfer` judgement, but we don't need to worry about that here!
The pattern judgement is bidirectional, so it can both check and infer a sigma-type (polymorphic type) for us.
This is the signature of our pattern judgement:

    $\Gamma \vdash^{pat} \mathsf{pat} :_{\delta} \sigma \leadsto \Delta$

Let's break it apart.

    \begin{itemize}
    \item $\Gamma$ is our context, which contains variables, type constructors, etc.
    \item $\Sigma$ is our signature environment.
    \item $\mathsf{pat}$ the pattern we are working with
    \item $\delta$ means that this judgement can both check and infer types. This is not an input of our judgement, but just a shorthand for two rules: one where $\delta$ is $\Downarrow$, and we are in checking mode, and one for when $\delta$ is $\Uparrow$, when we are in inference mode.
    \item $\sigma$: depending on $\delta$, the type we are inferring or checking against.
    \item $\Delta$: a subset of $\Gamma$ which can only contain variables, skolems, and scoped type variables, and constraints.
    \end{itemize}

The judgement takes the context and pattern as inputs, and returns a new context, and depending on the direction of the typechecking, consumes or produces a polymorphic type as output.

Here is our new Pat-OrPat rule:

    \begin{prooftree}
      \AxiomC{$\overline{\Gamma \: ; \Sigma \jpat (\mathsf{pat_1} ; ... ; \mathsf{pat_n) :_\delta \sigma \leadsto \epsilon}$}
      \RightLabel{\scriptsize Pat-OrPat}
      \BinaryInfC{$\Gamma \: ; \Sigma \jpat \mathsf{pat} :_{\delta} \sigma \leadsto \epsilon$}
    \end{prooftree}

And that's it!
We need to check that every pattern has the same type, and the delta by all of them is always empty.

This is also done using ott instead of LaTeX, and it's incredibly easy to do. We need to add the following snippet to the pattern judgement in the rules.ott file.

    
    < G ; S |-p pi :b sg ~> empty >
    ------------------------------------------- :: OrPat
    G ; S |-p ( p1 ; ... ; pn ) :b sg ~> empty


<a id="orgae74fdb"></a>

# Add a new equation to the implementation of |-pat, the `tcPat` function

Let's see how much work it takes to add our new rule to HTC.
Here is a small snippet of the `tcPat` function:

    tcPat :: Gamma -> SigmaEnv -> Pat -> ExpType -> Tc (Delta, [Q])
    
    -- | Rule: Pat-Constraint
    tcPat gamma sigs pat (Check (FatArrowS q rho')) = do
      emitCt (mkCt CtGiven (qToPred q))
      (lcl', qs) <- tcPat gamma sigs pat (Check rho')
      pure (lcl', q : qs)
    
    -- | Rule: Pat-WildCardCheck
    tcPat _ _ TWildCardT (Check _) = pure (emptyDelta, [])
    
    -- | Rule: Pat-WildCardInfer
    tcPat _ _ TWildCardT (Infer inferResult) = do
        tau <- newUniVarOfKindType
        fillInferResult (tauToRho . uniVarT $ tau) inferResult
        pure (emptyDelta, [])
    .
    .
    .

We need to add a new equation for our new rule. It needs to pattern match on `pat`, but we don't need to pattern match on the expType (typechecking direction), because the rule is bidirectional. The LHS of the equation is going to be the inputs of the rule's conclusion. i.e. everything befor `~>`. Then we need to check that all of our patterns have the same type. We do that by passing the same `expType`. Considering that all of the patterns are in a list, we can easily do that using `mapM`. The result will be a list of contexts and constraints &#x2013; constraints don't live in the context in the typechecker. This is incredibly useful, because we'll have to throw an error when the contexts and constraints are not empty. And then we just need to return a tuple containing an empty context and an empty constraints.

Here is the full equation:

    --- | Rule: Pat-OrPat
    tcPat gamma sigs pat@(TOr pats) expType = do
      dlts_and_qs <- mapM (\p -> tcPat gamma sigs p expType) pats
      when (any (\(dlt, qs) -> not (deltaDoesntIntroduceVars dlt) ||
                               not (null qs)) dlts_and_qs) $
        throwError (OrPatternShouldntBind $ let (deltas, qs) = unzip dlts_and_qs in
                    vsep [pretty "pat    =" <+> pretty pat
                         ,pretty "deltas =" <+> align (pretty deltas)
                         ,pretty "qs     =" <+> align (pretty qs)])
      pure (emptyDelta, [])

And we are done! HTC now support Or-patterns!


<a id="orge32ba1f"></a>

# References

TODO: Reference the or-patterns proposal, the PTIAt paper, ViewPatterns, and other relavant papers

