Type :: Type;

const exfalso :: Type = type ([P :: Type] P);
const power :: [Type] -> Type = [S :: Type] (
    type ([S] -> Type)
);
const negate :: power[Type] = [phi :: Type] (
    type ([phi] -> exfalso)
);

const universe :: Type = type (
    [X :: Type] (
        [[power[power[X]]] -> X] -> power[power[X]]
    )
);
const tau :: [power[power[universe]]] -> universe = [t :: power[power[universe]]] (
    [X :: Type] (
        [f :: [power[power[X]]] -> X] (
            [p :: power[X]] (
                t[[x :: universe] p[f[x[X][f]]]]
            )
        )
    )
);
const sigma :: [universe] -> power[power[universe]] = [s :: universe] (
    s[universe][[t :: power[power[universe]]] tau[t]]
);
const delta :: power[universe] = [y :: universe] (
    negate[type ([p :: power[universe]] (
        [sigma[y][p]] -> p[tau[sigma[y]]]
    ))]
);
const omega :: universe = tau[[p :: power[universe]] type (
    [x :: universe] ([sigma[x][p]] -> p[x])
)];

-- this doesnt compile:
[x :: universe] (
    [three :: [p :: power[universe]] (
        [sigma[x][p]] -> p[tau[sigma[x]]]
    )] (
        three[delta]
    )
)
---
const bad :: exfalso = (
    [zero :: [p :: power[universe]] (
        [[x :: universe] [sigma[x][p]] -> p[x]] -> p[omega]
    )] (
        zero[delta][[x :: universe] (
            [two :: sigma[x][delta]] (
                [three :: [p :: power[universe]] type (
                    [sigma[x][p]] -> p[tau[sigma[x]]]
                )] (
                    three[delta][two][[p :: power[universe]] (
                        three[[y :: universe] p[tau[sigma[y]]]]
                    )]
                )
            )
        )][[p :: power[universe]] zero[[y :: universe] p[tau[sigma[y]]]]]
    )
)[[p :: power[universe]] (
    [one :: [x :: universe] type ([sigma[x][p]] -> p[x])] (
        one[omega][[x :: universe] one[tau[sigma[x]]]]
    )
)];
---

---

Definition bad := (
  fun (
    zero :
      forall (p : power universe),
        (forall (x : universe), sigma x p -> p x) -> p omega
  ) => (
    zero delta (
      fun (x : universe) =>
        fun (two : sigma x delta) =>
          fun (
            three :
              forall (p : power universe), sigma x p -> p (tau (sigma x))
          ) => three delta two (
            fun (p : power universe) =>
              three (fun (y : universe) => p (tau (sigma y)))
          )
    )
  ) (
    fun (p : power universe) => zero (fun (y : universe) => p (tau (sigma y)))
  )
) (
  fun (p : power universe) =>
    fun (one : forall (x : universe), sigma x p -> p x) =>
      one omega (fun (x : universe) => one (tau (sigma x)))
).

Check bad. (* exfalso *)
---

