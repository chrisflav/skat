//! A deterministic, rule-based baseline player for **suit games**.
//!
//! The bot's logic is an explicit decision tree, [`DECISION_TREE`]: question nodes with
//! a yes and a no edge, and action nodes at the ends. [`RuleBot::decide_traced`] walks
//! the tree and returns the path it took (with the facts behind each answer), so the
//! decision can be drawn as a flowchart. Some nodes are reachable from two questions,
//! so the tree is really a small DAG.
//!
//! The bot only uses [`Knowledge`] derived from its own [`Observation`]. Ties are
//! broken in a fixed order: the same information state always gives the same card.
//! Grand and Null are not supported yet: there it plays its cheapest legal card.
//!
//! # Terms
//! * **Secure**: the card wins the trick for my side whatever the opponents still to play
//!   hold, as far as I can tell. An opponent could beat it with a stronger card of the
//!   same effective suit, or by trumping when they may be void in the led suit.
//! * **Cheapest** (card to throw away): never an Ace or Ten while another card is left;
//!   then non-trumps before trumps, fewest points, not a top card, the shortest suit
//!   (to create voids), the lowest rank.
//! * **Weakest winner** (card to trump with): no Ace or Ten if possible, then the weakest
//!   trump by strength (keep the Jacks), not the one with the fewest points.
//! * **Void**: [`Knowledge::is_void`]: shown by not following suit, *or* deduced because every
//!   card of the suit is accounted for (my hand, played cards, a Skat I know).
//! * **First round**: no card of the suit has been played yet. A top card is then rarely
//!   trumped if enough cards of the suit are still out ([`RuleBotConfig::first_round_min_out`]).
//!
//! [`RuleBotConfig`] switches the improvements of version 2 on and off one by one, so their
//! effect can be measured (`examples/bot_match.rs`). The tree describes the default.
//! * **Freund kurz, Feind lang**: a leading defender plays their shortest side suit if
//!   their partner is the middle player in the trick, their longest if the declarer is.

use crate::agent::Agent;
use crate::card::Card;
use crate::cards::CardSet;
use crate::knowledge::Knowledge;
use crate::position::Position;
use crate::rng::Rng;
use crate::rules::{EffSuit, GameType};
use crate::sampler::{sample_worlds, unbeaten_share, SetupPrior, World};
use crate::state::Observation;
use std::cell::OnceCell;
use std::cmp::Reverse;

/// A node of the decision tree. Questions have both `yes` and `no`; actions have neither.
/// `text` is a short label for drawing; `help` explains it precisely.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct TreeNode {
    pub id: &'static str,
    pub text: &'static str,
    pub help: &'static str,
    pub yes: Option<&'static str>,
    pub no: Option<&'static str>,
}

impl TreeNode {
    pub const fn is_action(&self) -> bool {
        self.yes.is_none()
    }
}

const fn q(
    id: &'static str,
    text: &'static str,
    help: &'static str,
    yes: &'static str,
    no: &'static str,
) -> TreeNode {
    TreeNode {
        id,
        text,
        help,
        yes: Some(yes),
        no: Some(no),
    }
}

const fn act(id: &'static str, text: &'static str, help: &'static str) -> TreeNode {
    TreeNode {
        id,
        text,
        help,
        yes: None,
        no: None,
    }
}

/// Where every decision starts.
pub const ROOT: &str = "single_legal";

/// The bot's complete decision tree. Labels and help texts are German (they are shown
/// in the GUI); node ids are English.
#[rustfmt::skip]
pub const DECISION_TREE: &[TreeNode] = &[
    q("single_legal", "Nur eine Karte erlaubt?", "Habe ich genau eine erlaubte Karte?", "play_only", "suit_game"),
    act("play_only", "Spielen", "Die einzige erlaubte Karte spielen."),
    q("suit_game", "Farbspiel?", "Ist es ein Farbspiel? Grand und Null werden noch nicht unterstützt.", "leading", "unsupported"),
    act("unsupported", "Billigste Karte", "Grand/Null noch nicht unterstützt: die billigste erlaubte Karte spielen."),
    q("leading", "Spiele ich aus?", "Bin ich der Erste in diesem Stich?", "is_declarer", "partner_secure"),
    q("is_declarer", "Alleinspieler?", "Bin ich der Alleinspieler?", "d_first_round", "e_cash"),
    // Declarer leads.
    q("d_first_round", "Ass in erster Runde?", "Habe ich die höchste Karte (Ass oder Zehn) einer Beifarbe, von der noch keine Karte gespielt wurde, kein Gegner sicher frei ist und noch mindestens 3 Karten dieser Farbe ungesehen sind, sodass beide Gegner wohl bedienen? (V4: abgeschaltet, erst Trümpfe ziehen.)", "d_cash_first", "d_trumps_out"),
    act("d_cash_first", "Ass abziehen", "Die höchste Karte der Beifarbe abziehen, in der noch die meisten Karten draußen sind (am wenigsten Stichgefahr)."),
    q("d_trumps_out", "Trümpfe noch draußen?", "Habe ich Trümpfe, und können die Gegner noch welche haben?", "d_top_trump", "d_secure_side"),
    q("d_top_trump", "Höchster Trumpf?", "Habe ich einen Trumpf, den kein Gegner mehr schlagen kann?", "d_lead_top_trump", "d_majority"),
    act("d_lead_top_trump", "Höchsten Trumpf ziehen", "Meinen höchsten sicheren Trumpf ausspielen."),
    q("d_majority", "Trumpfmehrheit?", "Habe ich mindestens so viele Trümpfe, wie die Gegner noch haben können?", "d_pull_trumps", "d_secure_side"),
    act("d_pull_trumps", "Trumpf ziehen (billig)", "Trümpfe ziehen: meinen billigsten Trumpf ausspielen (V4: meinen höchsten Buben, falls ich einen habe)."),
    q("d_secure_side", "Sichere Beikarte?", "Habe ich eine Beikarte (kein Trumpf), die den Stich sicher gewinnt, egal was die Gegner haben?", "d_cash_side", "d_has_side"),
    act("d_cash_side", "Abziehen", "Die sichere Beikarte mit den meisten Augen ausspielen."),
    q("d_has_side", "Noch Beikarten?", "Habe ich noch Karten, die kein Trumpf sind?", "d_cheap_side", "d_high_trump"),
    act("d_cheap_side", "Billigste Beikarte", "Meine billigste Beikarte ausspielen."),
    act("d_high_trump", "Höchsten Trumpf spielen", "Nur noch Trümpfe: den höchsten ausspielen."),
    // Defender leads.
    q("e_cash", "Abziehbare Karte?", "Kann ich eine hohe Beikarte abziehen? Sie muss sicher sein, oder es ist die erste Runde ihrer Farbe und der Alleinspieler ist darin nicht sicher frei (gezeigt oder abgezählt).", "e_cash_play", "e_partner_void"),
    act("e_cash_play", "Abziehen", "Die abziehbare Karte mit den meisten Augen ausspielen."),
    q("e_partner_void", "Partner kann stechen?", "Ist mein Partner in einer Beifarbe sicher frei (gezeigt oder abgezählt), die ich habe, kann er noch stechen, und kann der Alleinspieler sie noch haben?", "e_partner_ruff", "e_has_side"),
    act("e_partner_ruff", "Klein anspielen", "Meine niedrigste Karte dieser Farbe ausspielen, damit mein Partner sticht."),
    q("e_has_side", "Noch Beikarten?", "Habe ich noch Karten, die kein Trumpf sind?", "e_partner_middle", "e_cheap_trump"),
    q("e_partner_middle", "Partner in der Mitte?", "Sitzt mein Partner in diesem Stich in der Mitte, spielt er also direkt nach mir?", "e_short", "e_long"),
    act("e_short", "Freund kurz", "Freund kurz: die niedrigste Karte meiner kürzesten Beifarbe ausspielen (Farben, die der Alleinspieler stechen kann, möglichst meiden). V4: in einer schon gespielten Farbe die höchste Karte unter der Zehn."),
    act("e_long", "Feind lang", "Feind lang: die niedrigste Karte meiner längsten Beifarbe ausspielen (Farben, die der Alleinspieler stechen kann, möglichst meiden). V4: in einer schon gespielten Farbe die höchste Karte unter der Zehn."),
    act("e_cheap_trump", "Billigsten Trumpf", "Nur noch Trümpfe: den billigsten ausspielen."),
    // Following.
    q("partner_secure", "Partner gewinnt sicher?", "Liegt mein Partner vorn, und kann kein Gegner nach mir seine Karte schlagen?", "smear", "can_win"),
    act("smear", "Schmieren", "Schmieren: meine Karte mit den meisten Augen zugeben (Nicht-Trümpfe zuerst)."),
    q("can_win", "Sicher gewinnbar?", "Habe ich eine Karte, die den Stich sicher gewinnt, egal was die Gegner nach mir haben? (V4, Gegenspieler: Buben zählen nur, wenn schon mindestens 10 Augen im Stich liegen.)", "following", "cheapest"),
    q("following", "Bediene ich?", "Habe ich die ausgespielte Farbe?", "take_most", "trick_points"),
    act("take_most", "Mit meisten Augen nehmen", "Den Stich mit der gewinnenden Karte nehmen, die die meisten Augen hat."),
    q("trick_points", "Augen im Stich?", "Liegen schon Augen im Stich? (Eine Karte mit Augen werfe ich ohnehin nicht ab, solange ich eine ohne habe.)", "ruff", "cheapest"),
    act("ruff", "Billig stechen", "Mit dem schwächsten sicheren Trumpf stechen (nach Stärke, nicht nach Augen: Buben behalten; Ass und Zehn nur, wenn nichts anderes sticht). V4, Alleinspieler: mit Trumpf-Zehn oder -Ass, wenn sie sticht (die Augen sicher nach Hause bringen)."),
    act("cheapest", "Billigste Karte", "Meine billigste Karte: nie Ass oder Zehn, solange es anders geht; dann Nicht-Trümpfe vor Trümpfen, wenigste Augen, keine hohe Karte, kürzeste Farbe, niedrigster Rang."),
];

/// German names for the facts shown with each decision step.
mod de {
    use crate::card::{Card, Rank, Suit};
    use crate::cards::CardSet;
    use crate::position::Position;
    use crate::rules::{EffSuit, GameType};

    pub fn card(c: Card) -> String {
        let rank = match c.rank() {
            Rank::Jack => "B",
            Rank::Queen => "D",
            r => r.label(),
        };
        format!("{}{rank}", c.suit().symbol())
    }

    pub fn cards(gt: GameType, set: CardSet) -> String {
        if set.is_empty() {
            return "–".into();
        }
        let v: Vec<String> = gt.sort_for_display(set).into_iter().map(card).collect();
        v.join(" ")
    }

    pub fn suit(s: EffSuit) -> &'static str {
        match s {
            EffSuit::Trump => "Trumpf",
            EffSuit::Plain(Suit::Clubs) => "Kreuz",
            EffSuit::Plain(Suit::Spades) => "Pik",
            EffSuit::Plain(Suit::Hearts) => "Herz",
            EffSuit::Plain(Suit::Diamonds) => "Karo",
        }
    }

    pub fn game(g: GameType) -> String {
        match g {
            GameType::Suit(s) => format!("{}spiel", suit(EffSuit::Plain(s))),
            GameType::Grand => "Grand".into(),
            GameType::Null => "Null".into(),
        }
    }

    pub fn pos(p: Position) -> &'static str {
        match p {
            Position::Forehand => "Vorhand",
            Position::Middlehand => "Mittelhand",
            Position::Rearhand => "Hinterhand",
        }
    }
}

/// Looks up a node of [`DECISION_TREE`].
pub fn tree_node(id: &str) -> Option<&'static TreeNode> {
    DECISION_TREE.iter().find(|n| n.id == id)
}

/// One visited node: the answer for questions (`None` for the final action),
/// and the facts behind it.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Step {
    pub node: &'static str,
    pub answer: Option<bool>,
    pub detail: String,
}

/// A decision and the path through the tree that led to it.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Decision {
    pub card: Card,
    pub steps: Vec<Step>,
}

#[derive(Default)]
struct Tracer {
    steps: Vec<Step>,
}

impl Tracer {
    fn ask(&mut self, node: &'static str, answer: bool, detail: impl Into<String>) -> bool {
        self.steps.push(Step {
            node,
            answer: Some(answer),
            detail: detail.into(),
        });
        answer
    }

    fn act(&mut self, node: &'static str, card: Card) -> Card {
        self.steps.push(Step {
            node,
            answer: None,
            detail: format!("→ {}", de::card(card)),
        });
        card
    }
}

/// Switches for the rule bot's version-2 improvements (all `false`/`None` = version 1).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct RuleBotConfig {
    /// Throw-away cards: never an Ace or Ten while another card is left (version 1 threw
    /// any non-trump first, even an Ace instead of a trump Seven).
    pub careful_discards: bool,
    /// Trump a pointless trick if I would otherwise have to throw away points.
    pub ruff_to_save_points: bool,
    /// Trump with the weakest winning trump by strength (version 1: fewest points, which
    /// spent a Jack to save one point).
    pub weakest_trump: bool,
    /// Declarer cashes a side Ace (or the top Ten) in the first round of its suit, before
    /// drawing trumps, if at least this many cards of the suit are still out.
    pub first_round_min_out: Option<u32>,
    /// Defenders choose which top card to cash by ruff risk (most unseen cards of the suit).
    pub defender_cash_by_risk: bool,
    /// Use deduced voids (all cards accounted for), not only shown ones.
    pub deduced_voids: bool,
    /// Version 3, for the declarer: "wins for sure" becomes "no opponent after me beats it in
    /// at least this percentage of sampled worlds" (`None` = exact worst-case reasoning as in
    /// version 2; `Some(0)` = always assume the card holds, no sampling needed).
    pub declarer_pct: Option<u8>,
    /// The same for the defenders.
    pub defender_pct: Option<u8>,
    /// Worlds sampled per decision (only when a percentage above 0 is set).
    pub worlds: u16,
    /// How the worlds are sampled: conditioned on the setup heuristic or not.
    pub setup_prior: SetupPrior,
    /// Version 4 (patterns of the net trained on human games): when drawing trumps without
    /// a top trump, the declarer leads its highest Jack instead of its cheapest trump.
    pub pull_with_jacks: bool,
    /// V4: the declarer ruffs with its trump Ten or Ace when that wins (points home safely).
    pub declarer_ruff_high: bool,
    /// V4: a leading defender plays the highest card below the Ten of a suit already played
    /// (instead of the lowest).
    pub defender_lead_high_later: bool,
    /// V4: defenders do not take a trick with a Jack unless it already holds ≥ 10 points.
    pub defender_keep_jacks: bool,
    /// Refines `declarer_ruff_high`: ruff with the trump Ten or Ace only when no opponent
    /// after me can overruff it (worst case: always true in 3rd seat).
    pub ruff_high_only_safe: bool,
    /// A leading defender may cash a top side card in the first round of its suit even if it
    /// is not secure, as long as the declarer is not known to be void (V2-V4: on).
    pub defender_blind_cash: bool,
    /// Threshold (percent of sampled worlds) for a leading defender to cash a side card;
    /// `None` = the defenders' usual threshold (`defender_pct`).
    pub defender_cash_pct: Option<u8>,
}

impl RuleBotConfig {
    /// Version 1 (the first baseline).
    pub const V1: RuleBotConfig = RuleBotConfig {
        careful_discards: false,
        ruff_to_save_points: false,
        weakest_trump: false,
        first_round_min_out: None,
        defender_cash_by_risk: false,
        deduced_voids: false,
        declarer_pct: None,
        defender_pct: None,
        worlds: 0,
        setup_prior: SetupPrior::Heuristic,
        pull_with_jacks: false,
        declarer_ruff_high: false,
        defender_lead_high_later: false,
        defender_keep_jacks: false,
        ruff_high_only_safe: false,
        defender_blind_cash: true,
        defender_cash_pct: None,
    };
    /// Version 2: the improvements that measurably help (see `examples/rule_versions.rs`).
    pub const V2: RuleBotConfig = RuleBotConfig {
        careful_discards: true,
        ruff_to_save_points: false, // measured: no gain once careful_discards is on
        weakest_trump: true,
        first_round_min_out: Some(3),
        defender_cash_by_risk: false, // measured: no effect
        deduced_voids: true,
        declarer_pct: None,
        defender_pct: None,
        worlds: 0,
        setup_prior: SetupPrior::Heuristic,
        pull_with_jacks: false,
        declarer_ruff_high: false,
        defender_lead_high_later: false,
        defender_keep_jacks: false,
        ruff_high_only_safe: false,
        defender_blind_cash: true,
        defender_cash_pct: None,
    };
    /// Version 3: version 2 with probabilities from sampled worlds instead of certainty.
    /// Thresholds from `examples/rule_v3_coadapt.rs`.
    pub const V3: RuleBotConfig = RuleBotConfig {
        declarer_pct: Some(0),
        defender_pct: Some(60),
        worlds: 100,
        setup_prior: SetupPrior::Uniform,
        ..Self::V2
    };
    /// Version 4: version 3 plus the patterns of the net trained on human games
    /// (trumps before side Aces, pull with Jacks, ruff high, lead high later, keep Jacks).
    /// Measured but off (`examples/rule_v4_refine.rs`): `ruff_high_only_safe` (worse vs V3
    /// and V4) and stricter defender cashing (better vs V4 declarers, worse vs V3 ones).
    /// Which switches are on is decided by `examples/rule_v4.rs`.
    pub const V4: RuleBotConfig = RuleBotConfig {
        first_round_min_out: None,
        pull_with_jacks: true,
        declarer_ruff_high: true,
        defender_lead_high_later: true,
        defender_keep_jacks: true,
        ..Self::V3
    };
}

impl Default for RuleBotConfig {
    fn default() -> Self {
        Self::V2
    }
}

#[derive(Clone, Copy, Debug, Default)]
pub struct RuleBot {
    pub config: RuleBotConfig,
}

impl RuleBot {
    pub fn new() -> RuleBot {
        RuleBot::default()
    }

    pub fn with_config(config: RuleBotConfig) -> RuleBot {
        RuleBot { config }
    }

    /// The card the default bot plays. Pure function of the observation.
    pub fn decide(obs: &Observation) -> Card {
        Self::decide_traced(obs).card
    }

    /// The card the default bot plays, with the path through [`DECISION_TREE`].
    pub fn decide_traced(obs: &Observation) -> Decision {
        Self::decide_traced_with(obs, RuleBotConfig::default())
    }

    /// Like [`RuleBot::decide_traced`] with a given configuration.
    pub fn decide_traced_with(obs: &Observation, config: RuleBotConfig) -> Decision {
        let legal = obs.legal_moves;
        assert!(
            !legal.is_empty(),
            "RuleBot asked to move without legal cards"
        );
        let ctx = Ctx::new(obs, config);
        let mut t = Tracer::default();
        let card = if t.ask(
            "single_legal",
            legal.len() == 1,
            format!("erlaubt: {}", de::cards(ctx.gt, legal)),
        ) {
            t.act("play_only", legal.lowest().unwrap())
        } else if !t.ask(
            "suit_game",
            matches!(ctx.gt, GameType::Suit(_)),
            de::game(ctx.gt),
        ) {
            t.act("unsupported", ctx.cheapest(legal))
        } else if t.ask("leading", ctx.k.current_trick().is_empty(), "") {
            if t.ask(
                "is_declarer",
                ctx.k.is_declarer(),
                format!("Alleinspieler: {}", de::pos(ctx.k.declarer())),
            ) {
                ctx.declarer_lead(&mut t)
            } else {
                ctx.defender_lead(&mut t)
            }
        } else {
            ctx.follow(&mut t)
        };
        Decision {
            card,
            steps: t.steps,
        }
    }
}

impl Agent for RuleBot {
    fn name(&self) -> String {
        "rules".into()
    }

    fn choose(&mut self, obs: &Observation) -> Card {
        RuleBot::decide_traced_with(obs, self.config).card
    }
}

struct Ctx<'a> {
    obs: &'a Observation,
    k: Knowledge,
    gt: GameType,
    legal: CardSet,
    cfg: RuleBotConfig,
    worlds: OnceCell<Vec<World>>,
}

/// A seed that depends only on the information state, so the bot stays deterministic.
fn observation_seed(obs: &Observation) -> u64 {
    let mut h: u64 = 0xcbf2_9ce4_8422_2325;
    let mut mix = |x: u64| {
        h ^= x;
        h = h.wrapping_mul(0x0000_0100_0000_01b3);
    };
    mix(obs.player.index() as u64);
    mix(obs.hand.bits() as u64);
    mix(obs.skat.unwrap_or_default().bits() as u64);
    for &(p, c) in &obs.plays {
        mix(((p.index() as u64) << 8) | c.index() as u64);
    }
    h
}

impl<'a> Ctx<'a> {
    fn new(obs: &'a Observation, cfg: RuleBotConfig) -> Ctx<'a> {
        Ctx {
            obs,
            k: obs.knowledge(),
            gt: obs.contract.game_type,
            legal: obs.legal_moves,
            cfg,
            worlds: OnceCell::new(),
        }
    }

    /// My role's probability threshold (version 3), if any.
    fn pct(&self) -> Option<u8> {
        if self.k.is_declarer() {
            self.cfg.declarer_pct
        } else {
            self.cfg.defender_pct
        }
    }

    /// Sampled worlds (drawn on first use).
    fn worlds(&self) -> &[World] {
        self.worlds.get_or_init(|| {
            let mut rng = Rng::new(observation_seed(self.obs));
            let n = self.cfg.worlds as usize;
            sample_worlds(self.obs, n, self.cfg.setup_prior, &mut rng, 1000 * n)
        })
    }

    /// Share of sampled worlds in which no opponent after me can beat `card`
    /// (played now, or already lying in the trick).
    fn p_unbeaten(&self, card: Card) -> f64 {
        unbeaten_share(self.obs, self.worlds(), card)
    }

    /// `p` holds no card of `suit`: shown, or (version 2) deduced.
    fn void(&self, p: Position, suit: EffSuit) -> bool {
        if self.cfg.deduced_voids {
            self.k.is_void(p, suit)
        } else {
            self.k.shown_void(p, suit)
        }
    }

    // ---------- helpers ----------

    fn hand(&self) -> CardSet {
        self.k.hand()
    }

    fn trumps(&self) -> CardSet {
        self.gt.trumps()
    }

    fn is_trump(&self, c: Card) -> bool {
        self.trumps().contains(c)
    }

    fn eff(&self, c: Card) -> EffSuit {
        self.gt.effective_suit(c)
    }

    /// My cards of an effective suit.
    fn mine(&self, s: EffSuit) -> CardSet {
        self.hand() & self.gt.cards_of(s)
    }

    fn side_suits(&self) -> Vec<EffSuit> {
        self.gt
            .effective_suits()
            .into_iter()
            .filter(|&s| s != EffSuit::Trump)
            .collect()
    }

    fn opponents(&self) -> Vec<Position> {
        if self.k.is_declarer() {
            self.k.others().to_vec()
        } else {
            vec![self.k.declarer()]
        }
    }

    /// Opponents who still play in this trick after me.
    fn opponents_after_me(&self) -> Vec<Position> {
        let still_to_play = 2 - self.k.current_trick().len();
        let opps = self.opponents();
        (1..=still_to_play)
            .map(|i| self.k.me().offset(i))
            .filter(|p| opps.contains(p))
            .collect()
    }

    /// Could `q` beat `card` in a trick led in `lead`?
    fn can_beat(&self, q: Position, card: Card, lead: EffSuit) -> bool {
        let possible = self.k.possible(q);
        if !(possible & self.gt.stronger_in_suit(card)).is_empty() {
            return true;
        }
        if !self.is_trump(card) {
            // q may trump if they might be void in the led suit and may hold a trump.
            let must_follow = !(self.k.known_cards(q) & self.gt.cards_of(lead)).is_empty();
            let may_trump = !(possible & self.trumps()).is_empty();
            if !must_follow && may_trump {
                return true;
            }
        }
        false
    }

    /// `card` wins the trick for my side, whatever the opponents after me hold.
    fn secure(&self, card: Card, lead: EffSuit) -> bool {
        self.secure_at(card, lead, self.pct())
    }

    /// Like [`Ctx::secure`] with a given threshold (`None` = worst-case reasoning).
    fn secure_at(&self, card: Card, lead: EffSuit, pct: Option<u8>) -> bool {
        if let Some(pct) = pct {
            return pct == 0 || 100.0 * self.p_unbeaten(card) >= pct as f64 - 1e-9;
        }
        self.opponents_after_me()
            .into_iter()
            .all(|q| !self.can_beat(q, card, lead))
    }

    fn cheapest(&self, set: CardSet) -> Card {
        if self.cfg.careful_discards {
            return set
                .iter()
                .min_by_key(|&c| {
                    (
                        c.points() >= 10,
                        self.is_trump(c),
                        c.points(),
                        self.k.is_top(c),
                        self.mine(self.eff(c)).len(),
                        self.gt.rank_in_suit(c),
                    )
                })
                .expect("cheapest of empty set");
        }
        set.iter()
            .min_by_key(|&c| {
                (
                    self.is_trump(c),
                    c.points(),
                    self.mine(self.eff(c)).len(),
                    self.gt.rank_in_suit(c),
                )
            })
            .expect("cheapest of empty set")
    }

    /// The card to trump with: weakest by strength, Aces and Tens last (version 2).
    fn weakest_winner(&self, set: CardSet) -> Card {
        if !self.cfg.weakest_trump {
            return self.cheapest(set);
        }
        set.iter()
            .min_by_key(|&c| (c.points() >= 10, self.gt.rank_in_suit(c)))
            .expect("weakest of empty set")
    }

    /// Cards for the trace; in probability mode with each card's chance to stay unbeaten.
    fn show(&self, cards: CardSet) -> String {
        if self.pct().is_none_or(|p| p == 0) || cards.is_empty() {
            return de::cards(self.gt, cards);
        }
        self.gt
            .sort_for_display(cards)
            .into_iter()
            .map(|c| format!("{} {:.0}%", de::card(c), 100.0 * self.p_unbeaten(c)))
            .collect::<Vec<_>>()
            .join(", ")
    }

    /// Unseen cards of `suit` (cards the others or an unknown Skat could hold).
    fn out(&self, suit: EffSuit) -> u32 {
        self.k.unseen_in(suit).len()
    }

    /// Most points; prefer non-trumps, then the lowest rank.
    fn most_points_smear(&self, set: CardSet) -> Card {
        set.iter()
            .max_by_key(|&c| {
                (
                    !self.is_trump(c),
                    c.points(),
                    Reverse(self.gt.rank_in_suit(c)),
                )
            })
            .expect("smear from empty set")
    }

    /// Most points, then the lowest rank.
    fn most_points(&self, set: CardSet) -> Card {
        set.iter()
            .max_by_key(|&c| (c.points(), Reverse(self.gt.rank_in_suit(c))))
            .expect("most points of empty set")
    }

    fn filter(&self, set: CardSet, f: impl Fn(Card) -> bool) -> CardSet {
        set.iter().filter(|&c| f(c)).collect()
    }

    // ---------- declarer leads ----------

    fn declarer_lead(&self, t: &mut Tracer) -> Card {
        let hand = self.hand();
        let my_trumps = hand & self.trumps();
        let [a, b] = self.k.others();

        if let Some(min_out) = self.cfg.first_round_min_out {
            let candidates = self.filter(hand - self.trumps(), |c| {
                let s = self.eff(c);
                c.points() >= 10
                    && self.k.is_top(c)
                    && (self.k.played() & self.gt.cards_of(s)).is_empty()
                    && !self.void(a, s)
                    && !self.void(b, s)
                    && self.out(s) >= min_out
            });
            let out: Vec<String> = candidates
                .iter()
                .map(|c| format!("{} ({} draußen)", de::card(c), self.out(self.eff(c))))
                .collect();
            if t.ask("d_first_round", !candidates.is_empty(), out.join(", ")) {
                let pick = candidates
                    .iter()
                    .max_by_key(|&c| (self.out(self.eff(c)), c.points(), Reverse(c.index())))
                    .unwrap();
                return t.act("d_cash_first", pick);
            }
        } else {
            t.ask("d_first_round", false, "aus: erst Trümpfe");
        }
        let opp_trumps = (self.k.possible(a) | self.k.possible(b)) & self.trumps();

        if t.ask(
            "d_trumps_out",
            !my_trumps.is_empty() && !opp_trumps.is_empty(),
            format!(
                "meine Trümpfe: {}; Gegner können noch {} haben",
                my_trumps.len(),
                opp_trumps.len()
            ),
        ) {
            let top = self.filter(my_trumps, |c| self.k.is_top(c));
            if t.ask(
                "d_top_trump",
                !top.is_empty(),
                format!("sichere Trümpfe: {}", de::cards(self.gt, top)),
            ) {
                return t.act("d_lead_top_trump", self.gt.highest(top).unwrap());
            }
            if t.ask(
                "d_majority",
                my_trumps.len() >= opp_trumps.len(),
                format!("{} gegen {}", my_trumps.len(), opp_trumps.len()),
            ) {
                let jacks = self.filter(my_trumps, |c| c.is_jack());
                let pick = if self.cfg.pull_with_jacks && !jacks.is_empty() {
                    self.gt.highest(jacks).unwrap()
                } else {
                    self.cheapest(my_trumps)
                };
                return t.act("d_pull_trumps", pick);
            }
        }
        let side = hand - self.trumps();
        let secure = self.filter(side, |c| self.secure(c, self.eff(c)));
        if t.ask(
            "d_secure_side",
            !secure.is_empty(),
            format!("sicher: {}", self.show(secure)),
        ) {
            return t.act("d_cash_side", self.most_points(secure));
        }
        if t.ask(
            "d_has_side",
            !side.is_empty(),
            format!("Beikarten: {}", de::cards(self.gt, side)),
        ) {
            return t.act("d_cheap_side", self.cheapest(side));
        }
        t.act("d_high_trump", self.gt.highest(hand).unwrap())
    }

    // ---------- defender leads ----------

    fn defender_lead(&self, t: &mut Tracer) -> Card {
        let hand = self.hand();
        let decl = self.k.declarer();
        let partner = self.k.partner().expect("defender has a partner");
        let side = hand - self.trumps();

        let cash = self.filter(side, |c| {
            let s = self.eff(c);
            let first_round = (self.k.played() & self.gt.cards_of(s)).is_empty();
            let pct = self.cfg.defender_cash_pct.or(self.pct());
            self.secure_at(c, s, pct)
                || (self.cfg.defender_blind_cash
                    && self.k.is_top(c)
                    && first_round
                    && !self.void(decl, s))
        });
        if t.ask(
            "e_cash",
            !cash.is_empty(),
            format!("abziehbar: {}", self.show(cash)),
        ) {
            if self.cfg.defender_cash_by_risk {
                let pick = cash
                    .iter()
                    .max_by_key(|&c| {
                        let s = self.eff(c);
                        (
                            self.secure(c, s),
                            self.out(s),
                            c.points(),
                            Reverse(c.index()),
                        )
                    })
                    .unwrap();
                return t.act("e_cash_play", pick);
            }
            return t.act("e_cash_play", self.most_points(cash));
        }

        let partner_can_trump = !self.k.is_void(partner, EffSuit::Trump);
        let ruff_suit = self.side_suits().into_iter().find(|&s| {
            partner_can_trump
                && !self.mine(s).is_empty()
                && self.void(partner, s)
                && !self.k.is_void(decl, s)
        });
        if t.ask(
            "e_partner_void",
            ruff_suit.is_some(),
            match ruff_suit {
                Some(s) => format!("Partner frei in {}", de::suit(s)),
                None => String::new(),
            },
        ) {
            let s = ruff_suit.unwrap();
            return t.act("e_partner_ruff", self.gt.lowest(self.mine(s)).unwrap());
        }

        let held: Vec<EffSuit> = self
            .side_suits()
            .into_iter()
            .filter(|&s| !self.mine(s).is_empty())
            .collect();
        if !t.ask(
            "e_has_side",
            !held.is_empty(),
            format!("Beikarten: {}", de::cards(self.gt, side)),
        ) {
            return t.act("e_cheap_trump", self.cheapest(hand));
        }

        // Avoid suits the declarer can trump, if possible.
        let declarer_can_ruff =
            |s: EffSuit| self.k.is_void(decl, s) && !self.k.is_void(decl, EffSuit::Trump);
        let safe: Vec<EffSuit> = held
            .iter()
            .copied()
            .filter(|&s| !declarer_can_ruff(s))
            .collect();
        let candidates = if safe.is_empty() { held } else { safe };
        let middle = self.k.me().next();
        let partner_in_middle = middle == partner;
        let pick = |shortest: bool| {
            candidates
                .iter()
                .copied()
                .enumerate()
                .min_by_key(|&(i, s)| {
                    let len = self.mine(s).len() as i32;
                    (if shortest { len } else { -len }, i)
                })
                .map(|(_, s)| s)
                .unwrap()
        };
        let lengths: Vec<String> = candidates
            .iter()
            .map(|&s| format!("{} {}", de::suit(s), self.mine(s).len()))
            .collect();
        let middle_role = if partner_in_middle {
            "Partner"
        } else {
            "Alleinspieler"
        };
        // The card of the chosen suit: the lowest, or (V4) in a suit already played the
        // highest card below the Ten.
        let lead_card = |s: EffSuit| {
            let mine = self.mine(s);
            let played = !(self.k.played() & self.gt.cards_of(s)).is_empty();
            let below_ten = self.filter(mine, |c| c.points() < 10);
            if self.cfg.defender_lead_high_later && played && !below_ten.is_empty() {
                self.gt.highest(below_ten).unwrap()
            } else {
                self.gt.lowest(mine).unwrap()
            }
        };
        if t.ask(
            "e_partner_middle",
            partner_in_middle,
            format!(
                "Mitte: {} ({middle_role}); meine Farben: {}",
                de::pos(middle),
                lengths.join(", ")
            ),
        ) {
            t.act("e_short", lead_card(pick(true)))
        } else {
            t.act("e_long", lead_card(pick(false)))
        }
    }

    // ---------- following ----------

    fn follow(&self, t: &mut Tracer) -> Card {
        let (_, lead_card) = self.k.current_trick()[0];
        let lead = self.eff(lead_card);
        let (winner, winning_card) = self.k.current_winner().unwrap();
        let partner_winning = self.k.partner() == Some(winner);

        let partner_secure = partner_winning && self.secure(winning_card, lead);
        let who = if partner_winning {
            "Partner"
        } else if winner == self.k.me() {
            "ich"
        } else {
            "Gegner"
        };
        if t.ask(
            "partner_secure",
            partner_secure,
            format!(
                "vorn: {} ({who}) mit {}",
                de::pos(winner),
                if partner_winning {
                    self.show(CardSet::single(winning_card))
                } else {
                    de::card(winning_card)
                }
            ),
        ) {
            return t.act("smear", self.most_points_smear(self.legal));
        }

        let beats =
            |c: Card| self.gt.strength(c, lead_card) > self.gt.strength(winning_card, lead_card);
        let mut winners = self.filter(self.legal, |c| beats(c) && self.secure(c, lead));
        if self.cfg.defender_keep_jacks
            && !self.k.is_declarer()
            && self.k.current_trick_points() < 10
        {
            winners = self.filter(winners, |c| !c.is_jack());
        }
        if t.ask(
            "can_win",
            !winners.is_empty(),
            format!("sichere Gewinner: {}", self.show(winners)),
        ) {
            let following = !(self.legal & self.gt.cards_of(lead)).is_empty();
            if t.ask(
                "following",
                following,
                format!("ausgespielt: {}", de::suit(lead)),
            ) {
                return t.act("take_most", self.most_points(winners));
            }
            let pts = self.k.current_trick_points();
            let throw = self.cheapest(self.legal);
            let lohnt = pts > 0 || (self.cfg.ruff_to_save_points && throw.points() > 0);
            let detail = if self.cfg.ruff_to_save_points {
                format!("{pts} Augen im Stich; sonst abwerfen: {}", de::card(throw))
            } else {
                format!("{pts} Augen im Stich")
            };
            if t.ask("trick_points", lohnt, detail) {
                let full = self.filter(winners, |c| {
                    self.is_trump(c)
                        && c.points() >= 10
                        && (!self.cfg.ruff_high_only_safe
                            || self
                                .opponents_after_me()
                                .into_iter()
                                .all(|q| !self.can_beat(q, c, lead)))
                });
                let pick =
                    if self.cfg.declarer_ruff_high && self.k.is_declarer() && !full.is_empty() {
                        full.iter()
                            .min_by_key(|&c| self.gt.rank_in_suit(c))
                            .unwrap()
                    } else {
                        self.weakest_winner(winners)
                    };
                return t.act("ruff", pick);
            }
        }
        t.act("cheapest", self.cheapest(self.legal))
    }
}
