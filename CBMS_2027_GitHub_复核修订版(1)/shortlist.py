"""Archived shortlist scoring from aligned logits (NumPy and SciPy)."""

import numpy as np
from scipy.special import softmax


def propose(incumbent, head_rank, high_labels, rule, vote_k, pooling):
    """Generate one high-for-high action per visit without reference labels."""
    rows = np.arange(len(incumbent))
    support = (head_rank <= vote_k).sum(axis=0)
    # Evidence is already available separately from each head for the whole 148-label vocabulary.
    if pooling == 'rrf':
        strength = (1 / (2. + head_rank)).sum(axis=0)
    elif pooling == 'bge_sgd':
        strength = (1 / (2. + head_rank[1:])).sum(axis=0)
    else:
        strength = 1 / (2. + head_rank.min(axis=0))

    allowed = high_labels[incumbent[:, 1:]]
    protected = support[rows[:, None], incumbent[:, 1:]] >= 2
    if rule == 'protect_consensus':
        allowed &= ~protected
    # The signed order ranks the current list by the fusion evidence.
    rear = np.where(allowed, np.arange(1, 5), 0).max(axis=1)
    donor = incumbent[rows, rear]

    offered = (support > 0) & high_labels[None, :]
    offered[rows[:, None], incumbent] = False
    proposal = np.where(offered, strength, -np.inf).argmax(axis=1)
    usable = (rear > 0) & offered[rows, proposal]
    advantage = strength[rows, proposal] - strength[rows, donor]
    better_heads = (head_rank[:, rows, proposal] < head_rank[:, rows, donor]).sum(axis=0)
    return rear, proposal, usable, advantage, better_heads


def top_five(z):
    return np.argsort(-z, axis=1, kind='stable')[:, :5]


def rear_candidates(matrices, raw, count, policy):
    if policy is None:
        return raw.copy()
    weights, temperatures, prior = policy['weights'], policy['temperatures'], policy['prior']
    stacked = [softmax(z / t, axis=1) for z,t in zip(matrices, temperatures)]
    probabilities = sum(w*z for w,z in zip(weights, stacked))
    blended = np.log(np.maximum(probabilities, 1e-15)) - prior * np.log1p(count)
    blended[np.arange(len(raw)), raw[:,0]] = -np.inf
    return np.column_stack((raw[:,0], top_five(blended)[:, :4]))


def evidence_ranks(matrices):
    # The common rule expects SVC, SGD and the dense encoder in that order.
    return np.array([np.argsort(np.argsort(-matrices[i],axis=1,kind='stable'),axis=1)+1 for i in (1,2,0)])


def apply_high_repair(rank, head_rank, high, lock):
    if lock is None or lock['action']=='keep':
        return rank
    slots, offered, legal, advantage, outrank = propose(
        rank,head_rank,high,'protect_consensus',lock['vote_limit'],lock['pooling'])
    selected = legal & (advantage>=lock['threshold']) & (outrank>=lock['heads_outranking_donor'])
    final = rank.copy()
    final[np.flatnonzero(selected),slots[selected]] = offered[selected]
    changed = final != rank
    np.testing.assert_array_equal(final[:,0],rank[:,0])
    if (changed.sum(axis=1)>1).any() or not high[final[changed]].all() or not high[rank[changed]].all():
        raise ValueError('High-frequency repair changed a protected seat')
    return final
